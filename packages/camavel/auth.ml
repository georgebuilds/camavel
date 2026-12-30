module Password = Auth_password
module Reset_token = Auth_reset_token
module Throttle = Auth_throttle
module Totp = Auth_totp
module Email_verification = Auth_email_verification
module Fe = Validation.Field_errors

module Email_norm = struct
  type error = [ `Empty | `Too_long | `Invalid_format ]

  let has_ws_or_ctrl s =
    let len = String.length s in
    let rec loop i =
      if i >= len then false
      else
        let c = Char.code s.[i] in
        if c <= 0x20 || c >= 0x7f then true else loop (i + 1)
    in
    loop 0

  let valid_domain domain =
    let len = String.length domain in
    if len < 3 || not (String.contains domain '.') then false
    else
      let labels = String.split_on_char '.' domain in
      List.length labels >= 2
      && List.for_all
           (fun lbl ->
             let l = String.length lbl in
             l >= 1 && l <= 63 && lbl.[0] <> '-' && lbl.[l - 1] <> '-')
           labels

  let normalize raw =
    let trimmed = String.trim raw in
    if String.length trimmed = 0 then Error `Empty
    else if String.length trimmed > 254 then Error `Too_long
    else
      let lowered = String.lowercase_ascii trimmed in
      if has_ws_or_ctrl lowered then Error `Invalid_format
      else
        match String.split_on_char '@' lowered with
        | [ local; domain ]
          when String.length local >= 1
               && String.length local <= 64
               && valid_domain domain ->
            Ok lowered
        | _ -> Error `Invalid_format

  let error_to_string = function
    | `Empty -> "Email address is required."
    | `Too_long -> "Email address must be at most 254 characters."
    | `Invalid_format -> "Enter a valid email address."
end

type account_record = {
  user_id : Camavel_shared.Id.User_id.t;
  email : string;
  password_hash : string;
  email_verified_at : string option;
}

type authenticate_error =
  [ `Invalid_credentials
  | `Validation of Validation.Field_errors.t
  | `Rate_limited of Throttle.rate_limited ]

type repository = {
  find_by_email : Camavel_db.Pool.t -> string -> account_record option;
  find_by_id :
    Camavel_db.Pool.t -> Camavel_shared.Id.User_id.t -> account_record option;
  insert_user :
    Camavel_db.Tx.t ->
    user_id:Camavel_shared.Id.User_id.t ->
    email:string ->
    password_hash:Password.encoded_hash ->
    (account_record, [ `Email_taken ]) result;
  update_password_hash :
    Camavel_db.Tx.t ->
    user_id:Camavel_shared.Id.User_id.t ->
    password_hash:Password.encoded_hash ->
    unit;
}

type t = {
  env : Env.t;
  repo : repository;
  password_cost : Password.cost;
  dummy_hash : Password.encoded_hash;
  throttle_policy : Throttle.policy;
  reset_ttl_s : int;
  resolve_client_ip : Camavel_http.Request.t -> string;
  legacy_verifier :
    (pool:Eio.Executor_pool.t -> encoded:string -> string -> bool) option;
  rehash :
    Camavel_db.Tx.t ->
    user_id:Camavel_shared.Id.User_id.t ->
    expected:string ->
    password_hash:Password.encoded_hash ->
    unit;
  on_password_reset :
    (Camavel_db.Tx.t -> user_id:Camavel_shared.Id.User_id.t -> unit) option;
}

let create ~env ~repo ?(password_cost = Password.owasp_production)
    ?(throttle_policy = Throttle.default_policy)
    ?(reset_ttl_s = Reset_token.default_ttl_s)
    ?(resolve_client_ip = Camavel_http.Trusted_proxy.client_ip) ?legacy_verifier
    ?on_password_reset () =
  let dummy_hash =
    Password.make_dummy_hash ~pool:env.Env.executor_pool ~cost:password_cost ()
  in
  {
    env;
    repo;
    password_cost;
    dummy_hash;
    throttle_policy;
    reset_ttl_s;
    resolve_client_ip;
    legacy_verifier;
    rehash =
      (fun tx ~user_id ~expected:_ ~password_hash ->
        repo.update_password_hash tx ~user_id ~password_hash);
    on_password_reset;
  }

let with_password_rehash rehash t = { t with rehash }
let client_ip t req = t.resolve_client_ip req

let now_ptime (env : Env.t) =
  Option.value ~default:Ptime.epoch (Ptime.of_float_s (Eio.Time.now env.clock))

let principal_of_account (a : account_record) : Camavel_http.Session.Principal.t
    =
  {
    user_id = a.user_id;
    email = a.email;
    email_verified_at = a.email_verified_at;
  }

let has_ctrl_or_backslash s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c < 0x20 || c = 0x7f || s.[i] = '\\' then true else loop (i + 1)
  in
  loop 0

let sanitize_intended_path ?(default = "/posts") = function
  | None -> default
  | Some raw ->
      let s = String.trim raw in
      if String.length s = 0 then default
      else if s.[0] <> '/' then default
      else if String.length s >= 2 && (s.[1] = '/' || s.[1] = '\\') then default
      else if has_ctrl_or_backslash s then default
      else s

let validate_email_field email =
  match Email_norm.normalize email with
  | Ok normalized -> Ok normalized
  | Error err -> Validation.error "email" (Email_norm.error_to_string err)

let validate_new_password_fields ~password ~password_confirmation =
  let open Validation.Syntax in
  let pw_res =
    match Password.validate_plain password with
    | Ok p -> Ok p
    | Error pe ->
        Validation.error "password"
          (Format.asprintf "%a" Password.pp_plain_error pe)
  in
  let confirm_res =
    if String.length password_confirmation = 0 then
      Validation.error "password_confirmation" "Please confirm your password."
    else if not (String.equal password password_confirmation) then
      Validation.error "password_confirmation"
        "Password confirmation does not match."
    else Ok ()
  in
  let+ p = pw_res and+ () = confirm_res in
  p

let hash_password_exn t plaintext =
  match
    Password.hash ~pool:t.env.executor_pool ~cost:t.password_cost plaintext
  with
  | Ok h -> h
  | Error (`Plain pe) ->
      invalid_arg
        (Format.asprintf "Camavel.Auth: invalid password: %a"
           Password.pp_plain_error pe)
  | Error (#Password.error as e) ->
      failwith
        (Format.asprintf "Camavel.Auth: Argon2id error: %a" Password.pp_error e)

let throttle_ip = Camavel_http.Trusted_proxy.throttle_key

let register t ~session ~client_ip ~new_user_id ~email ~password
    ~password_confirmation =
  let now = now_ptime t.env in
  match
    Throttle.hit t.env.db ~app_key:t.env.config.app_key ~now
      ~rule:t.throttle_policy.register_per_ip ~subject:(throttle_ip client_ip)
  with
  | Error (`Rate_limited rl) -> Error (`Rate_limited rl)
  | Ok _ -> (
      let validated =
        let open Validation.Syntax in
        let+ norm_email = validate_email_field email
        and+ pwd =
          validate_new_password_fields ~password ~password_confirmation
        in
        (norm_email, pwd)
      in
      match validated with
      | Error errs -> Error (`Validation errs)
      | Ok (norm_email, pwd) -> (
          (* Hash off the event loop before acquiring any DB connection *)
          let password_hash = hash_password_exn t pwd in
          let user_id = new_user_id () in
          match
            Camavel_db.Tx.transaction t.env.db (fun tx ->
                t.repo.insert_user tx ~user_id ~email:norm_email ~password_hash)
          with
          | Error `Email_taken ->
              Error
                (`Validation
                   (Fe.singleton "email"
                      "An account with this email address already exists."))
          | Ok acct ->
              let principal = principal_of_account acct in
              Camavel_http.Session.regenerate ~rotate_csrf:true session;
              Camavel_http.Session.set_remember_me session false;
              Camavel_http.Session.set_principal session (Some principal);
              Ok principal))

let verify_account_or_dummy t ~stored_hash pwd =
  match stored_hash with
  | None ->
      ignore
        (Password.verify ~pool:t.env.executor_pool
           ~encoded:(Password.to_phc_string t.dummy_hash)
           pwd);
      false
  | Some h -> (
      match Password.verify ~pool:t.env.executor_pool ~encoded:h pwd with
      | Ok matched -> matched
      | Error _ -> (
          let exceeds_or_null =
            String.length pwd > Password.max_password_bytes
            || String.contains pwd '\x00'
          in
          match (t.legacy_verifier, exceeds_or_null) with
          | Some verify_legacy, false ->
              let ok = verify_legacy ~pool:t.env.executor_pool ~encoded:h pwd in
              if ok then true
              else (
                ignore
                  (Password.verify ~pool:t.env.executor_pool
                     ~encoded:(Password.to_phc_string t.dummy_hash)
                     pwd);
                false)
          | _ ->
              ignore
                (Password.verify ~pool:t.env.executor_pool
                   ~encoded:(Password.to_phc_string t.dummy_hash)
                   pwd);
              false))

let authenticate t ~client_ip ~email ~password =
  let validated =
    let open Validation.Syntax in
    let+ norm_email = validate_email_field email
    and+ pwd =
      if String.length password = 0 then
        Validation.error "password" "Password is required."
      else Ok password
    in
    (norm_email, pwd)
  in
  match validated with
  | Error errs -> Error (`Validation errs)
  | Ok (norm_email, pwd) -> (
      let now = now_ptime t.env in
      let acct_ip_subject = throttle_ip client_ip ^ "|" ^ norm_email in
      let global_acct_rule : Throttle.rule =
        {
          scope = "login:acct_global";
          max_attempts =
            max 50 (t.throttle_policy.login_per_account.max_attempts * 10);
          window_s = t.throttle_policy.login_per_account.window_s;
        }
      in
      let login_rules =
        [
          (t.throttle_policy.login_per_ip, throttle_ip client_ip);
          (t.throttle_policy.login_per_account, acct_ip_subject);
          (global_acct_rule, norm_email);
        ]
      in
      match
        Throttle.reserve_login t.env.db ~app_key:t.env.config.app_key ~now
          ~account_scope:t.throttle_policy.login_per_account.scope login_rules
      with
      | Error (`Rate_limited rl) -> Error (`Rate_limited rl)
      | Ok refund -> (
          let acct_opt = t.repo.find_by_email t.env.db norm_email in
          let stored_hash = Option.map (fun a -> a.password_hash) acct_opt in
          let matched = verify_account_or_dummy t ~stored_hash pwd in
          match (matched, acct_opt) with
          | true, Some acct ->
              (if
                 Password.needs_rehash ~target_cost:t.password_cost
                   acct.password_hash
               then
                 match
                   Password.rehash_verified ~pool:t.env.executor_pool
                     ~cost:t.password_cost pwd
                 with
                 | Ok upgraded ->
                     ignore
                       (Camavel_db.Tx.transaction t.env.db (fun tx ->
                            t.rehash tx ~user_id:acct.user_id
                              ~expected:acct.password_hash
                              ~password_hash:upgraded;
                            Ok ()))
                 | Error _ -> ());
              refund ();
              Ok acct
          | _ -> Error `Invalid_credentials))

let login t ~session ~client_ip ~email ~password ~remember_me =
  match authenticate t ~client_ip ~email ~password with
  | Error _ as err -> err
  | Ok acct ->
      let principal = principal_of_account acct in
      Camavel_http.Session.regenerate ~rotate_csrf:true session;
      Camavel_http.Session.set_remember_me session remember_me;
      Camavel_http.Session.set_principal session (Some principal);
      Ok principal

let logout _t ~session = Camavel_http.Session.invalidate session

let request_password_reset ?on_issued t ~client_ip ~email =
  match validate_email_field email with
  | Error errs -> Error (`Validation errs)
  | Ok norm_email -> (
      let now = now_ptime t.env in
      match
        Throttle.check_many t.env.db ~app_key:t.env.config.app_key ~now
          [
            (t.throttle_policy.reset_request_per_ip, throttle_ip client_ip);
            (t.throttle_policy.reset_request_per_account, norm_email);
          ]
      with
      | Error (`Rate_limited rl) -> Error (`Rate_limited rl)
      | Ok () -> (
          match t.repo.find_by_email t.env.db norm_email with
          | None ->
              (* Constant-shape dummy digest step for unknown accounts *)
              let dummy =
                Digestif.SHA256.(digest_string norm_email |> to_hex)
              in
              ignore (Eqaf.equal dummy dummy);
              Ok None
          | Some acct -> (
              match
                Camavel_db.Tx.transaction t.env.db (fun tx ->
                    let issued =
                      Reset_token.issue_tx tx ~now ~ttl_s:t.reset_ttl_s
                        ~user_id:acct.user_id ()
                    in
                    Option.iter (fun hook -> hook tx issued) on_issued;
                    Ok issued)
              with
              | Ok issued -> Ok (Some issued)
              | Error () -> Ok None)))

let reset_password t ~session ~client_ip ~raw_token ~password
    ~password_confirmation =
  let now = now_ptime t.env in
  match
    Throttle.hit t.env.db ~app_key:t.env.config.app_key ~now
      ~rule:t.throttle_policy.reset_consume_per_ip
      ~subject:(throttle_ip client_ip)
  with
  | Error (`Rate_limited rl) -> Error (`Rate_limited rl)
  | Ok _ -> (
      let validated =
        let open Validation.Syntax in
        let token_res =
          if String.length (String.trim raw_token) = 0 then
            Validation.error "token" "Password reset token is required."
          else Ok (String.trim raw_token)
        in
        let+ tok = token_res
        and+ pwd =
          validate_new_password_fields ~password ~password_confirmation
        in
        (tok, pwd)
      in
      match validated with
      | Error errs -> Error (`Validation errs)
      | Ok (tok, pwd) -> (
          (* Compute new Argon2id hash before opening DB transaction *)
          let new_hash = hash_password_exn t pwd in
          let tx_res =
            Camavel_db.Tx.transaction t.env.db (fun tx ->
                match Reset_token.verify_and_consume_tx tx ~now tok with
                | Error `Invalid_or_expired_token ->
                    Error `Invalid_or_expired_token
                | Ok user_id ->
                    t.repo.update_password_hash tx ~user_id
                      ~password_hash:new_hash;
                    ignore
                      (Camavel_http.Session_store.revoke_user_sessions_tx tx
                         ~user_id);
                    (match t.on_password_reset with
                    | None -> ()
                    | Some hook -> hook tx ~user_id);
                    Ok ())
          in
          match tx_res with
          | Error `Invalid_or_expired_token -> Error `Invalid_or_expired_token
          | Ok () ->
              Camavel_http.Session.invalidate session;
              Ok ()))

let ensure_registered () =
  Camavel_http.Session_store.ensure_registered ();
  Reset_token.ensure_registered ();
  Throttle.ensure_registered ();
  Email_verification.ensure_registered ()
