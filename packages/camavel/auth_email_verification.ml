(* MIT License. Signed email verification links and idempotent account updates. *)

module Throttle = Auth_throttle
module Session = Camavel_http.Session
module User_id = Camavel_shared.Id.User_id

type throttle_policy = { per_ip : Throttle.rule; per_account : Throttle.rule }

let default_throttle_policy =
  {
    per_ip = { scope = "email_verify:ip"; max_attempts = 10; window_s = 900 };
    per_account =
      { scope = "email_verify:acct"; max_attempts = 3; window_s = 900 };
  }

let default_ttl_s = 3_600
let default_verification_path = "/email/verify"

type t = {
  env : Env.t;
  base_url : string;
  path : string;
  ttl_s : int;
  throttle_policy : throttle_policy;
}

type issued = { url : string; expires_at : Ptime.t }

type verify_error =
  [ `Unauthenticated
  | `Invalid_or_expired_link
  | `Principal_mismatch
  | `Account_not_found ]

let verify_error_to_string = function
  | `Unauthenticated -> "Authentication is required to verify an email address."
  | `Invalid_or_expired_link -> "Email verification link is invalid or expired."
  | `Principal_mismatch ->
      "Email verification link belongs to a different account or email address."
  | `Account_not_found ->
      "The account for this verification link no longer exists."

let pp_verify_error fmt err =
  Format.pp_print_string fmt (verify_error_to_string err)

let validate_rule (rule : Throttle.rule) =
  if rule.max_attempts <= 0 || rule.window_s <= 0 then
    invalid_arg
      "Camavel.Auth.Email_verification.create: throttle max_attempts and \
       window_s must be positive"

let create ~env ?(base_url = env.Env.config.Config.app_url)
    ?(path = default_verification_path) ?(ttl_s = default_ttl_s)
    ?(throttle_policy = default_throttle_policy) () =
  if ttl_s <= 0 then
    invalid_arg "Camavel.Auth.Email_verification.create: ttl_s must be positive";
  validate_rule throttle_policy.per_ip;
  validate_rule throttle_policy.per_account;
  (* Validate the signed URL configuration eagerly, including the origin. *)
  ignore
    (Camavel_http.Signed_url.sign ~app_key:env.Env.config.Config.app_key
       ~base_url ~meth:Camavel_http.Method.GET ~path ~expires:0L ());
  let normalized_path = Uri.path (Uri.of_string path) in
  { env; base_url; path = normalized_path; ttl_s; throttle_policy }

let now_ptime (env : Env.t) =
  Option.value ~default:Ptime.epoch (Ptime.of_float_s (Eio.Time.now env.clock))

let now_epoch env = Int64.of_float (Eio.Time.now env.Env.clock)

let issue t ~principal =
  match principal.Session.Principal.email_verified_at with
  | Some _ -> None
  | None ->
      let now = now_epoch t.env in
      let expires = Int64.add now (Int64.of_int t.ttl_s) in
      let expires_at =
        match Ptime.of_float_s (Int64.to_float expires) with
        | Some timestamp -> timestamp
        | None ->
            invalid_arg
              "Camavel.Auth.Email_verification.issue: expiry is outside the \
               Ptime range"
      in
      let url =
        Camavel_http.Signed_url.temporary
          ~app_key:t.env.Env.config.Config.app_key ~base_url:t.base_url
          ~meth:Camavel_http.Method.GET ~path:t.path
          ~query:
            [
              ("user", User_id.to_string principal.Session.Principal.user_id);
              ("email", principal.Session.Principal.email);
            ]
          ~now ~ttl_s:t.ttl_s ()
      in
      Some { url; expires_at }

let resend t ~session ~client_ip =
  match Session.principal session with
  | None -> Error `Unauthenticated
  | Some principal
    when Option.is_some principal.Session.Principal.email_verified_at ->
      Ok None
  | Some principal -> (
      let now = now_ptime t.env in
      match
        Throttle.check_many t.env.Env.db
          ~app_key:t.env.Env.config.Config.app_key ~now
          [
            ( t.throttle_policy.per_ip,
              Camavel_http.Trusted_proxy.throttle_key client_ip );
            ( t.throttle_policy.per_account,
              User_id.to_string principal.Session.Principal.user_id );
          ]
      with
      | Error (`Rate_limited limited) -> Error (`Rate_limited limited)
      | Ok () -> Ok (issue t ~principal))

let rfc3339 pt = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6 pt

let mark_pg_req =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel.Auth.Email_verification.mark_email_verified_pg"
    ~module_path:"packages/camavel/auth_email_verification.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string (option string)) ->? Caqti_type.string)
      @@ "UPDATE users SET email_verified_at = COALESCE(email_verified_at, \
          ?::text::timestamptz) WHERE id = ?::text::uuid AND email = \
          COALESCE(?::text,email) RETURNING to_char(email_verified_at AT TIME \
          ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"')")

let mark_sqlite_req =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel.Auth.Email_verification.mark_email_verified_sqlite"
    ~module_path:"packages/camavel/auth_email_verification.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string string (option string)) ->? Caqti_type.string)
      @@ "UPDATE users SET email_verified_at = COALESCE(email_verified_at, ?) \
          WHERE id = ? AND email = COALESCE(?,email) RETURNING \
          email_verified_at")

let mark_verified tx ~email ~now ~user_id =
  let req =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres -> mark_pg_req
    | Camavel_db.Dialect.Sqlite -> mark_sqlite_req
  in
  match
    Camavel_db.Query.find_opt ~name:"email_verification.mark" tx req
      (rfc3339 now, User_id.to_string user_id, email)
  with
  | Some timestamp -> Ok timestamp
  | None -> Error `Account_not_found

let mark_email_verified_tx tx ~now ~user_id =
  mark_verified tx ~email:None ~now ~user_id

let singleton_query_param name req =
  let values =
    Camavel_http.Request.query req
    |> List.concat_map (fun (key, values) ->
        if String.equal key name then values else [])
  in
  match values with [ value ] -> Some value | _ -> None

let verify t ~session req =
  match Session.principal session with
  | None -> Error `Unauthenticated
  | Some principal -> (
      let path_matches = String.equal t.path (Camavel_http.Request.path req) in
      let signature_result =
        if path_matches then
          Camavel_http.Signed_url.verify_request
            ~app_key:t.env.Env.config.Config.app_key ~now:(now_epoch t.env) req
        else Error `Malformed
      in
      match signature_result with
      | Error _ -> Error `Invalid_or_expired_link
      | Ok () -> (
          match
            (singleton_query_param "user" req, singleton_query_param "email" req)
          with
          | Some user_raw, Some email -> (
              match User_id.of_string user_raw with
              | Error _ -> Error `Invalid_or_expired_link
              | Ok user_id -> (
                  let principal_matches =
                    User_id.equal user_id principal.Session.Principal.user_id
                    && String.equal email principal.Session.Principal.email
                  in
                  if not principal_matches then Error `Principal_mismatch
                  else
                    let tx_result =
                      Camavel_db.Tx.transaction t.env.Env.db (fun tx ->
                          mark_verified tx ~email:(Some email)
                            ~now:(now_ptime t.env) ~user_id)
                    in
                    match tx_result with
                    | Error `Account_not_found -> Error `Account_not_found
                    | Ok verified_at ->
                        let refreshed =
                          {
                            principal with
                            Session.Principal.email_verified_at =
                              Some verified_at;
                          }
                        in
                        Session.set_principal session (Some refreshed);
                        Ok refreshed))
          | _ -> Error `Invalid_or_expired_link))

let ensure_registered () = ()
