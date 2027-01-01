(* MIT License. Optional OAuth 2.0 + S256 PKCE client over Camavel_http.Client. *)

module Pkce = Pkce
module Token = Token
module User = User
module Provider = Provider

type error =
  | Provider_denied of { error : string; description : string option }
  | Missing_pending_state
  | Invalid_pending_state of string
  | Expired_pending_state
  | State_mismatch
  | Provider_mismatch of { expected : string; actual : string }
  | Missing_authorization_code
  | Token_exchange_failed of string
  | Userinfo_failed of string

let pp_error fmt = function
  | Provider_denied { error; description } -> (
      match description with
      | Some d when String.length (String.trim d) > 0 ->
          Format.fprintf fmt "OAuth provider denied (%s): %s" error
            (String.trim d)
      | _ -> Format.fprintf fmt "OAuth provider denied (%s)" error)
  | Missing_pending_state ->
      Format.pp_print_string fmt "Missing pending OAuth state in session"
  | Invalid_pending_state reason ->
      Format.fprintf fmt "Invalid pending OAuth state in session: %s" reason
  | Expired_pending_state ->
      Format.pp_print_string fmt "Pending OAuth state has expired"
  | State_mismatch -> Format.pp_print_string fmt "OAuth CSRF state mismatch"
  | Provider_mismatch { expected; actual } ->
      Format.fprintf fmt
        "OAuth callback provider mismatch (expected %S, got %S)" expected actual
  | Missing_authorization_code ->
      Format.pp_print_string fmt "OAuth callback missing authorization code"
  | Token_exchange_failed msg ->
      Format.fprintf fmt "OAuth token exchange failed: %s" msg
  | Userinfo_failed msg ->
      Format.fprintf fmt "OAuth userinfo fetch failed: %s" msg

let error_to_string err = Format.asprintf "%a" pp_error err

type pending_state = {
  provider : string;
  state : string;
  code_verifier : Camavel_http.Secret.t option;
  nonce : string option;
  redirect_to : string option;
  created_at_s : float;
}

type authorization = {
  url : Uri.t;
  state : string;
  pkce : Pkce.t option;
  nonce : string option;
  redirect_to : string option;
}

type callback_result = {
  user : User.t;
  tokens : Token.t;
  redirect_to : string option;
  nonce : string option;
}

type t = {
  provider : Provider.t;
  client : Camavel_http.Client.t;
  now : unit -> float;
  state_ttl_s : int;
  session_key : string;
  user_agent : string;
}

let default_state_ttl_s = 600
let default_session_key = "_camavel_socialite.pending"
let default_user_agent = "Camavel-Socialite/0.4.0"

let has_control_chars s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c < 0x20 || c = 0x7f then true else loop (i + 1)
  in
  loop 0

let sanitize_redirect_to raw =
  let len = String.length raw in
  if len = 0 then None
  else if raw.[0] <> '/' then None
  else if len >= 2 && (raw.[1] = '/' || raw.[1] = '\\') then None
  else if String.contains raw '\\' || has_control_chars raw then None
  else Some raw

let create ~client ?now ?clock ?(state_ttl_s = default_state_ttl_s)
    ?(session_key = default_session_key) ?(user_agent = default_user_agent)
    provider =
  if state_ttl_s < 30 || state_ttl_s > 3600 then
    invalid_arg
      "Camavel_socialite.create: state_ttl_s must be between 30 and 3600";
  let clean_key = String.trim session_key in
  if String.length clean_key = 0 then
    invalid_arg "Camavel_socialite.create: session_key must not be empty";
  let clean_ua = String.trim user_agent in
  if String.length clean_ua = 0 || has_control_chars clean_ua then
    invalid_arg
      "Camavel_socialite.create: user_agent must be non-empty without control \
       characters";
  (match Provider_names.claim provider with
  | Ok () -> ()
  | Error message -> invalid_arg ("Camavel_socialite.create: " ^ message));
  let now_fn =
    match (now, clock) with
    | Some f, _ -> f
    | None, Some clk -> fun () -> Eio.Time.now clk
    | None, None -> Unix.gettimeofday
  in
  {
    provider;
    client;
    now = now_fn;
    state_ttl_s;
    session_key = clean_key;
    user_agent = clean_ua;
  }

let provider t = t.provider

let is_reserved_auth_param key =
  match String.lowercase_ascii (String.trim key) with
  | "response_type" | "client_id" | "redirect_uri" | "scope" | "state"
  | "code_challenge" | "code_challenge_method" | "nonce" ->
      true
  | _ -> false

let merge_extra_params base override =
  let filter_valid pairs =
    List.filter
      (fun (k, v) ->
        let ck = String.trim k in
        String.length ck > 0
        && (not (has_control_chars ck))
        && (not (has_control_chars v))
        && not (is_reserved_auth_param ck))
      pairs
  in
  let clean_override = filter_valid override in
  let override_keys =
    List.map
      (fun (k, _) -> String.lowercase_ascii (String.trim k))
      clean_override
  in
  let kept_base =
    List.filter
      (fun (k, _) ->
        not (List.mem (String.lowercase_ascii (String.trim k)) override_keys))
      (filter_valid base)
  in
  kept_base @ clean_override

let authorization_url t ~session ?scopes ?(extra_params = []) ?redirect_to () =
  let pkce =
    if Provider.pkce t.provider then Some (Pkce.generate ()) else None
  in
  let state = Pkce.random_token ~bytes:32 () in
  let nonce =
    if Provider.send_nonce t.provider then Some (Pkce.random_token ~bytes:32 ())
    else None
  in
  let safe_redirect = Option.bind redirect_to sanitize_redirect_to in
  let now_s = t.now () in
  let pending_json =
    `Assoc
      [
        ("provider", `String (Provider.id t.provider));
        ("state", `String state);
        ( "verifier",
          match pkce with
          | Some p ->
              `String (Camavel_http.Secret.expose_for_crypto p.code_verifier)
          | None -> `Null );
        ("nonce", match nonce with Some n -> `String n | None -> `Null);
        ( "redirectTo",
          match safe_redirect with Some r -> `String r | None -> `Null );
        ("createdAt", `Float now_s);
      ]
  in
  Camavel_http.Session.put session ~key:t.session_key
    (Yojson.Safe.to_string pending_json);
  let effective_scopes =
    match scopes with Some s -> s | None -> Provider.scopes t.provider
  in
  let scope_param =
    match effective_scopes with
    | [] -> []
    | xs ->
        [
          ("scope", [ String.concat (Provider.scope_separator t.provider) xs ]);
        ]
  in
  let pkce_params =
    match pkce with
    | None -> []
    | Some p ->
        [
          ("code_challenge", [ p.code_challenge ]);
          ("code_challenge_method", [ p.challenge_method ]);
        ]
  in
  let nonce_param =
    match nonce with None -> [] | Some n -> [ ("nonce", [ n ]) ]
  in
  let extras =
    merge_extra_params (Provider.extra_auth_params t.provider) extra_params
    |> List.map (fun (k, v) -> (k, [ v ]))
  in
  let params =
    [
      ("response_type", [ "code" ]);
      ("client_id", [ Provider.client_id t.provider ]);
      ("redirect_uri", [ Uri.to_string (Provider.redirect_uri t.provider) ]);
    ]
    @ scope_param
    @ [ ("state", [ state ]) ]
    @ pkce_params @ nonce_param @ extras
  in
  let url =
    Uri.add_query_params (Provider.authorization_endpoint t.provider) params
  in
  { url; state; pkce; nonce; redirect_to = safe_redirect }

let redirect t ~session ?scopes ?extra_params ?redirect_to () =
  let auth =
    authorization_url t ~session ?scopes ?extra_params ?redirect_to ()
  in
  Camavel_http.Response.redirect ~status:Camavel_http.Status.found
    (Uri.to_string auth.url)
  |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"
  |> Camavel_http.Response.with_header "Pragma" "no-cache"

let clear_pending t ~session =
  Camavel_http.Session.remove session ~key:t.session_key

let assoc_str fields key =
  match List.assoc_opt key fields with Some (`String s) -> Some s | _ -> None

let assoc_float fields key =
  match List.assoc_opt key fields with
  | Some (`Float f) when Float.is_finite f -> Some f
  | Some (`Int n) -> Some (float_of_int n)
  | _ -> None

let parse_pending_state raw =
  match Yojson.Safe.from_string raw with
  | exception Yojson.Json_error _ ->
      Error (Invalid_pending_state "Malformed JSON in session")
  | `Assoc fields -> (
      match
        ( assoc_str fields "provider",
          assoc_str fields "state",
          assoc_float fields "createdAt" )
      with
      | Some provider, Some state, Some created_at_s
        when String.length (String.trim provider) > 0
             && String.length state >= 16 -> (
          let verifier_res =
            match List.assoc_opt "verifier" fields with
            | None | Some `Null -> Ok None
            | Some (`String raw_v) -> (
                match Camavel_http.Secret.of_raw_bytes ~min_bytes:32 raw_v with
                | Ok s -> Ok (Some s)
                | Error _ ->
                    Error
                      (Invalid_pending_state "Invalid PKCE code_verifier length")
                )
            | Some _ ->
                Error (Invalid_pending_state "PKCE verifier must be a string")
          in
          match verifier_res with
          | Error _ as err -> err
          | Ok code_verifier ->
              let nonce =
                match assoc_str fields "nonce" with
                | Some s when String.length s > 0 -> Some s
                | _ -> None
              in
              let redirect_to =
                Option.bind (assoc_str fields "redirectTo") sanitize_redirect_to
              in
              Ok
                {
                  provider;
                  state;
                  code_verifier;
                  nonce;
                  redirect_to;
                  created_at_s;
                })
      | _ ->
          Error
            (Invalid_pending_state "Pending OAuth state missing required fields")
      )
  | _ -> Error (Invalid_pending_state "Pending OAuth state must be an object")

let verify_callback t ~session req =
  (* Consume pending state atomically before any error/state/code checks. *)
  let pending_raw_opt = Camavel_http.Session.get session ~key:t.session_key in
  Camavel_http.Session.remove session ~key:t.session_key;
  match Camavel_http.Request.query_param req "error" with
  | Some err when String.length (String.trim err) > 0 ->
      Error
        (Provider_denied
           {
             error = String.trim err;
             description =
               Camavel_http.Request.query_param req "error_description";
           })
  | _ -> (
      match pending_raw_opt with
      | None -> Error Missing_pending_state
      | Some pending_raw -> (
          match parse_pending_state pending_raw with
          | Error _ as err -> err
          | Ok pending -> (
              let expected_provider = Provider.id t.provider in
              if not (String.equal pending.provider expected_provider) then
                Error
                  (Provider_mismatch
                     { expected = expected_provider; actual = pending.provider })
              else
                let now_s = t.now () in
                if
                  now_s -. pending.created_at_s > float_of_int t.state_ttl_s
                  || pending.created_at_s -. now_s > 60.0
                then Error Expired_pending_state
                else
                  match Camavel_http.Request.query_param req "state" with
                  | None -> Error State_mismatch
                  | Some actual_state
                    when not
                           (Pkce.constant_time_equal pending.state actual_state)
                    ->
                      Error State_mismatch
                  | Some _ -> (
                      if
                        Provider.pkce t.provider
                        && Option.is_none pending.code_verifier
                      then
                        Error
                          (Invalid_pending_state
                             "Missing PKCE code_verifier for PKCE-enabled \
                              provider")
                      else
                        match Camavel_http.Request.query_param req "code" with
                        | None -> Error Missing_authorization_code
                        | Some code when String.length (String.trim code) = 0 ->
                            Error Missing_authorization_code
                        | Some code -> Ok (String.trim code, pending)))))

let extract_oauth_http_error ~secrets ~label
    (resp : Camavel_http.Client.response) =
  let status_code = resp.status in
  let detail =
    match Yojson.Safe.from_string resp.body with
    | `Assoc fields -> (
        match assoc_str fields "error" with
        | Some err when String.length (String.trim err) > 0 -> (
            match assoc_str fields "error_description" with
            | Some desc when String.length (String.trim desc) > 0 ->
                Printf.sprintf " (%s: %s)" (String.trim err) (String.trim desc)
            | _ -> Printf.sprintf " (%s)" (String.trim err))
        | _ -> (
            match assoc_str fields "message" with
            | Some msg when String.length (String.trim msg) > 0 ->
                Printf.sprintf " (%s)" (String.trim msg)
            | _ -> ""))
    | _ | (exception Yojson.Json_error _) -> ""
  in
  Camavel_http.Client.redact ~secrets
    (Printf.sprintf "%s returned HTTP %d%s" label status_code detail)

let exchange_code t ~code ?code_verifier () =
  let clean_code = String.trim code in
  if String.length clean_code = 0 then Error Missing_authorization_code
  else if Provider.pkce t.provider && Option.is_none code_verifier then
    Error
      (Token_exchange_failed "PKCE code_verifier is required for this provider")
  else
    let client_secret = Provider.client_secret t.provider in
    let redact_secrets =
      client_secret :: (match code_verifier with Some v -> [ v ] | None -> [])
    in
    let base_fields =
      [
        ("grant_type", "authorization_code");
        ("code", clean_code);
        ("redirect_uri", Uri.to_string (Provider.redirect_uri t.provider));
      ]
    in
    let auth_fields, basic_auth =
      match Provider.token_auth_method t.provider with
      | Provider.Form_body ->
          ( [
              ("client_id", Provider.client_id t.provider);
              ( "client_secret",
                Camavel_http.Secret.expose_for_crypto client_secret );
            ],
            None )
      | Provider.Basic_auth ->
          ([], Some (Provider.client_id t.provider, client_secret))
    in
    let pkce_fields =
      match code_verifier with
      | None -> []
      | Some v -> [ ("code_verifier", Camavel_http.Secret.expose_for_crypto v) ]
    in
    let form = base_fields @ auth_fields @ pkce_fields in
    let headers =
      [ ("Accept", "application/json"); ("User-Agent", t.user_agent) ]
    in
    let token_url = Uri.to_string (Provider.token_endpoint t.provider) in
    match
      Camavel_http.Client.post_form t.client ~headers ?basic_auth
        ~redact_secrets token_url form
    with
    | Error err ->
        Error
          (Token_exchange_failed
             (Camavel_http.Client.redact ~secrets:redact_secrets
                (Camavel_http.Client.error_to_string err)))
    | Ok resp -> (
        if not (Camavel_http.Client.is_success resp) then
          Error
            (Token_exchange_failed
               (extract_oauth_http_error ~secrets:redact_secrets
                  ~label:"Token endpoint" resp))
        else
          match
            Camavel_http.Client.response_json ~url:token_url ~redact_secrets
              resp
          with
          | Error err ->
              Error
                (Token_exchange_failed
                   (Camavel_http.Client.redact ~secrets:redact_secrets
                      (Camavel_http.Client.error_to_string err)))
          | Ok json -> (
              let checked =
                match Provider.userinfo_mode t.provider with
                | Standard_oidc -> User_id.check_token_response json
                | Github _ | Custom_parser _ | Custom_fetcher _ -> Ok ()
              in
              match Result.bind checked (fun () -> Token.of_yojson json) with
              | Error msg ->
                  Error
                    (Token_exchange_failed
                       (Camavel_http.Client.redact ~secrets:redact_secrets msg))
              | Ok tokens -> Ok tokens))

let get_userinfo_json t ~tokens ~label uri =
  let secrets =
    [ tokens.Token.access_token; Provider.client_secret t.provider ]
  in
  let url = Uri.to_string uri in
  let headers =
    [ ("Accept", "application/json"); ("User-Agent", t.user_agent) ]
  in
  match
    Camavel_http.Client.get t.client ~headers ~bearer_token:tokens.access_token
      ~redact_secrets:secrets url
  with
  | Error err ->
      Error
        (Userinfo_failed
           (Camavel_http.Client.redact ~secrets
              (Camavel_http.Client.error_to_string err)))
  | Ok resp -> (
      if not (Camavel_http.Client.is_success resp) then
        Error (Userinfo_failed (extract_oauth_http_error ~secrets ~label resp))
      else
        match
          Camavel_http.Client.response_json ~url ~redact_secrets:secrets resp
        with
        | Error err ->
            Error
              (Userinfo_failed
                 (Camavel_http.Client.redact ~secrets
                    (Camavel_http.Client.error_to_string err)))
        | Ok json -> Ok json)

let log_src = Logs.Src.create "camavel.socialite" ~doc:"Camavel social sign-in"

let warn_outer_whitespace (user : User.t) =
  if String.trim user.provider_user_id <> user.provider_user_id then
    Logs.warn ~src:log_src (fun log ->
        log
          "The provider %S sent a user ID that starts or ends with whitespace. \
           It is used unchanged. Releases before 0.4.0 removed the whitespace \
           from IDs in userinfo responses, so an account that was linked \
           before may not be found. See \"Subject identifiers\" on the Camavel \
           upgrade page."
          user.provider)

let fetch_user t (tokens : Token.t) =
  let secrets = [ tokens.access_token; Provider.client_secret t.provider ] in
  let provider_id = Provider.id t.provider in
  match Provider.userinfo_mode t.provider with
  | Provider.Standard_oidc -> (
      match
        get_userinfo_json t ~tokens ~label:"Userinfo endpoint"
          (Provider.userinfo_endpoint t.provider)
      with
      | Error _ as err -> err
      | Ok json -> (
          match
            Result.bind
              (Provider.parse_oidc_userinfo ~provider:provider_id json)
              (fun user ->
                User_id.check_id_token tokens ~userinfo:json
                |> Result.map (fun () -> user))
          with
          | Ok user ->
              warn_outer_whitespace user;
              Ok user
          | Error msg ->
              Error (Userinfo_failed (Camavel_http.Client.redact ~secrets msg)))
      )
  | Provider.Github { emails_endpoint } -> (
      match
        get_userinfo_json t ~tokens ~label:"GitHub /user endpoint"
          (Provider.userinfo_endpoint t.provider)
      with
      | Error _ as err -> err
      | Ok user_json -> (
          let emails_res =
            match emails_endpoint with
            | None -> Ok None
            | Some emails_uri ->
                Result.map Option.some
                  (get_userinfo_json t ~tokens
                     ~label:"GitHub /user/emails endpoint" emails_uri)
          in
          match emails_res with
          | Error _ as err -> err
          | Ok emails_json -> (
              match
                Provider.parse_github_user ~provider:provider_id ?emails_json
                  user_json
              with
              | Ok user ->
                  warn_outer_whitespace user;
                  Ok user
              | Error msg ->
                  Error
                    (Userinfo_failed (Camavel_http.Client.redact ~secrets msg)))
          ))
  | Provider.Custom_parser parser -> (
      match
        get_userinfo_json t ~tokens ~label:"Userinfo endpoint"
          (Provider.userinfo_endpoint t.provider)
      with
      | Error _ as err -> err
      | Ok json -> (
          match parser ~provider:provider_id json with
          | Ok user -> Ok user
          | Error msg ->
              Error (Userinfo_failed (Camavel_http.Client.redact ~secrets msg)))
      )
  | Provider.Custom_fetcher fetcher -> (
      match fetcher ~client:t.client ~tokens with
      | Ok user -> Ok user
      | Error msg ->
          Error (Userinfo_failed (Camavel_http.Client.redact ~secrets msg)))

let handle_callback t ~session req =
  match verify_callback t ~session req with
  | Error _ as err -> err
  | Ok (code, pending) -> (
      match exchange_code t ~code ?code_verifier:pending.code_verifier () with
      | Error _ as err -> err
      | Ok tokens -> (
          match fetch_user t tokens with
          | Error _ as err -> err
          | Ok user ->
              Ok
                {
                  user;
                  tokens;
                  redirect_to = pending.redirect_to;
                  nonce = pending.nonce;
                }))
