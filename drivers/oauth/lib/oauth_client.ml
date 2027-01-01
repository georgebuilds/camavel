(* MIT License. Pure-OCaml Eio OAuth2 PKCE S256 + OIDC callback client. *)

type mode = Login | Link_existing_account

type token_set = {
  access_token : Camavel.Secret.t;
  token_type : string;
  expires_in_s : int option;
  refresh_token : Camavel.Secret.t option;
  id_token : Camavel.Secret.t option;
  scope : string option;
}

type profile = {
  provider : string;
  provider_user_id : string;
  email : string option;
  email_verified : bool;
  display_name : string option;
  avatar_url : string option;
  tokens : token_set;
}

type error =
  | Provider_denied of { error : string; description : string option }
  | Missing_pending_state
  | Expired_pending_state
  | State_mismatch
  | Provider_mismatch
  | Missing_authorization_code
  | Token_exchange_failed of string
  | Id_token_verification_failed of Jwk_verify.verify_error
  | Userinfo_failed of string

let pp_secret_opt fmt = function
  | None -> Format.pp_print_string fmt "None"
  | Some s -> Format.fprintf fmt "Some(%a)" Camavel.Secret.pp s

let pp_token_set fmt ts =
  Format.fprintf fmt
    "{ access_token = %a; token_type = %S; expires_in_s = %s; refresh_token = \
     %a; id_token = %a }"
    Camavel.Secret.pp ts.access_token ts.token_type
    (match ts.expires_in_s with Some n -> string_of_int n | None -> "None")
    pp_secret_opt ts.refresh_token pp_secret_opt ts.id_token

let pp_profile fmt p =
  Format.fprintf fmt
    "{ provider = %S; provider_user_id = %S; email = %s; email_verified = %b; \
     tokens = %a }"
    p.provider p.provider_user_id
    (Option.value ~default:"None" p.email)
    p.email_verified pp_token_set p.tokens

let pp_error fmt = function
  | Provider_denied { error; description } ->
      Format.fprintf fmt "OAuth provider denied (%s): %s" error
        (Option.value ~default:"" description)
  | Missing_pending_state ->
      Format.pp_print_string fmt "Missing pending OAuth state in session"
  | Expired_pending_state ->
      Format.pp_print_string fmt "Pending OAuth state has expired"
  | State_mismatch -> Format.pp_print_string fmt "OAuth CSRF state mismatch"
  | Provider_mismatch ->
      Format.pp_print_string fmt "OAuth callback provider mismatch"
  | Missing_authorization_code ->
      Format.pp_print_string fmt "OAuth callback missing authorization code"
  | Token_exchange_failed msg ->
      Format.fprintf fmt "OAuth token exchange failed: %s" msg
  | Id_token_verification_failed err ->
      Format.fprintf fmt "OIDC ID-token verification failed: %a"
        Jwk_verify.pp_verify_error err
  | Userinfo_failed msg ->
      Format.fprintf fmt "OAuth userinfo fetch failed: %s" msg

(* Ages and intervals need both clocks. The monotonic clock stops while a Linux
   host is suspended, and the wall clock can be set back. *)
type instant = { monotonic : Mtime.t; wall_s : float }

type key_state = {
  cached : (Jwk_verify.Key_set.t * instant) option;
      (** The last key set that could be read, and when it was requested. *)
  finished_requests : int;
  last_result : (Jwk_verify.Key_set.t, string) result;
  last_forced : instant option;  (** When the last forced request started. *)
}

let key_cache_lifetime = Mtime.Span.(300 * s)
let forced_request_interval = Mtime.Span.(30 * s)

type t = {
  client : Cohttp_eio.Client.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  monotonic_now : unit -> Mtime.t;
  state_ttl_s : int;
  external_verifiers : Jwk_verify.External_verifier.t list;
  config : Provider.config;
  key_state_mu : Eio.Mutex.t;
  key_state : key_state ref;
  key_request_mu : Eio.Mutex.t;  (** Held during a JWKS request. *)
}

let pending_session_key = "oauth.pending"

let mode_to_string = function
  | Login -> "login"
  | Link_existing_account -> "link"

let mode_of_string = function
  | "link" -> Some Link_existing_account
  | "login" -> Some Login
  | _ -> None

(* Without this check, every sign-in with the algorithm would fail later. *)
let require_external_verifiers policy verifiers =
  List.iter
    (fun (alg, name) ->
      let connected =
        List.filter
          (fun v -> Jwk_verify.External_verifier.alg v = alg)
          verifiers
      in
      if
        Jwk_verify.Policy.allows policy alg
        && List.compare_length_with connected 1 <> 0
      then
        invalid_arg
          (Printf.sprintf
             "Oauth_client.create: id_token_policy lists %s, which needs \
              exactly one external verifier"
             name))
    Jwk_verify.
      [
        (ML_DSA_44, "ML-DSA-44");
        (ML_DSA_65, "ML-DSA-65");
        (ML_DSA_87, "ML-DSA-87");
      ]

let create ~net ~clock ?https ?(state_ttl_s = 600) ?(external_verifiers = [])
    config =
  if state_ttl_s < 30 || state_ttl_s > 3600 then
    invalid_arg "Oauth_client.create: state_ttl_s must be between 30 and 3600";
  (match config.Provider.kind with
  | (Google | Oidc _)
    when (not config.require_oidc_id_token)
         && not Jwk_verify.Policy.(equal config.id_token_policy default) ->
      invalid_arg
        "Oauth_client.create: id_token_policy has no effect when \
         require_oidc_id_token is false"
  | Google | Oidc _ | Github -> ());
  (match Trusted_audiences.check config.trusted_audiences with
  | Ok () when config.require_oidc_id_token || config.trusted_audiences = [] ->
      ()
  | Ok () ->
      invalid_arg
        "Oauth_client.create: trusted_audiences has no effect when \
         require_oidc_id_token is false"
  | Error message ->
      invalid_arg ("Oauth_client.create: trusted_audiences " ^ message));
  if config.require_oidc_id_token then
    require_external_verifiers config.id_token_policy external_verifiers;
  (match Provider_names.claim config with
  | Ok () -> ()
  | Error message -> invalid_arg ("Oauth_client.create: " ^ message));
  let generic_net = (net :> [ `Generic ] Eio.Net.ty Eio.Resource.t) in
  let client = Cohttp_eio.Client.make ~https generic_net in
  {
    client;
    clock;
    monotonic_now = Mtime_clock.now;
    state_ttl_s;
    external_verifiers;
    config;
    key_state_mu = Eio.Mutex.create ();
    key_state =
      ref
        {
          cached = None;
          finished_requests = 0;
          last_result = Error "The provider's keys were not requested yet";
          last_forced = None;
        };
    key_request_mu = Eio.Mutex.create ();
  }

let begin_authorization t ~session ?(mode = Login) ?redirect_to () =
  let pkce = Pkce.generate () in
  let state = Pkce.random_token ~bytes:32 () in
  let nonce = Pkce.random_token ~bytes:32 () in
  let now_s = Eio.Time.now t.clock in
  let safe_redirect =
    match redirect_to with
    | None -> None
    | Some raw ->
        let sanitized =
          Camavel.Auth.sanitize_intended_path ~default:"" (Some raw)
        in
        if String.length sanitized > 0 then Some sanitized else None
  in
  let pending_json =
    `Assoc
      [
        ("provider", `String t.config.provider_id);
        ("state", `String state);
        ("nonce", `String nonce);
        ( "verifier",
          `String (Camavel.Secret.expose_for_crypto pkce.code_verifier) );
        ("mode", `String (mode_to_string mode));
        ( "redirectTo",
          match safe_redirect with Some s -> `String s | None -> `Null );
        ("createdAt", `Float now_s);
      ]
  in
  Camavel_http.Session.put session ~key:pending_session_key
    (Yojson.Safe.to_string pending_json);
  let params =
    [
      ("response_type", [ "code" ]);
      ("client_id", [ t.config.client_id ]);
      ("redirect_uri", [ Uri.to_string t.config.redirect_uri ]);
      ("scope", [ String.concat " " t.config.scopes ]);
      ("state", [ state ]);
      ("code_challenge", [ pkce.code_challenge ]);
      ("code_challenge_method", [ pkce.challenge_method ]);
    ]
    @ if t.config.require_oidc_id_token then [ ("nonce", [ nonce ]) ] else []
  in
  let target_uri =
    Uri.add_query_params t.config.endpoints.authorization_endpoint params
  in
  Camavel_http.Response.redirect ~status:Camavel_http.Status.found
    (Uri.to_string target_uri)
  |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"

let read_bounded_body ~max_bytes body =
  let reader = Eio.Buf_read.of_flow ~max_size:(max_bytes + 1) body in
  try Ok (Eio.Buf_read.take_all reader)
  with Eio.Buf_read.Buffer_limit_exceeded ->
    Error (Printf.sprintf "HTTP response exceeded %d byte limit" max_bytes)

let http_get_json t ~headers uri =
  let res =
    Eio.Time.with_timeout t.clock 10.0 (fun () ->
        try
          Eio.Switch.run (fun sw ->
              let resp, body =
                Cohttp_eio.Client.get t.client ~sw ~headers uri
              in
              let code = Http.Status.to_int (Http.Response.status resp) in
              match read_bounded_body ~max_bytes:131_072 body with
              | Error msg -> Ok (Error msg)
              | Ok raw -> (
                  if code < 200 || code >= 300 then
                    Ok (Error (Printf.sprintf "HTTP %d from provider" code))
                  else
                    try Ok (Ok (Yojson.Safe.from_string raw))
                    with Yojson.Json_error msg ->
                      Ok (Error ("Invalid JSON from provider: " ^ msg))))
        with
        | Eio.Cancel.Cancelled _ as exn -> raise exn
        | exn -> Ok (Error ("HTTP GET error: " ^ Printexc.to_string exn)))
  in
  match res with
  | Error `Timeout -> Error "Provider HTTP request timed out"
  | Ok r -> r

let user_agent = "Camavel-OAuth/" ^ Camavel.Version.current

let http_post_form_json t ~uri form_pairs =
  let encoded =
    Uri.encoded_of_query (List.map (fun (k, v) -> (k, [ v ])) form_pairs)
  in
  let headers =
    Http.Header.of_list
      [
        ("Content-Type", "application/x-www-form-urlencoded");
        ("Accept", "application/json");
        ("User-Agent", user_agent);
      ]
  in
  let res =
    Eio.Time.with_timeout t.clock 10.0 (fun () ->
        try
          Eio.Switch.run (fun sw ->
              let body = Cohttp_eio.Body.of_string encoded in
              let resp, resp_body =
                Cohttp_eio.Client.post t.client ~sw ~headers ~body uri
              in
              let code = Http.Status.to_int (Http.Response.status resp) in
              match read_bounded_body ~max_bytes:131_072 resp_body with
              | Error msg -> Ok (Error msg)
              | Ok raw -> (
                  if code < 200 || code >= 300 then
                    Ok
                      (Error
                         (Printf.sprintf "Token endpoint returned HTTP %d" code))
                  else
                    try Ok (Ok (Yojson.Safe.from_string raw))
                    with Yojson.Json_error msg ->
                      Ok (Error ("Invalid token response JSON: " ^ msg))))
        with
        | Eio.Cancel.Cancelled _ as exn -> raise exn
        | exn -> Ok (Error ("Token HTTP POST error: " ^ Printexc.to_string exn)))
  in
  match res with
  | Error `Timeout -> Error "Token exchange timed out"
  | Ok r -> r

let assoc_str fields key =
  match List.assoc_opt key fields with Some (`String s) -> Some s | _ -> None

let assoc_int fields key =
  match List.assoc_opt key fields with
  | Some (`Int n) -> Some n
  | Some (`Float f) -> Some (int_of_float f)
  | _ -> None

let parse_token_set = function
  | `Assoc fields -> (
      match assoc_str fields "error" with
      | Some err ->
          let desc = assoc_str fields "error_description" in
          Error
            (Printf.sprintf "Provider token error %s%s" err
               (match desc with Some d -> ": " ^ d | None -> ""))
      | None -> (
          match assoc_str fields "access_token" with
          | None -> Error "Token response missing access_token"
          | Some raw_access -> (
              match Camavel.Secret.of_nonempty_token raw_access with
              | Error `Empty ->
                  Error "Token response contained empty access_token"
              | Ok access_token ->
                  let token_type =
                    Option.value ~default:"Bearer"
                      (assoc_str fields "token_type")
                  in
                  let expires_in_s = assoc_int fields "expires_in" in
                  let refresh_token =
                    Option.bind (assoc_str fields "refresh_token") (fun s ->
                        Result.to_option (Camavel.Secret.of_nonempty_token s))
                  in
                  let id_token =
                    Option.bind (assoc_str fields "id_token") (fun s ->
                        Result.to_option (Camavel.Secret.of_nonempty_token s))
                  in
                  let scope = assoc_str fields "scope" in
                  Ok
                    {
                      access_token;
                      token_type;
                      expires_in_s;
                      refresh_token;
                      id_token;
                      scope;
                    })))
  | _ -> Error "Expected JSON object from token endpoint"

let read_key_state t =
  Eio.Mutex.use_ro t.key_state_mu (fun () -> !(t.key_state))

let update_key_state t f =
  Eio.Mutex.use_rw ~protect:true t.key_state_mu (fun () ->
      t.key_state := f !(t.key_state))

let instant_now t =
  { monotonic = t.monotonic_now (); wall_s = Eio.Time.now t.clock }

(* The clock that shows more elapsed time decides. A wall clock that was set
   back shows less, so the monotonic clock then decides alone. *)
let is_within t span start =
  let now = instant_now t in
  Mtime.Span.compare (Mtime.span start.monotonic now.monotonic) span < 0
  && now.wall_s -. start.wall_s < Mtime.Span.to_float_ns span /. 1e9

(* Callbacks that need the keys at the same time share one request: a caller
   that waited gets the result of the request that finished meanwhile. [seen] is
   the number of finished requests that the caller already knows about. Returns
   [None] when a forced request comes too soon after the last one. *)
let request_keys t ~seen ~forced jwks_uri =
  let answer =
    Eio.Mutex.use_ro t.key_request_mu @@ fun () ->
    let state = read_key_state t in
    if state.finished_requests <> seen then Some state.last_result
    else if
      forced
      && Option.fold ~none:false
           ~some:(is_within t forced_request_interval)
           state.last_forced
    then None
    else (
      Eio.Fiber.check ();
      (* The provider receives the request even when the browser that caused it
       goes away, so the request then still finishes and its result is kept. The
       timer in [http_get_json] also applies here, but it cannot interrupt a DNS
       lookup. *)
      Eio.Cancel.protect @@ fun () ->
      let started = instant_now t in
      if forced then
        update_key_state t (fun state ->
            { state with last_forced = Some started });
      let headers =
        Http.Header.of_list
          [ ("Accept", "application/json"); ("User-Agent", user_agent) ]
      in
      let result =
        Result.bind (http_get_json t ~headers jwks_uri) (fun json ->
            Jwk_verify.Key_set.of_json json
            |> Result.map
                 (Jwk_verify.Key_set.for_policy t.config.id_token_policy))
      in
      update_key_state t (fun state ->
          {
            state with
            cached =
              (match result with
              | Ok keys -> Some (keys, started)
              | Error _ -> state.cached);
            finished_requests = state.finished_requests + 1;
            last_result = result;
          });
      Some result)
  in
  (* A cancelled callback stops here, after it has left the lock. *)
  Eio.Fiber.check ();
  answer

let skip_reason (keys : Jwk_verify.Key_set.t) kid =
  List.find_map
    (fun (skipped : Jwk_verify.Key_set.skipped) ->
      if Option.is_some kid && skipped.kid = kid then Some skipped.reason
      else None)
    keys.skipped

let no_usable_keys_message (keys : Jwk_verify.Key_set.t) =
  let reasons =
    List.map (fun (s : Jwk_verify.Key_set.skipped) -> s.reason) keys.skipped
  in
  let describe reason =
    match List.length (List.filter (String.equal reason) reasons) with
    | 1 -> reason
    | count -> Printf.sprintf "%s (%d times)" reason count
  in
  "The provider does not publish a usable signing key"
  ^
  match List.sort_uniq String.compare reasons with
  | [] -> ""
  | distinct ->
      Printf.sprintf " (skipped: %s)"
        (String.concat ", " (List.map describe distinct))

(* Runs [verify] with the provider's keys. Keys from the cache can be older than
   the key that signed the token, so a new key ID requests them again. *)
let verify_with_provider_keys t ~jwks_uri verify =
  let finish (keys : Jwk_verify.Key_set.t) = function
    | Ok claims -> Ok claims
    | Error (Jwk_verify.Unknown_kid _) when keys.usable = [] ->
        Error (Token_exchange_failed (no_usable_keys_message keys))
    | Error (Jwk_verify.Unknown_kid (Some kid) as err) -> (
        match skip_reason keys (Some kid) with
        | Some reason ->
            Error
              (Token_exchange_failed
                 (Printf.sprintf
                    "The provider publishes signing key %S, but Camavel cannot \
                     use it (%s)"
                    kid reason))
        | None -> Error (Id_token_verification_failed err))
    | Error err -> Error (Id_token_verification_failed err)
  in
  let verify_keys (keys : Jwk_verify.Key_set.t) = verify keys.usable in
  let state = read_key_state t in
  let request = request_keys t ~seen:state.finished_requests jwks_uri in
  let finish_requested = function
    | Ok keys -> finish keys (verify_keys keys)
    | Error msg -> Error (Token_exchange_failed msg)
  in
  match state.cached with
  | Some (keys, requested) when is_within t key_cache_lifetime requested -> (
      match verify_keys keys with
      | Error (Jwk_verify.Unknown_kid kid) as outcome
        when Option.is_none (skip_reason keys kid) -> (
          match request ~forced:true with
          | Some result -> finish_requested result
          | None -> finish keys outcome)
      | outcome -> finish keys outcome)
  | Some _ | None -> (
      match request ~forced:false with
      | Some result -> finish_requested result
      | None -> Error (Token_exchange_failed "JWKS request was not made"))

let fetch_github_profile t ~tokens =
  let auth_headers =
    Http.Header.of_list
      [
        ( "Authorization",
          "Bearer " ^ Camavel.Secret.expose_for_crypto tokens.access_token );
        ("Accept", "application/json");
        ("User-Agent", user_agent);
      ]
  in
  match t.config.endpoints.userinfo_endpoint with
  | None -> Error (Userinfo_failed "GitHub userinfo_endpoint not configured")
  | Some user_uri -> (
      match http_get_json t ~headers:auth_headers user_uri with
      | Error msg -> Error (Userinfo_failed msg)
      | Ok (`Assoc fields) -> (
          let provider_user_id_opt =
            match List.assoc_opt "id" fields with
            | Some (`Int n) -> Some (string_of_int n)
            | Some (`Intlit s) -> Some s
            (* IDs are compared exactly, so nothing is trimmed. *)
            | Some (`String s) when String.trim s <> "" -> Some s
            | _ -> None
          in
          match provider_user_id_opt with
          | None ->
              Error
                (Userinfo_failed
                   "GitHub /user response has a missing, empty, or blank id")
          | Some provider_user_id ->
              let display_name =
                match assoc_str fields "name" with
                | Some s when String.length (String.trim s) > 0 -> Some s
                | _ -> assoc_str fields "login"
              in
              let avatar_url = assoc_str fields "avatar_url" in
              let email_res =
                match t.config.endpoints.emails_endpoint with
                | None -> Ok (assoc_str fields "email", false)
                | Some emails_uri -> (
                    match http_get_json t ~headers:auth_headers emails_uri with
                    | Error msg -> Error (Userinfo_failed msg)
                    | Ok (`List entries) -> (
                        let verified_primary =
                          List.find_map
                            (function
                              | `Assoc ef -> (
                                  match
                                    ( assoc_str ef "email",
                                      List.assoc_opt "primary" ef,
                                      List.assoc_opt "verified" ef )
                                  with
                                  | ( Some em,
                                      Some (`Bool true),
                                      Some (`Bool true) ) ->
                                      Some em
                                  | _ -> None)
                              | _ -> None)
                            entries
                        in
                        match verified_primary with
                        | Some em -> Ok (Some em, true)
                        | None ->
                            (* Never mark an unverified email as verified *)
                            let fallback_unverified =
                              List.find_map
                                (function
                                  | `Assoc ef -> (
                                      match
                                        ( assoc_str ef "email",
                                          List.assoc_opt "primary" ef )
                                      with
                                      | Some em, Some (`Bool true) -> Some em
                                      | _ -> None)
                                  | _ -> None)
                                entries
                            in
                            Ok (fallback_unverified, false))
                    | Ok _ ->
                        Error
                          (Userinfo_failed
                             "GitHub /user/emails did not return a JSON array"))
              in
              Result.map
                (fun (email, email_verified) ->
                  {
                    provider = t.config.provider_id;
                    provider_user_id;
                    email;
                    email_verified;
                    display_name;
                    avatar_url;
                    tokens;
                  })
                email_res)
      | Ok _ ->
          Error (Userinfo_failed "GitHub /user did not return JSON object"))

let warn_outer_whitespace (profile : profile) =
  if String.trim profile.provider_user_id <> profile.provider_user_id then
    Camavel.Telemetry.Log.warn ~component:"oauth"
      ~event:"oauth.subject_outer_whitespace"
      ~fields:[ ("provider", `String profile.provider) ]
      "The provider sent a user ID that starts or ends with whitespace. It is \
       used unchanged. Releases before 0.4.0 removed the whitespace from IDs \
       in userinfo responses, so an account that was linked before may not be \
       found. See \"Subject identifiers\" on the Camavel upgrade page."

let complete_callback t ~session req =
  (* 1. Atomically pop and remove pending state BEFORE any network exchange *)
  let pending_raw_opt =
    Camavel_http.Session.get session ~key:pending_session_key
  in
  Camavel_http.Session.remove session ~key:pending_session_key;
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
          let parsed_pending =
            match Yojson.Safe.from_string pending_raw with
            | exception Yojson.Json_error _ -> None
            | `Assoc fields -> (
                match
                  ( assoc_str fields "provider",
                    assoc_str fields "state",
                    assoc_str fields "nonce",
                    assoc_str fields "verifier",
                    Option.bind (assoc_str fields "mode") mode_of_string,
                    List.assoc_opt "createdAt" fields )
                with
                | ( Some prov,
                    Some expected_state,
                    Some expected_nonce,
                    Some verifier,
                    Some mode,
                    Some (`Float created_at_s) ) ->
                    let redirect_to = assoc_str fields "redirectTo" in
                    Some
                      ( prov,
                        expected_state,
                        expected_nonce,
                        verifier,
                        mode,
                        redirect_to,
                        created_at_s )
                | _ -> None)
            | _ -> None
          in
          match parsed_pending with
          | None -> Error Missing_pending_state
          | Some
              ( prov,
                expected_state,
                expected_nonce,
                verifier,
                mode,
                redirect_to,
                created_at_s ) -> (
              let now_s = Eio.Time.now t.clock in
              if not (String.equal prov t.config.provider_id) then
                Error Provider_mismatch
              else if
                now_s -. created_at_s > float_of_int t.state_ttl_s
                || created_at_s -. now_s > 60.0
              then Error Expired_pending_state
              else
                match Camavel_http.Request.query_param req "state" with
                | None -> Error State_mismatch
                | Some actual_state
                  when not
                         (Pkce.constant_time_equal expected_state actual_state)
                  ->
                    Error State_mismatch
                | Some _ -> (
                    match Camavel_http.Request.query_param req "code" with
                    | None -> Error Missing_authorization_code
                    | Some code when String.length (String.trim code) = 0 ->
                        Error Missing_authorization_code
                    | Some code -> (
                        let form =
                          [
                            ("grant_type", "authorization_code");
                            ("code", String.trim code);
                            ("redirect_uri", Uri.to_string t.config.redirect_uri);
                            ("client_id", t.config.client_id);
                            ( "client_secret",
                              Camavel.Secret.expose_for_crypto
                                t.config.client_secret );
                            ("code_verifier", verifier);
                          ]
                        in
                        match
                          http_post_form_json t
                            ~uri:t.config.endpoints.token_endpoint form
                        with
                        | Error msg -> Error (Token_exchange_failed msg)
                        | Ok tok_json -> (
                            match parse_token_set tok_json with
                            | Error msg -> Error (Token_exchange_failed msg)
                            | Ok tokens -> (
                                if t.config.require_oidc_id_token then
                                  match
                                    ( tokens.id_token,
                                      t.config.endpoints.jwks_uri,
                                      t.config.endpoints.issuer )
                                  with
                                  | None, _, _ ->
                                      Error
                                        (Id_token_verification_failed
                                           (Jwk_verify.Missing_claim "id_token"))
                                  | _, None, _ ->
                                      Error
                                        (Token_exchange_failed
                                           "OIDC provider missing jwks_uri")
                                  | _, _, None ->
                                      Error
                                        (Token_exchange_failed
                                           "OIDC provider missing expected \
                                            issuer")
                                  | ( Some id_tok_secret,
                                      Some jwks_uri,
                                      Some issuer ) -> (
                                      let raw_id_tok =
                                        Camavel.Secret.expose_for_crypto
                                          id_tok_secret
                                      in
                                      let policy = t.config.id_token_policy in
                                      let claims_res =
                                        match
                                          Jwk_verify.precheck_token ~policy
                                            raw_id_tok
                                        with
                                        | Error err ->
                                            Error
                                              (Id_token_verification_failed err)
                                        | Ok () ->
                                            verify_with_provider_keys t
                                              ~jwks_uri (fun jwks ->
                                                Jwk_verify.verify_id_token ~jwks
                                                  ~expected_issuer:issuer
                                                  ~expected_audience:
                                                    t.config.client_id
                                                  ~expected_nonce ~now_s ~policy
                                                  ~external_verifiers:
                                                    t.external_verifiers
                                                  ~trusted_audiences:
                                                    t.config.trusted_audiences
                                                  raw_id_tok)
                                      in
                                      match claims_res with
                                      | Error _ as err -> err
                                      | Ok claims ->
                                          let prof =
                                            {
                                              provider = t.config.provider_id;
                                              provider_user_id = claims.sub;
                                              email = claims.email;
                                              email_verified =
                                                claims.email_verified;
                                              display_name = claims.name;
                                              avatar_url = claims.picture;
                                              tokens;
                                            }
                                          in
                                          warn_outer_whitespace prof;
                                          Ok (prof, mode, redirect_to))
                                else
                                  match fetch_github_profile t ~tokens with
                                  | Error _ as err -> err
                                  | Ok prof ->
                                      warn_outer_whitespace prof;
                                      Ok (prof, mode, redirect_to))))))))

module For_tests = struct
  let with_monotonic_clock monotonic_now t = { t with monotonic_now }
end
