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

type jwks_cache = { jwks : Jwk_verify.jwks; fetched_at_s : float }

type t = {
  client : Cohttp_eio.Client.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  state_ttl_s : int;
  config : Provider.config;
  jwks_mu : Eio.Mutex.t;
  jwks_cache : jwks_cache option ref;
}

let pending_session_key = "oauth.pending"

let mode_to_string = function
  | Login -> "login"
  | Link_existing_account -> "link"

let mode_of_string = function
  | "link" -> Some Link_existing_account
  | "login" -> Some Login
  | _ -> None

let create ~net ~clock ?https ?(state_ttl_s = 600) config =
  if state_ttl_s < 30 || state_ttl_s > 3600 then
    invalid_arg "Oauth_client.create: state_ttl_s must be between 30 and 3600";
  let generic_net = (net :> [ `Generic ] Eio.Net.ty Eio.Resource.t) in
  let client = Cohttp_eio.Client.make ~https generic_net in
  {
    client;
    clock;
    state_ttl_s;
    config;
    jwks_mu = Eio.Mutex.create ();
    jwks_cache = ref None;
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

let http_post_form_json t ~uri form_pairs =
  let encoded =
    Uri.encoded_of_query (List.map (fun (k, v) -> (k, [ v ])) form_pairs)
  in
  let headers =
    Http.Header.of_list
      [
        ("Content-Type", "application/x-www-form-urlencoded");
        ("Accept", "application/json");
        ("User-Agent", "Camavel-OAuth/0.1");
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

let load_jwks t ~force_refresh jwks_uri =
  let now_s = Eio.Time.now t.clock in
  let cached =
    if force_refresh then None
    else
      Eio.Mutex.use_rw ~protect:true t.jwks_mu (fun () ->
          match !(t.jwks_cache) with
          | Some c when now_s -. c.fetched_at_s < 300.0 -> Some c.jwks
          | _ -> None)
  in
  match cached with
  | Some j -> Ok j
  | None -> (
      let headers =
        Http.Header.of_list
          [
            ("Accept", "application/json"); ("User-Agent", "Camavel-OAuth/0.1");
          ]
      in
      match http_get_json t ~headers jwks_uri with
      | Error msg -> Error msg
      | Ok json -> (
          match Jwk_verify.parse_jwks_json json with
          | Error msg -> Error msg
          | Ok jwks ->
              Eio.Mutex.use_rw ~protect:true t.jwks_mu (fun () ->
                  t.jwks_cache := Some { jwks; fetched_at_s = now_s });
              Ok jwks))

let fetch_github_profile t ~tokens =
  let auth_headers =
    Http.Header.of_list
      [
        ( "Authorization",
          "Bearer " ^ Camavel.Secret.expose_for_crypto tokens.access_token );
        ("Accept", "application/json");
        ("User-Agent", "Camavel-OAuth/0.1");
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
            | Some (`String s) when String.length (String.trim s) > 0 ->
                Some (String.trim s)
            | _ -> None
          in
          match provider_user_id_opt with
          | None -> Error (Userinfo_failed "GitHub /user response missing id")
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
                                      let verify_once ~force_refresh =
                                        match
                                          load_jwks t ~force_refresh jwks_uri
                                        with
                                        | Error msg ->
                                            Error (Token_exchange_failed msg)
                                        | Ok jwks -> (
                                            match
                                              Jwk_verify.verify_id_token ~jwks
                                                ~expected_issuer:issuer
                                                ~expected_audience:
                                                  t.config.client_id
                                                ~expected_nonce ~now_s
                                                ~policy:t.config.id_token_policy
                                                raw_id_tok
                                            with
                                            | Ok claims -> Ok claims
                                            | Error err ->
                                                Error
                                                  (Id_token_verification_failed
                                                     err))
                                      in
                                      let claims_res =
                                        match
                                          verify_once ~force_refresh:false
                                        with
                                        | Error
                                            (Id_token_verification_failed
                                               (Jwk_verify.Unknown_kid _)) ->
                                            verify_once ~force_refresh:true
                                        | other -> other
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
                                          Ok (prof, mode, redirect_to))
                                else
                                  match fetch_github_profile t ~tokens with
                                  | Error _ as err -> err
                                  | Ok prof -> Ok (prof, mode, redirect_to))))))
          ))
