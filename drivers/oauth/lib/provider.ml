(* MIT License. OAuth2/OIDC provider presets (GitHub, Google, OIDC Discovery). *)

type kind = Github | Google | Oidc of { name : string; issuer : string }

type endpoints = {
  issuer : string option;
  authorization_endpoint : Uri.t;
  token_endpoint : Uri.t;
  jwks_uri : Uri.t option;
  userinfo_endpoint : Uri.t option;
  emails_endpoint : Uri.t option;
}

type config = {
  kind : kind;
  provider_id : string;
  client_id : string;
  client_secret : Camavel.Secret.t;
  redirect_uri : Uri.t;
  scopes : string list;
  endpoints : endpoints;
  require_oidc_id_token : bool;
  id_token_policy : Jwk_verify.Policy.t;
  trusted_audiences : string list;
  allow_insecure_http_for_tests : bool;
}

let is_valid_slug s =
  let len = String.length s in
  if len < 1 || len > 64 then false
  else
    let ok_start = function 'a' .. 'z' | '0' .. '9' -> true | _ -> false in
    let ok_rest = function
      | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true
      | _ -> false
    in
    if not (ok_start s.[0]) then false
    else
      let rec loop i =
        if i >= len then true else if ok_rest s.[i] then loop (i + 1) else false
      in
      loop 1

let validate_uri ~allow_http ~label uri =
  match (Uri.scheme uri, Uri.host uri) with
  | Some "https", Some h when String.length (String.trim h) > 0 -> Ok ()
  | Some "http", Some h when allow_http && String.length (String.trim h) > 0 ->
      Ok ()
  | Some s, _ ->
      Error (Printf.sprintf "%s must use https:// scheme (got %S)" label s)
  | None, _ ->
      Error (Printf.sprintf "%s must specify a valid scheme and host" label)

let validate_endpoints ~allow_http (ep : endpoints) =
  let check_opt label = function
    | None -> Ok ()
    | Some u -> validate_uri ~allow_http ~label u
  in
  match
    ( validate_uri ~allow_http ~label:"authorization_endpoint"
        ep.authorization_endpoint,
      validate_uri ~allow_http ~label:"token_endpoint" ep.token_endpoint,
      check_opt "jwks_uri" ep.jwks_uri,
      check_opt "userinfo_endpoint" ep.userinfo_endpoint,
      check_opt "emails_endpoint" ep.emails_endpoint )
  with
  | Ok (), Ok (), Ok (), Ok (), Ok () -> Ok ()
  | Error e, _, _, _, _
  | _, Error e, _, _, _
  | _, _, Error e, _, _
  | _, _, _, Error e, _
  | _, _, _, _, Error e ->
      Error e

let validate_common ~provider_id ~client_id ~redirect_uri ~endpoints
    ~allow_insecure_http_for_tests =
  if not (is_valid_slug provider_id) then
    Error (Printf.sprintf "Invalid OAuth provider_id slug %S" provider_id)
  else if String.length (String.trim client_id) = 0 then
    Error "OAuth client_id must not be empty"
  else
    match
      validate_uri ~allow_http:allow_insecure_http_for_tests
        ~label:"redirect_uri" redirect_uri
    with
    | Error _ as err -> err
    | Ok () ->
        validate_endpoints ~allow_http:allow_insecure_http_for_tests endpoints

let default_github_endpoints =
  {
    issuer = None;
    authorization_endpoint =
      Uri.of_string "https://github.com/login/oauth/authorize";
    token_endpoint = Uri.of_string "https://github.com/login/oauth/access_token";
    jwks_uri = None;
    userinfo_endpoint = Some (Uri.of_string "https://api.github.com/user");
    emails_endpoint = Some (Uri.of_string "https://api.github.com/user/emails");
  }

let default_google_endpoints =
  {
    issuer = Some "https://accounts.google.com";
    authorization_endpoint =
      Uri.of_string "https://accounts.google.com/o/oauth2/v2/auth";
    token_endpoint = Uri.of_string "https://oauth2.googleapis.com/token";
    jwks_uri = Some (Uri.of_string "https://www.googleapis.com/oauth2/v3/certs");
    userinfo_endpoint =
      Some (Uri.of_string "https://openidconnect.googleapis.com/v1/userinfo");
    emails_endpoint = None;
  }

let check_trusted_audiences audiences =
  Trusted_audiences.check audiences
  |> Result.map_error (fun message -> "trusted_audiences " ^ message)

let github ~client_id ~client_secret ~redirect_uri
    ?(scopes = [ "read:user"; "user:email" ])
    ?(endpoints = default_github_endpoints)
    ?(allow_insecure_http_for_tests = false) () =
  match
    validate_common ~provider_id:"github" ~client_id ~redirect_uri ~endpoints
      ~allow_insecure_http_for_tests
  with
  | Error _ as err -> err
  | Ok () ->
      Ok
        {
          kind = Github;
          provider_id = "github";
          client_id = String.trim client_id;
          client_secret;
          redirect_uri;
          scopes;
          endpoints;
          require_oidc_id_token = false;
          id_token_policy = Jwk_verify.Policy.default;
          trusted_audiences = [];
          allow_insecure_http_for_tests;
        }

let google ~client_id ~client_secret ~redirect_uri
    ?(scopes = [ "openid"; "email"; "profile" ])
    ?(endpoints = default_google_endpoints)
    ?(id_token_policy = Jwk_verify.Policy.default) ?(trusted_audiences = [])
    ?(allow_insecure_http_for_tests = false) () =
  match
    ( validate_common ~provider_id:"google" ~client_id ~redirect_uri ~endpoints
        ~allow_insecure_http_for_tests,
      check_trusted_audiences trusted_audiences )
  with
  | (Error _ as err), _ | _, (Error _ as err) -> err
  | Ok (), Ok () ->
      Ok
        {
          kind = Google;
          provider_id = "google";
          client_id = String.trim client_id;
          client_secret;
          redirect_uri;
          scopes;
          endpoints;
          require_oidc_id_token = true;
          id_token_policy;
          trusted_audiences;
          allow_insecure_http_for_tests;
        }

let read_bounded_body ~max_bytes body =
  let reader = Eio.Buf_read.of_flow ~max_size:(max_bytes + 1) body in
  try Ok (Eio.Buf_read.take_all reader)
  with Eio.Buf_read.Buffer_limit_exceeded ->
    Error (Printf.sprintf "HTTP response body exceeded %d byte limit" max_bytes)

let assoc_str fields k =
  match List.assoc_opt k fields with Some (`String s) -> Some s | _ -> None

let oidc_discover ~net ~clock ?https ~name ~issuer ~client_id ~client_secret
    ~redirect_uri ?(scopes = [ "openid"; "email"; "profile" ])
    ?(id_token_policy = Jwk_verify.Policy.default) ?(trusted_audiences = [])
    ?(allow_insecure_http_for_tests = false) () =
  let slug = String.lowercase_ascii (String.trim name) in
  let clean_issuer = String.trim issuer in
  let issuer_uri = Uri.of_string clean_issuer in
  if not (is_valid_slug slug) then
    Error (Printf.sprintf "Invalid OIDC provider name slug %S" name)
  else if slug = "google" || slug = "github" then
    Error
      (Printf.sprintf
         "OIDC provider name %S belongs to a built-in provider. Use another \
          name, or Provider.%s"
         slug slug)
  else
    match
      ( validate_uri ~allow_http:allow_insecure_http_for_tests ~label:"issuer"
          issuer_uri,
        check_trusted_audiences trusted_audiences )
    with
    | (Error _ as err), _ | _, (Error _ as err) -> err
    | Ok (), Ok () -> (
        let base =
          if String.ends_with ~suffix:"/" clean_issuer then
            String.sub clean_issuer 0 (String.length clean_issuer - 1)
          else clean_issuer
        in
        let discovery_uri =
          Uri.of_string (base ^ "/.well-known/openid-configuration")
        in
        let generic_net = (net :> [ `Generic ] Eio.Net.ty Eio.Resource.t) in
        let client = Cohttp_eio.Client.make ~https generic_net in
        let fetch_res =
          Eio.Time.with_timeout clock 10.0 (fun () ->
              try
                Eio.Switch.run (fun sw ->
                    let headers =
                      Http.Header.of_list [ ("Accept", "application/json") ]
                    in
                    let resp, body =
                      Cohttp_eio.Client.get client ~sw ~headers discovery_uri
                    in
                    let status = Http.Response.status resp in
                    match read_bounded_body ~max_bytes:65_536 body with
                    | Error msg -> Ok (Error msg)
                    | Ok raw ->
                        if Http.Status.to_int status <> 200 then
                          Ok
                            (Error
                               (Printf.sprintf "OIDC discovery returned HTTP %d"
                                  (Http.Status.to_int status)))
                        else Ok (Ok raw))
              with
              | Eio.Cancel.Cancelled _ as exn -> raise exn
              | exn ->
                  Ok
                    (Error
                       ("OIDC discovery HTTP error: " ^ Printexc.to_string exn)))
        in
        match fetch_res with
        | Error `Timeout -> Error "OIDC discovery request timed out (10s)"
        | Ok (Error msg) -> Error msg
        | Ok (Ok raw) -> (
            match Yojson.Safe.from_string raw with
            | exception Yojson.Json_error msg ->
                Error ("Invalid OIDC discovery JSON: " ^ msg)
            | `Assoc fields -> (
                match
                  ( assoc_str fields "issuer",
                    assoc_str fields "authorization_endpoint",
                    assoc_str fields "token_endpoint",
                    assoc_str fields "jwks_uri" )
                with
                | None, _, _, _ -> Error "OIDC discovery missing 'issuer'"
                | Some disc_iss, _, _, _
                  when not (String.equal disc_iss clean_issuer) ->
                    Error
                      (Printf.sprintf
                         "OIDC discovery issuer mismatch: expected %S, got %S"
                         clean_issuer disc_iss)
                | Some disc_iss, Some auth_ep, Some tok_ep, Some jwks_ep -> (
                    let endpoints =
                      {
                        issuer = Some disc_iss;
                        authorization_endpoint = Uri.of_string auth_ep;
                        token_endpoint = Uri.of_string tok_ep;
                        jwks_uri = Some (Uri.of_string jwks_ep);
                        userinfo_endpoint =
                          Option.map Uri.of_string
                            (assoc_str fields "userinfo_endpoint");
                        emails_endpoint = None;
                      }
                    in
                    match
                      validate_common ~provider_id:slug ~client_id ~redirect_uri
                        ~endpoints ~allow_insecure_http_for_tests
                    with
                    | Error _ as err -> err
                    | Ok () ->
                        Ok
                          {
                            kind = Oidc { name = slug; issuer = disc_iss };
                            provider_id = slug;
                            client_id = String.trim client_id;
                            client_secret;
                            redirect_uri;
                            scopes;
                            endpoints;
                            require_oidc_id_token = true;
                            id_token_policy;
                            trusted_audiences;
                            allow_insecure_http_for_tests;
                          })
                | _ ->
                    Error
                      "OIDC discovery missing required authorization_endpoint, \
                       token_endpoint, or jwks_uri")
            | _ -> Error "OIDC discovery document must be a JSON object"))

let boot_issue ~key ~code ~message : Camavel.Config.Boot_error.t =
  [ { Camavel.Config.Boot_error.key; code; message } ]

let decode_trusted_audiences ~key src =
  match Camavel.Config.Source.get src key with
  | None -> Ok []
  | Some raw ->
      Trusted_audiences.parse raw
      |> Result.map_error (fun message ->
          boot_issue ~key ~code:"invalid_list"
            ~message:
              (Printf.sprintf
                 "%s %s. Use a comma-separated list, or remove the variable" key
                 message))

let decode_provider ~prefix ~build ~audiences src =
  let open Camavel.Config.Source.Syntax in
  let cid_key = prefix ^ "_CLIENT_ID" in
  let sec_key = prefix ^ "_CLIENT_SECRET" in
  let red_key = prefix ^ "_REDIRECT_URI" in
  let cid_res = Camavel.Config.Source.require_nonempty src ~key:cid_key in
  let sec_res =
    match Camavel.Config.Source.require_nonempty src ~key:sec_key with
    | Error _ as err -> err
    | Ok raw -> (
        match Camavel.Secret.of_nonempty_token raw with
        | Ok s -> Ok s
        | Error `Empty ->
            Error
              (boot_issue ~key:sec_key ~code:"empty"
                 ~message:(sec_key ^ " must not be empty")))
  in
  let red_res = Camavel.Config.Source.require_nonempty src ~key:red_key in
  let combined =
    let+ client_id = cid_res
    and+ client_secret = sec_res
    and+ red_raw = red_res
    and+ trusted_audiences =
      audiences ~key:(prefix ^ "_TRUSTED_AUDIENCES") src
    in
    ( client_id,
      client_secret,
      Uri.of_string (String.trim red_raw),
      trusted_audiences )
  in
  match combined with
  | Error _ as err -> err
  | Ok (client_id, client_secret, redirect_uri, trusted_audiences) -> (
      match
        build ~client_id ~client_secret ~redirect_uri ~trusted_audiences ()
      with
      | Ok cfg -> Ok cfg
      | Error msg ->
          Error (boot_issue ~key:red_key ~code:"invalid_provider" ~message:msg))

let decode_github src =
  decode_provider ~prefix:"OAUTH_GITHUB"
    ~audiences:(fun ~key src ->
      match Camavel.Config.Source.get src key with
      | None -> Ok []
      | Some _ ->
          Error
            (boot_issue ~key ~code:"unsupported"
               ~message:
                 (key
                ^ " has no effect, because GitHub sign-in does not use ID \
                   tokens. Remove the variable")))
    ~build:(fun
        ~client_id ~client_secret ~redirect_uri ~trusted_audiences:_ () ->
      github ~client_id ~client_secret ~redirect_uri ())
    src

let decode_google src =
  decode_provider ~prefix:"OAUTH_GOOGLE" ~audiences:decode_trusted_audiences
    ~build:(fun ~client_id ~client_secret ~redirect_uri ~trusted_audiences () ->
      google ~client_id ~client_secret ~redirect_uri ~trusted_audiences ())
    src

let pp_config fmt cfg =
  Format.fprintf fmt
    "{ provider_id = %S; client_id = %S; client_secret = %a; redirect_uri = \
     %S; require_oidc_id_token = %b }"
    cfg.provider_id cfg.client_id Camavel.Secret.pp cfg.client_secret
    (Uri.to_string cfg.redirect_uri)
    cfg.require_oidc_id_token
