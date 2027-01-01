(* MIT License. OAuth 2.0 / OIDC provider descriptors and userinfo parsers. *)

type token_auth_method = Form_body | Basic_auth

type userinfo_mode =
  | Standard_oidc
  | Github of { emails_endpoint : Uri.t option }
  | Custom_parser of
      (provider:string -> Yojson.Safe.t -> (User.t, string) result)
  | Custom_fetcher of
      (client:Camavel_http.Client.t ->
      tokens:Token.t ->
      (User.t, string) result)

type t = {
  id : string;
  client_id : string;
  client_secret : Camavel_http.Secret.t;
  redirect_uri : Uri.t;
  scopes : string list;
  scope_separator : string;
  authorization_endpoint : Uri.t;
  token_endpoint : Uri.t;
  userinfo_endpoint : Uri.t;
  extra_auth_params : (string * string) list;
  pkce : bool;
  send_nonce : bool;
  token_auth_method : token_auth_method;
  userinfo_mode : userinfo_mode;
}

let default_google_authorization_endpoint =
  Uri.of_string "https://accounts.google.com/o/oauth2/v2/auth"

let default_google_token_endpoint =
  Uri.of_string "https://oauth2.googleapis.com/token"

let default_google_userinfo_endpoint =
  Uri.of_string "https://openidconnect.googleapis.com/v1/userinfo"

let default_github_authorization_endpoint =
  Uri.of_string "https://github.com/login/oauth/authorize"

let default_github_token_endpoint =
  Uri.of_string "https://github.com/login/oauth/access_token"

let default_github_userinfo_endpoint =
  Uri.of_string "https://api.github.com/user"

let default_github_emails_endpoint =
  Uri.of_string "https://api.github.com/user/emails"

let has_control_chars s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c < 0x20 || c = 0x7f then true else loop (i + 1)
  in
  loop 0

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
  if Option.is_some (Uri.fragment uri) then
    Error (Printf.sprintf "%s must not contain a URI fragment" label)
  else
    match (Uri.scheme uri, Uri.host uri) with
    | Some "https", Some h when String.length (String.trim h) > 0 -> Ok ()
    | Some "http", Some h when allow_http && String.length (String.trim h) > 0
      ->
        Ok ()
    | Some scheme, _ ->
        Error
          (Printf.sprintf "%s must use https:// scheme (got %S)" label scheme)
    | None, _ ->
        Error (Printf.sprintf "%s must specify a valid scheme and host" label)

let validate_extra_params params =
  let rec loop = function
    | [] -> Ok ()
    | (k, v) :: rest ->
        if String.length (String.trim k) = 0 then
          Error "extra_auth_params keys must not be empty"
        else if has_control_chars k || has_control_chars v then
          Error
            (Printf.sprintf
               "extra_auth_params entry %S contains control characters" k)
        else loop rest
  in
  loop params

let make ~id ~client_id ~client_secret ~redirect_uri ~authorization_endpoint
    ~token_endpoint ~userinfo_endpoint
    ?(scopes = [ "openid"; "email"; "profile" ]) ?(scope_separator = " ")
    ?(extra_auth_params = []) ?(pkce = true) ?(send_nonce = false)
    ?(token_auth_method = Form_body) ?(userinfo_mode = Standard_oidc)
    ?(allow_insecure_http_for_tests = false) () =
  let clean_id = String.trim id in
  let clean_client_id = String.trim client_id in
  let check_emails_uri =
    match userinfo_mode with
    | Github { emails_endpoint = Some u } ->
        validate_uri ~allow_http:allow_insecure_http_for_tests
          ~label:"emails_endpoint" u
    | _ -> Ok ()
  in
  if not (is_valid_slug clean_id) then
    Error (Printf.sprintf "Invalid OAuth provider id slug %S" id)
  else if String.length clean_client_id = 0 then
    Error "OAuth client_id must not be empty"
  else if has_control_chars clean_client_id then
    Error "OAuth client_id must not contain control characters"
  else if String.length scope_separator = 0 || has_control_chars scope_separator
  then
    Error "OAuth scope_separator must be non-empty without control characters"
  else
    match
      ( validate_uri ~allow_http:allow_insecure_http_for_tests
          ~label:"redirect_uri" redirect_uri,
        validate_uri ~allow_http:allow_insecure_http_for_tests
          ~label:"authorization_endpoint" authorization_endpoint,
        validate_uri ~allow_http:allow_insecure_http_for_tests
          ~label:"token_endpoint" token_endpoint,
        validate_uri ~allow_http:allow_insecure_http_for_tests
          ~label:"userinfo_endpoint" userinfo_endpoint,
        check_emails_uri,
        validate_extra_params extra_auth_params )
    with
    | Ok (), Ok (), Ok (), Ok (), Ok (), Ok () ->
        Ok
          {
            id = clean_id;
            client_id = clean_client_id;
            client_secret;
            redirect_uri;
            scopes;
            scope_separator;
            authorization_endpoint;
            token_endpoint;
            userinfo_endpoint;
            extra_auth_params;
            pkce;
            send_nonce;
            token_auth_method;
            userinfo_mode;
          }
    | Error e, _, _, _, _, _
    | _, Error e, _, _, _, _
    | _, _, Error e, _, _, _
    | _, _, _, Error e, _, _
    | _, _, _, _, Error e, _
    | _, _, _, _, _, Error e ->
        Error e

let custom ~id ~client_id ~client_secret ~redirect_uri ~authorization_endpoint
    ~token_endpoint ~userinfo_endpoint ?scopes ?scope_separator
    ?extra_auth_params ?pkce ?send_nonce ?token_auth_method ?userinfo_mode
    ?allow_insecure_http_for_tests () =
  match String.trim id with
  | ("google" | "github") as name ->
      Error
        (Printf.sprintf
           "OAuth provider id %S belongs to a built-in provider. Use another \
            id, or Provider.%s"
           name name)
  | _ ->
      make ~id ~client_id ~client_secret ~redirect_uri ~authorization_endpoint
        ~token_endpoint ~userinfo_endpoint ?scopes ?scope_separator
        ?extra_auth_params ?pkce ?send_nonce ?token_auth_method ?userinfo_mode
        ?allow_insecure_http_for_tests ()

let google ~client_id ~client_secret ~redirect_uri
    ?(scopes = [ "openid"; "email"; "profile" ]) ?(extra_auth_params = [])
    ?(authorization_endpoint = default_google_authorization_endpoint)
    ?(token_endpoint = default_google_token_endpoint)
    ?(userinfo_endpoint = default_google_userinfo_endpoint)
    ?(allow_insecure_http_for_tests = false) () =
  make ~id:"google" ~client_id ~client_secret ~redirect_uri
    ~authorization_endpoint ~token_endpoint ~userinfo_endpoint ~scopes
    ~extra_auth_params ~pkce:true ~send_nonce:true ~token_auth_method:Form_body
    ~userinfo_mode:Standard_oidc ~allow_insecure_http_for_tests ()

let github ~client_id ~client_secret ~redirect_uri
    ?(scopes = [ "read:user"; "user:email" ]) ?(extra_auth_params = [])
    ?(authorization_endpoint = default_github_authorization_endpoint)
    ?(token_endpoint = default_github_token_endpoint)
    ?(userinfo_endpoint = default_github_userinfo_endpoint)
    ?(emails_endpoint = default_github_emails_endpoint) ?(fetch_emails = true)
    ?(allow_insecure_http_for_tests = false) () =
  let emails_opt = if fetch_emails then Some emails_endpoint else None in
  make ~id:"github" ~client_id ~client_secret ~redirect_uri
    ~authorization_endpoint ~token_endpoint ~userinfo_endpoint ~scopes
    ~extra_auth_params ~pkce:true ~send_nonce:false ~token_auth_method:Form_body
    ~userinfo_mode:(Github { emails_endpoint = emails_opt })
    ~allow_insecure_http_for_tests ()

let id p = p.id
let client_id p = p.client_id
let client_secret p = p.client_secret
let redirect_uri p = p.redirect_uri
let scopes p = p.scopes
let scope_separator p = p.scope_separator
let authorization_endpoint p = p.authorization_endpoint
let token_endpoint p = p.token_endpoint
let userinfo_endpoint p = p.userinfo_endpoint
let extra_auth_params p = p.extra_auth_params
let pkce p = p.pkce
let send_nonce p = p.send_nonce
let token_auth_method p = p.token_auth_method
let userinfo_mode p = p.userinfo_mode

let assoc_nonempty_str fields key =
  match List.assoc_opt key fields with
  | Some (`String s) ->
      let trimmed = String.trim s in
      if String.length trimmed > 0 then Some trimmed else None
  | _ -> None

let assoc_id_str fields key =
  match List.assoc_opt key fields with
  | Some (`String s) ->
      let trimmed = String.trim s in
      if String.length trimmed > 0 then Some trimmed else None
  | Some (`Int n) -> Some (string_of_int n)
  | Some (`Intlit s) ->
      let trimmed = String.trim s in
      if String.length trimmed > 0 then Some trimmed else None
  | _ -> None

let parse_oidc_userinfo ~provider raw =
  match raw with
  | `Assoc fields -> (
      match assoc_id_str fields "sub" with
      | None ->
          Error
            (Printf.sprintf "%s userinfo response missing required 'sub' claim"
               provider)
      | Some provider_user_id ->
          let email = assoc_nonempty_str fields "email" in
          let email_verified =
            match (email, List.assoc_opt "email_verified" fields) with
            | Some _, Some (`Bool true) -> true
            | _ -> false
          in
          let name =
            match assoc_nonempty_str fields "name" with
            | Some _ as n -> n
            | None -> (
                match
                  ( assoc_nonempty_str fields "given_name",
                    assoc_nonempty_str fields "family_name" )
                with
                | Some g, Some f -> Some (g ^ " " ^ f)
                | Some g, None -> Some g
                | None, Some f -> Some f
                | None, None -> None)
          in
          let nickname =
            match assoc_nonempty_str fields "preferred_username" with
            | Some _ as n -> n
            | None -> (
                match assoc_nonempty_str fields "nickname" with
                | Some _ as n -> n
                | None -> assoc_nonempty_str fields "given_name")
          in
          let avatar_url =
            match assoc_nonempty_str fields "picture" with
            | Some _ as a -> a
            | None -> assoc_nonempty_str fields "avatar_url"
          in
          Ok
            {
              User.provider;
              provider_user_id;
              email;
              email_verified;
              name;
              nickname;
              avatar_url;
              raw;
            })
  | _ ->
      Error
        (Printf.sprintf "%s userinfo response must be a JSON object" provider)

let resolve_github_emails ~fallback_email = function
  | None -> Ok (fallback_email, false)
  | Some (`List entries) -> (
      let find_entry pred =
        List.find_map
          (function
            | `Assoc ef -> (
                match
                  ( assoc_nonempty_str ef "email",
                    List.assoc_opt "primary" ef,
                    List.assoc_opt "verified" ef )
                with
                | Some em, primary, verified when pred primary verified ->
                    Some em
                | _ -> None)
            | _ -> None)
          entries
      in
      let verified_primary =
        find_entry (fun p v -> p = Some (`Bool true) && v = Some (`Bool true))
      in
      match verified_primary with
      | Some em -> Ok (Some em, true)
      | None -> (
          let unverified_primary =
            find_entry (fun p _ -> p = Some (`Bool true))
          in
          match unverified_primary with
          | Some em -> Ok (Some em, false)
          | None -> (
              let any_verified =
                find_entry (fun _ v -> v = Some (`Bool true))
              in
              match any_verified with
              | Some em -> Ok (Some em, true)
              | None -> Ok (fallback_email, false))))
  | Some _ -> Error "GitHub /user/emails response must be a JSON array"

let parse_github_user ~provider ?emails_json raw =
  match raw with
  | `Assoc fields -> (
      match assoc_id_str fields "id" with
      | None -> Error "GitHub /user response missing required 'id' field"
      | Some provider_user_id ->
          let nickname = assoc_nonempty_str fields "login" in
          let name =
            match assoc_nonempty_str fields "name" with
            | Some _ as n -> n
            | None -> nickname
          in
          let avatar_url = assoc_nonempty_str fields "avatar_url" in
          let fallback_email = assoc_nonempty_str fields "email" in
          Result.map
            (fun (email, email_verified) ->
              {
                User.provider;
                provider_user_id;
                email;
                email_verified;
                name;
                nickname;
                avatar_url;
                raw;
              })
            (resolve_github_emails ~fallback_email emails_json))
  | _ -> Error "GitHub /user response must be a JSON object"

let token_auth_method_to_string = function
  | Form_body -> "form_body"
  | Basic_auth -> "basic_auth"

let pp fmt p =
  Format.fprintf fmt
    "{ id = %S; client_id = %S; client_secret = %a; redirect_uri = %S; scopes \
     = [%s]; authorization_endpoint = %S; token_endpoint = %S; \
     userinfo_endpoint = %S; pkce = %b; send_nonce = %b; token_auth_method = \
     %S }"
    p.id p.client_id Camavel_http.Secret.pp p.client_secret
    (Uri.to_string p.redirect_uri)
    (String.concat "; " (List.map (Printf.sprintf "%S") p.scopes))
    (Uri.to_string p.authorization_endpoint)
    (Uri.to_string p.token_endpoint)
    (Uri.to_string p.userinfo_endpoint)
    p.pkce p.send_nonce
    (token_auth_method_to_string p.token_auth_method)
