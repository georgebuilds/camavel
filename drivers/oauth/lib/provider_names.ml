(* MIT License. Each provider name belongs to one identity source. *)

(* Accounts are stored by provider name and subject. A subject is unique only
   within its issuer, so a name for two issuers would mix their users. *)

(* Without ID tokens, the token endpoint decides whose access token this is, and
   several authorities can share one UserInfo endpoint. *)
type source =
  | Issuer of string
  | Userinfo of { userinfo_endpoint : string; token_endpoint : string }

let claimed : (string, source) Hashtbl.t = Hashtbl.create 8
let mu = Stdlib.Mutex.create ()

let source (config : Provider.config) =
  let { Provider.issuer; userinfo_endpoint; token_endpoint; _ } =
    config.endpoints
  in
  if config.require_oidc_id_token then
    Option.map (fun issuer -> Issuer issuer) issuer
  else
    Option.map
      (fun userinfo_endpoint ->
        Userinfo
          {
            userinfo_endpoint = Uri.to_string userinfo_endpoint;
            token_endpoint = Uri.to_string token_endpoint;
          })
      userinfo_endpoint

let describe = function
  | Issuer issuer -> "the issuer " ^ issuer
  | Userinfo { userinfo_endpoint; token_endpoint } ->
      Printf.sprintf "the UserInfo endpoint %s with the token endpoint %s"
        userinfo_endpoint token_endpoint

(* [Uri] reads "http://127.0.0.1.example.com" as the host 127.0.0.1 with the path
   ".example.com". *)
let is_loopback_http url =
  let uri = Uri.of_string url in
  let path = Uri.path uri in
  Uri.scheme uri = Some "http"
  && (path = "" || String.starts_with ~prefix:"/" path)
  &&
  match Option.map String.lowercase_ascii (Uri.host uri) with
  | Some ("localhost" | "127.0.0.1" | "::1" | "[::1]") -> true
  | Some _ | None -> false

(* Test suites start a local provider with the same name many times. Only the
   source counts: a local callback does not make a real provider a test. *)
let is_test_source (config : Provider.config) source =
  config.allow_insecure_http_for_tests
  &&
  match source with
  | Issuer issuer -> is_loopback_http issuer
  | Userinfo { userinfo_endpoint; token_endpoint } ->
      is_loopback_http userinfo_endpoint && is_loopback_http token_endpoint

let takes_built_in_name (config : Provider.config) =
  match (config.kind, config.provider_id) with
  | (Oidc _ | Github), "google" | (Oidc _ | Google), "github" -> true
  | (Oidc _ | Github | Google), _ -> false

let claim (config : Provider.config) =
  let name = config.provider_id in
  if takes_built_in_name config then
    Error (Printf.sprintf "provider_id %S belongs to a built-in provider" name)
  else
    match source config with
    | None -> Ok ()
    | Some source when is_test_source config source -> Ok ()
    | Some source -> (
        Stdlib.Mutex.protect mu @@ fun () ->
        match Hashtbl.find_opt claimed name with
        | None -> Ok (Hashtbl.replace claimed name source)
        | Some owner when owner = source -> Ok ()
        | Some owner ->
            Error
              (Printf.sprintf
                 "provider_id %S is already used for %s. Give %s another name, \
                  because accounts are found by this name"
                 name (describe owner) (describe source)))
