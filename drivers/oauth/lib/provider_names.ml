(* MIT License. Each provider name belongs to one identity source. *)

(* Accounts are stored by provider name and subject. A subject is unique only
   within its issuer, so a name for two issuers would mix their users. *)

let claimed : (string, string) Hashtbl.t = Hashtbl.create 8
let mu = Stdlib.Mutex.create ()

let source (config : Provider.config) =
  if config.require_oidc_id_token then config.endpoints.issuer
  else Option.map Uri.to_string config.endpoints.userinfo_endpoint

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
    (* Test suites start a local provider with the same name many times. *)
    | Some _ when config.allow_insecure_http_for_tests -> Ok ()
    | Some source -> (
        Stdlib.Mutex.protect mu @@ fun () ->
        match Hashtbl.find_opt claimed name with
        | None -> Ok (Hashtbl.replace claimed name source)
        | Some owner when String.equal owner source -> Ok ()
        | Some owner ->
            Error
              (Printf.sprintf
                 "provider_id %S is already used for %s. Give %s another name, \
                  because accounts are found by this name"
                 name owner source))
