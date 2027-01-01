(* MIT License. Each provider ID belongs to one identity source. *)

(* Applications store accounts by provider ID and user ID. A user ID is unique
   only at its provider, so an ID for two providers would mix their users.

   The token endpoint is part of the source, because it decides whose access
   token this is, and several authorities can share one UserInfo endpoint. *)
type source = { userinfo_endpoint : Uri.t; token_endpoint : Uri.t }

let claimed : (string, source) Hashtbl.t = Hashtbl.create 8
let mu = Stdlib.Mutex.create ()

let same a b =
  Uri.equal a.userinfo_endpoint b.userinfo_endpoint
  && Uri.equal a.token_endpoint b.token_endpoint

let describe { userinfo_endpoint; token_endpoint } =
  Printf.sprintf "the userinfo endpoint %s with the token endpoint %s"
    (Uri.to_string userinfo_endpoint)
    (Uri.to_string token_endpoint)

(* [Provider.t] has an http endpoint only with [allow_insecure_http_for_tests].
   Test suites start a local provider with the same ID many times.

   [Uri] reads "http://127.0.0.1.example.com" as the host 127.0.0.1 with the path
   ".example.com", so the path is checked too. *)
let is_loopback_http uri =
  let path = Uri.path uri in
  Uri.scheme uri = Some "http"
  && (path = "" || String.starts_with ~prefix:"/" path)
  &&
  match Option.map String.lowercase_ascii (Uri.host uri) with
  | Some ("localhost" | "127.0.0.1" | "::1" | "[::1]") -> true
  | Some _ | None -> false

let claim provider =
  let id = Provider.id provider in
  let source =
    {
      userinfo_endpoint = Provider.userinfo_endpoint provider;
      token_endpoint = Provider.token_endpoint provider;
    }
  in
  if
    is_loopback_http source.userinfo_endpoint
    && is_loopback_http source.token_endpoint
  then Ok ()
  else
    Stdlib.Mutex.protect mu @@ fun () ->
    match Hashtbl.find_opt claimed id with
    | None -> Ok (Hashtbl.replace claimed id source)
    | Some owner when same owner source -> Ok ()
    | Some owner ->
        Error
          (Printf.sprintf
             "provider id %S is already used for %s. Give %s another id, \
              because accounts are found by this id"
             id (describe owner) (describe source))
