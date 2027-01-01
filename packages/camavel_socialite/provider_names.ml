(* MIT License. Each provider ID belongs to one identity source. *)

(* Applications store accounts by provider ID and user ID. A user ID is unique
   only at its provider, so an ID for two providers would mix their users. *)

let claimed : (string, string) Hashtbl.t = Hashtbl.create 8
let mu = Stdlib.Mutex.create ()

let claim provider =
  let id = Provider.id provider in
  let endpoint = Provider.userinfo_endpoint provider in
  (* Only [allow_insecure_http_for_tests] permits such an endpoint. Test suites
     start a local provider with the same ID many times. *)
  if Uri.scheme endpoint = Some "http" then Ok ()
  else
    let source = Uri.to_string endpoint in
    Stdlib.Mutex.protect mu @@ fun () ->
    match Hashtbl.find_opt claimed id with
    | None -> Ok (Hashtbl.replace claimed id source)
    | Some owner when String.equal owner source -> Ok ()
    | Some owner ->
        Error
          (Printf.sprintf
             "provider id %S is already used for %s. Give %s another id, \
              because accounts are found by this id"
             id owner source)
