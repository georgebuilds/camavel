(* MIT License. The exact user ID of a provider. *)

(* User IDs are compared exactly, so this does not remove any spaces. *)
let of_claim claims name =
  match List.assoc_opt name claims with
  | Some (`String s | `Intlit s) when String.trim s <> "" -> Some s
  | Some (`Int n) -> Some (string_of_int n)
  | _ -> None

let decode segment =
  Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet segment

let of_id_token token =
  match String.split_on_char '.' token with
  | [ _; payload; _ ] -> (
      match Result.map Yojson.Safe.from_string (decode payload) with
      | Ok (`Assoc claims) -> of_claim claims "sub"
      | Ok _ | Error (`Msg _) | (exception Yojson.Json_error _) -> None)
  | _ -> None

let check_id_token tokens ~user_id =
  match tokens.Token.id_token with
  | None -> Ok ()
  | Some token -> (
      match of_id_token (Camavel_http.Secret.expose_for_crypto token) with
      | None ->
          Error
            "The provider sent an ID token without a readable 'sub' claim, so \
             the userinfo response cannot be compared with it"
      | Some subject when String.equal subject user_id -> Ok ()
      | Some _ ->
          Error
            "The userinfo response is for another user than the ID token: the \
             'sub' claims are different")
