(* MIT License. The exact user ID of a provider. *)

let not_blank s = if String.trim s = "" then None else Some s

(* User IDs are compared exactly, so this does not remove any spaces. *)
let of_json = function
  | `String s | `Intlit s -> not_blank s
  | `Int n -> Some (string_of_int n)
  | _ -> None

let of_github fields = Option.bind (List.assoc_opt "id" fields) of_json
let members name fields = List.filter (fun (key, _) -> key = name) fields

(* Readers disagree about which of two equal names counts. *)
let of_oidc fields =
  match members "sub" fields with
  | [ (_, value) ] -> Option.to_result ~none:`Missing (of_json value)
  | [] -> Error `Missing
  | _ :: _ :: _ -> Error `Repeated

let check_token_response = function
  | `Assoc fields -> (
      match members "id_token" fields with
      | [] -> Ok ()
      | [ (_, `String token) ] when String.trim token <> "" -> Ok ()
      | _ ->
          Error
            "The token response has an 'id_token' that is not a single, \
             non-empty string")
  | _ -> Ok ()

let decode segment =
  Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet segment

(* OpenID Connect Core sections 2 and 5.3.2: [sub] is a string. *)
let string_subject = function
  | `Assoc claims -> (
      match members "sub" claims with
      | [ (_, `String subject) ] -> not_blank subject
      | _ -> None)
  | _ -> None

let of_id_token token =
  match String.split_on_char '.' token with
  | [ _; payload; _ ] -> (
      match Result.map Yojson.Safe.from_string (decode payload) with
      | Ok claims -> string_subject claims
      | Error (`Msg _) | (exception Yojson.Json_error _) -> None)
  | _ -> None

let check_id_token tokens ~userinfo =
  match tokens.Token.id_token with
  | None -> Ok ()
  | Some token -> (
      match
        ( of_id_token (Camavel_http.Secret.expose_for_crypto token),
          string_subject userinfo )
      with
      | None, _ ->
          Error
            "The provider sent an ID token without a readable 'sub' claim, so \
             the userinfo response cannot be compared with it"
      | Some _, None ->
          Error
            "The provider sent an ID token, so the 'sub' claim of the userinfo \
             response must be a string"
      | Some expected, Some actual when String.equal expected actual -> Ok ()
      | Some _, Some _ ->
          Error
            "The userinfo response is for another user than the ID token: the \
             'sub' claims are different")
