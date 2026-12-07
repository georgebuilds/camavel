(* MIT License. OAuth 2.0 token response parsing and redacted formatting. *)

type t = {
  access_token : Camavel_http.Secret.t;
  token_type : string;
  expires_in_s : int option;
  refresh_token : Camavel_http.Secret.t option;
  id_token : Camavel_http.Secret.t option;
  scope : string option;
}

let assoc_str fields key =
  match List.assoc_opt key fields with Some (`String s) -> Some s | _ -> None

let assoc_int fields key =
  match List.assoc_opt key fields with
  | Some (`Int n) -> Some n
  | Some (`Float f) when Float.is_finite f -> Some (int_of_float f)
  | Some (`String s) -> int_of_string_opt (String.trim s)
  | _ -> None

let of_yojson = function
  | `Assoc fields -> (
      match assoc_str fields "error" with
      | Some err when String.length (String.trim err) > 0 ->
          let desc = assoc_str fields "error_description" in
          Error
            (Printf.sprintf "Provider token error %s%s" (String.trim err)
               (match desc with
               | Some d when String.length (String.trim d) > 0 ->
                   ": " ^ String.trim d
               | _ -> ""))
      | _ -> (
          match assoc_str fields "access_token" with
          | None -> Error "Token response missing access_token"
          | Some raw_access -> (
              match Camavel_http.Secret.of_nonempty_token raw_access with
              | Error `Empty ->
                  Error "Token response contained empty access_token"
              | Ok access_token ->
                  let token_type =
                    match assoc_str fields "token_type" with
                    | Some s when String.length (String.trim s) > 0 ->
                        String.trim s
                    | _ -> "Bearer"
                  in
                  let expires_in_s = assoc_int fields "expires_in" in
                  let refresh_token =
                    Option.bind (assoc_str fields "refresh_token") (fun s ->
                        Result.to_option
                          (Camavel_http.Secret.of_nonempty_token s))
                  in
                  let id_token =
                    Option.bind (assoc_str fields "id_token") (fun s ->
                        Result.to_option
                          (Camavel_http.Secret.of_nonempty_token s))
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

let pp_secret_opt fmt = function
  | None -> Format.pp_print_string fmt "None"
  | Some s -> Format.fprintf fmt "Some(%a)" Camavel_http.Secret.pp s

let pp_opt_str fmt = function
  | None -> Format.pp_print_string fmt "None"
  | Some s -> Format.fprintf fmt "Some(%S)" s

let pp fmt tok =
  Format.fprintf fmt
    "{ access_token = %a; token_type = %S; expires_in_s = %s; refresh_token = \
     %a; id_token = %a; scope = %a }"
    Camavel_http.Secret.pp tok.access_token tok.token_type
    (match tok.expires_in_s with Some n -> string_of_int n | None -> "None")
    pp_secret_opt tok.refresh_token pp_secret_opt tok.id_token pp_opt_str
    tok.scope
