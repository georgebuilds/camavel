(* MIT License. Abstract plaintext password domain type with redacted formatting. *)

module V = Camavel.Validation

type t = string

let min_bytes = Camavel.Auth.Password.min_password_bytes
let min_chars = min_bytes
let max_bytes = Camavel.Auth.Password.max_password_bytes
let max_chars = max_bytes

let parse raw =
  match V.utf8_char_count raw with
  | Error `Invalid_utf8 -> Error "Password must be valid UTF-8."
  | Ok _ -> (
      match Camavel.Auth.Password.validate_plain raw with
      | Ok valid -> Ok valid
      | Error `Contains_null_byte ->
          Error "Password must not contain null bytes."
      | Error (`Too_short { min_bytes; _ }) ->
          Error
            (Printf.sprintf "Password must be at least %d characters." min_bytes)
      | Error (`Too_long { max_bytes; _ }) ->
          Error (Printf.sprintf "Password must be at most %d bytes." max_bytes))

let validate ?(field = "password") raw_opt =
  match raw_opt with
  | None -> V.error field "Password is required."
  | Some "" -> V.error field "Password is required."
  | Some raw -> V.of_result ~field (parse raw)

let validate_confirmed ?(field = "password")
    ?(confirmation_field = "password_confirmation") ~password ~confirmation () =
  let open V.Syntax in
  let pw_v = validate ~field password in
  let conf_v =
    match (password, confirmation) with
    | Some raw, conf_opt when String.length raw > 0 ->
        V.confirmed ~field ~confirmation_field
          ~message:"Password confirmation does not match." raw conf_opt
    | _, None | _, Some "" ->
        V.error confirmation_field "Password confirmation is required."
    | _, Some _ ->
        V.error confirmation_field "Password confirmation does not match."
  in
  let+ pw = pw_v and+ _ = conf_v in
  pw

let expose_for_hashing t = t
let pp fmt _ = Format.pp_print_string fmt "<REDACTED>"
