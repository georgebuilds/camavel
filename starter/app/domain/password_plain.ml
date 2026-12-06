(* MIT License. Abstract plaintext password domain type with redacted formatting. *)

module V = Camavel.Validation

type t = string

let min_chars = 8
let max_chars = 128
let max_bytes = 1024

let parse raw =
  if String.contains raw '\x00' then
    Error "Password must not contain null bytes."
  else if String.length raw > max_bytes then
    Error (Printf.sprintf "Password must be at most %d bytes." max_bytes)
  else
    match V.utf8_char_count raw with
    | Error `Invalid_utf8 -> Error "Password must be valid UTF-8."
    | Ok n when n < min_chars ->
        Error
          (Printf.sprintf "Password must be at least %d characters." min_chars)
    | Ok n when n > max_chars ->
        Error
          (Printf.sprintf "Password must be at most %d characters." max_chars)
    | Ok _ -> Ok raw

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
