(* MIT License. Redacted cryptographic secret wrapper with HKDF-SHA256 subkeys. *)

module Hkdf_sha256 = Hkdf.Make (Digestif.SHA256)

type t = string
type too_short_detail = { decoded_bytes : int; min_bytes : int }

type decode_error =
  [ `Empty | `Invalid_base64 | `Invalid_hex | `Too_short of too_short_detail ]

let min_app_key_bytes = 32
let redacted = "<REDACTED>"
let hkdf_salt = "camavel.hkdf.v1"

let decode_hex_payload payload =
  let len = String.length payload in
  if len = 0 then Error `Empty
  else if len mod 2 <> 0 then Error `Invalid_hex
  else
    let nibble = function
      | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
      | 'a' .. 'f' as c -> Some (10 + Char.code c - Char.code 'a')
      | 'A' .. 'F' as c -> Some (10 + Char.code c - Char.code 'A')
      | _ -> None
    in
    let out = Bytes.create (len / 2) in
    let rec loop i =
      if i >= len then Ok (Bytes.unsafe_to_string out)
      else
        match (nibble payload.[i], nibble payload.[i + 1]) with
        | Some hi, Some lo ->
            Bytes.set out (i / 2) (Char.chr ((hi lsl 4) lor lo));
            loop (i + 2)
        | _ -> Error `Invalid_hex
    in
    loop 0

let decode_base64_payload payload =
  if payload = "" then Error `Empty
  else
    let has_url_chars =
      String.contains payload '-' || String.contains payload '_'
    in
    let has_std_chars =
      String.contains payload '+' || String.contains payload '/'
    in
    if has_url_chars && has_std_chars then Error `Invalid_base64
    else
      let alphabet =
        if has_url_chars then Base64.uri_safe_alphabet
        else Base64.default_alphabet
      in
      let len = String.length payload in
      let pad_count =
        if len >= 2 && payload.[len - 1] = '=' && payload.[len - 2] = '=' then 2
        else if len >= 1 && payload.[len - 1] = '=' then 1
        else 0
      in
      let body_len = len - pad_count in
      let body = String.sub payload 0 body_len in
      let valid_body_char c =
        match c with
        | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' -> true
        | ('+' | '/') when not has_url_chars -> true
        | ('-' | '_') when has_url_chars -> true
        | _ -> false
      in
      let all_valid =
        let ok = ref true in
        String.iter (fun c -> if not (valid_body_char c) then ok := false) body;
        !ok
      in
      if
        (not all_valid) || body_len = 0
        || body_len mod 4 = 1
        || (pad_count > 0 && len mod 4 <> 0)
      then Error `Invalid_base64
      else
        match Base64.decode ~pad:false ~alphabet body with
        | Ok decoded -> Ok decoded
        | Error _ -> Error `Invalid_base64

let check_min_len ~min_bytes decoded =
  let decoded_bytes = String.length decoded in
  if decoded_bytes = 0 then Error `Empty
  else if decoded_bytes < min_bytes then
    Error (`Too_short { decoded_bytes; min_bytes })
  else Ok decoded

let decode_app_key raw =
  let trimmed = String.trim raw in
  if trimmed = "" then Error `Empty
  else if String.starts_with ~prefix:"base64:" trimmed then
    let payload = String.sub trimmed 7 (String.length trimmed - 7) in
    match decode_base64_payload payload with
    | Error _ as e -> e
    | Ok decoded -> check_min_len ~min_bytes:min_app_key_bytes decoded
  else if String.starts_with ~prefix:"hex:" trimmed then
    let payload = String.sub trimmed 4 (String.length trimmed - 4) in
    match decode_hex_payload payload with
    | Error _ as e -> e
    | Ok decoded -> check_min_len ~min_bytes:min_app_key_bytes decoded
  else check_min_len ~min_bytes:min_app_key_bytes trimmed

let of_raw_bytes ?(min_bytes = min_app_key_bytes) raw =
  check_min_len ~min_bytes raw

let of_nonempty_token raw = if raw = "" then Error `Empty else Ok raw

let derive_subkey secret ~context ~bytes_len =
  if bytes_len <= 0 || bytes_len > 8160 then
    invalid_arg
      "Camavel.Secret.derive_subkey: bytes_len must be between 1 and 8160";
  let prk = Hkdf_sha256.extract ~salt:hkdf_salt secret in
  Hkdf_sha256.expand ~prk ~info:context bytes_len

let expose_for_crypto t = t
let byte_length t = String.length t

let equal a b =
  let ha = Digestif.SHA256.(digest_string a |> to_raw_string) in
  let hb = Digestif.SHA256.(digest_string b |> to_raw_string) in
  let eq_digest = Eqaf.equal ha hb in
  let eq_len = Int.equal (String.length a) (String.length b) in
  eq_digest && eq_len

let pp fmt _ = Format.pp_print_string fmt redacted

let decode_error_to_string = function
  | `Empty -> "secret value cannot be empty"
  | `Invalid_base64 -> "secret value is not valid Base64"
  | `Invalid_hex -> "secret value is not valid hexadecimal"
  | `Too_short { decoded_bytes; min_bytes } ->
      Printf.sprintf
        "secret decoded to %d bytes; at least %d bytes are required"
        decoded_bytes min_bytes

let pp_decode_error fmt err =
  Format.pp_print_string fmt (decode_error_to_string err)
