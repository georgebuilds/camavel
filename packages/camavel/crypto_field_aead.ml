type t = {
  purpose : string;
  primary_key : Mirage_crypto.Chacha20.key;
  previous_keys : Mirage_crypto.Chacha20.key list;
}

type error = [ `Malformed | `Decryption_failed ]
type decrypt_result = { plaintext : string; decrypted_with_previous_key : bool }

let wire_prefix = "v1."
let nonce_len = 12
let tag_len = Mirage_crypto.Chacha20.tag_size
let hkdf_context_prefix = "camavel.crypto.field_aead.v1:"

let validate_purpose purpose =
  if String.trim purpose = "" then
    invalid_arg "Camavel.Crypto.Field_aead.create: purpose cannot be empty";
  if String.contains purpose '\x00' then
    invalid_arg
      "Camavel.Crypto.Field_aead.create: purpose cannot contain NUL bytes"

let derive_key ~purpose (secret : Secret.t) =
  let raw =
    Secret.derive_subkey secret
      ~context:(hkdf_context_prefix ^ purpose)
      ~bytes_len:32
  in
  Mirage_crypto.Chacha20.of_secret raw

let create ~app_key ?(previous_keys = []) ~purpose () =
  validate_purpose purpose;
  let primary_key = derive_key ~purpose app_key in
  let previous_keys = List.map (derive_key ~purpose) previous_keys in
  { purpose; primary_key; previous_keys }

let purpose t = t.purpose

let build_adata ~purpose ~aad =
  Printf.sprintf "camavel.field_aead.v1:%d:%s:%s" (String.length purpose)
    purpose aad

let is_valid_base64url_unpadded s =
  let len = String.length s in
  if len = 0 || len mod 4 = 1 then false
  else
    let rec loop i =
      if i >= len then true
      else
        match s.[i] with
        | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' -> loop (i + 1)
        | _ -> false
    in
    loop 0

let encrypt t ?(aad = "") plaintext =
  Rng_init.ensure ();
  let nonce = Mirage_crypto_rng.generate nonce_len in
  let adata = build_adata ~purpose:t.purpose ~aad in
  let ciphertext =
    Mirage_crypto.Chacha20.authenticate_encrypt ~key:t.primary_key ~nonce ~adata
      plaintext
  in
  let b64 =
    Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet
      (nonce ^ ciphertext)
  in
  wire_prefix ^ b64

let decrypt_with_info t ?(aad = "") token =
  if not (String.starts_with ~prefix:wire_prefix token) then Error `Malformed
  else
    let prefix_len = String.length wire_prefix in
    let b64 = String.sub token prefix_len (String.length token - prefix_len) in
    if not (is_valid_base64url_unpadded b64) then Error `Malformed
    else
      match Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet b64 with
      | Error _ -> Error `Malformed
      | Ok decoded -> (
          let canonical =
            Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet
              decoded
          in
          if not (String.equal canonical b64) then Error `Malformed
          else
            let total_len = String.length decoded in
            if total_len < nonce_len + tag_len then Error `Malformed
            else
              let nonce = String.sub decoded 0 nonce_len in
              let ct = String.sub decoded nonce_len (total_len - nonce_len) in
              let adata = build_adata ~purpose:t.purpose ~aad in
              match
                Mirage_crypto.Chacha20.authenticate_decrypt ~key:t.primary_key
                  ~nonce ~adata ct
              with
              | Some plaintext ->
                  Ok { plaintext; decrypted_with_previous_key = false }
              | None ->
                  let rec try_previous = function
                    | [] -> Error `Decryption_failed
                    | key :: rest -> (
                        match
                          Mirage_crypto.Chacha20.authenticate_decrypt ~key
                            ~nonce ~adata ct
                        with
                        | Some plaintext ->
                            Ok { plaintext; decrypted_with_previous_key = true }
                        | None -> try_previous rest)
                  in
                  try_previous t.previous_keys)

let decrypt t ?aad token =
  match decrypt_with_info t ?aad token with
  | Ok res -> Ok res.plaintext
  | Error _ as err -> err

let pp fmt _ = Format.pp_print_string fmt "<REDACTED>"

let error_to_string = function
  | `Malformed -> "Malformed field AEAD ciphertext."
  | `Decryption_failed -> "Failed to authenticate and decrypt field ciphertext."

let pp_error fmt err = Format.pp_print_string fmt (error_to_string err)
