(* MIT License. Sanctum-style token generation, parsing, checksums, and hashing. *)

let default_prefix = "cmv_pat_"
let max_token_bytes = 256
let lookup_id_length = 12
let secret_length = 43
let checksum_length = 6
let max_prefix_length = 32

let base62_alphabet =
  "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"

let base62_index c =
  match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'A' .. 'Z' -> 10 + (Char.code c - Char.code 'A')
  | 'a' .. 'z' -> 36 + (Char.code c - Char.code 'a')
  | _ -> -1

let is_base62 c = base62_index c >= 0

let all_base62 s =
  let rec loop i = i >= String.length s || (is_base62 s.[i] && loop (i + 1)) in
  loop 0

let validate_prefix prefix =
  let len = String.length prefix in
  if len = 0 || len > max_prefix_length then Error `Invalid_prefix
  else
    let rec loop i =
      if i >= len then Ok prefix
      else
        match prefix.[i] with
        | 'a' .. 'z' | '_' -> loop (i + 1)
        | _ -> Error `Invalid_prefix
    in
    loop 0

type error =
  [ `Invalid_prefix
  | `Token_too_long
  | `Invalid_length
  | `Invalid_characters
  | `Bad_checksum ]

let pp_error fmt = function
  | `Invalid_prefix -> Format.pp_print_string fmt "Invalid token prefix"
  | `Token_too_long -> Format.pp_print_string fmt "Token is too long"
  | `Invalid_length -> Format.pp_print_string fmt "Token has an invalid length"
  | `Invalid_characters ->
      Format.pp_print_string fmt "Token contains invalid characters"
  | `Bad_checksum -> Format.pp_print_string fmt "Token checksum does not match"

let error_to_string err = Format.asprintf "%a" pp_error err

let random_base62 n =
  let out = Bytes.create n in
  let last_usable = 62 * 4 in
  let rec fill pos =
    if pos >= n then ()
    else
      let block = Mirage_crypto_rng.generate (max 16 (n - pos)) in
      let rec consume i pos =
        if pos >= n || i >= String.length block then pos
        else
          let byte = Char.code block.[i] in
          if byte >= last_usable then consume (i + 1) pos
          else (
            Bytes.set out pos base62_alphabet.[byte mod 62];
            consume (i + 1) (pos + 1))
      in
      fill (consume 0 pos)
  in
  fill 0;
  Bytes.to_string out

let crc32 raw =
  let crc = ref Int32.minus_one in
  String.iter
    (fun ch ->
      crc := Int32.logxor !crc (Int32.of_int (Char.code ch));
      for _ = 1 to 8 do
        if Int32.logand !crc 1l <> 0l then
          crc := Int32.logxor (Int32.shift_right_logical !crc 1) 0xEDB88320l
        else crc := Int32.shift_right_logical !crc 1
      done)
    raw;
  Int32.logxor !crc Int32.minus_one

let checksum_of ~lookup_id ~secret =
  let crc = crc32 (lookup_id ^ secret) in
  let value = ref (Int64.logand (Int64.of_int32 crc) 0xFFFFFFFFL) in
  let out = Bytes.make checksum_length '0' in
  for i = checksum_length - 1 downto 0 do
    let digit = Int64.to_int (Int64.rem !value 62L) in
    Bytes.set out i base62_alphabet.[digit];
    value := Int64.div !value 62L
  done;
  Bytes.to_string out

let sha256_hex raw = Digestif.SHA256.(digest_string raw |> to_hex)

module Plain = struct
  type t = { raw : string }

  let internal raw = { raw }
  let reveal t = t.raw

  let equal a b =
    if String.length a.raw <> String.length b.raw then false
    else Eqaf.equal a.raw b.raw

  let pp fmt _ = Format.pp_print_string fmt "<REDACTED>"
  let show _ = "<REDACTED>"
end

type t = {
  prefix : string;
  lookup_id : string;
  secret_hash : string;
  checksum : string;
  plain : Plain.t;
}

let prefix t = t.prefix
let lookup_id t = t.lookup_id
let hash t = t.secret_hash
let checksum t = t.checksum
let plain t = t.plain

let equal a b =
  String.equal a.lookup_id b.lookup_id
  && String.equal a.secret_hash b.secret_hash
  && String.equal a.checksum b.checksum

let pp fmt _ = Format.pp_print_string fmt "<REDACTED>"
let show _ = "<REDACTED>"

let build ~prefix ~lookup_id ~secret ~checksum ~raw =
  {
    prefix;
    lookup_id;
    secret_hash = sha256_hex secret;
    checksum;
    plain = Plain.internal raw;
  }

let generate ?(prefix = default_prefix) () =
  let prefix =
    match validate_prefix prefix with
    | Ok prefix -> prefix
    | Error `Invalid_prefix ->
        invalid_arg "Camavel_sanctum.Token.generate: invalid prefix"
  in
  let lookup_id = random_base62 lookup_id_length in
  let secret = random_base62 secret_length in
  let checksum = checksum_of ~lookup_id ~secret in
  let raw = prefix ^ lookup_id ^ secret ^ checksum in
  build ~prefix ~lookup_id ~secret ~checksum ~raw

let parse ?(prefix = default_prefix) raw =
  match validate_prefix prefix with
  | Error `Invalid_prefix -> Error `Invalid_prefix
  | Ok prefix ->
      if String.length raw > max_token_bytes then Error `Token_too_long
      else if not (String.starts_with ~prefix raw) then Error `Invalid_prefix
      else
        let expected_length =
          String.length prefix + lookup_id_length + secret_length
          + checksum_length
        in
        if String.length raw <> expected_length then Error `Invalid_length
        else
          let lookup_id =
            String.sub raw (String.length prefix) lookup_id_length
          in
          let secret =
            String.sub raw
              (String.length prefix + lookup_id_length)
              secret_length
          in
          let checksum =
            String.sub raw
              (String.length prefix + lookup_id_length + secret_length)
              checksum_length
          in
          if
            not
              (all_base62 lookup_id && all_base62 secret && all_base62 checksum)
          then Error `Invalid_characters
          else
            let expected = checksum_of ~lookup_id ~secret in
            if not (Eqaf.equal expected checksum) then Error `Bad_checksum
            else Ok (build ~prefix ~lookup_id ~secret ~checksum ~raw)
