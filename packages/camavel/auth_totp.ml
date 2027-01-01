type algorithm = Sha1 | Sha256 | Sha512

type config = {
  algorithm : algorithm;
  digits : int;
  period_s : int;
  window : int;
}

let default_config = { algorithm = Sha1; digits = 6; period_s = 30; window = 1 }

(* Stored secrets without a recorded configuration depend on these values, so
   they are written out here and do not follow any default. *)
let legacy_config = { algorithm = Sha1; digits = 6; period_s = 30; window = 1 }
let default_secret_bytes = 20
let default_recovery_code_count = 8

let algorithm_to_string = function
  | Sha1 -> "SHA1"
  | Sha256 -> "SHA256"
  | Sha512 -> "SHA512"

let validate_config cfg =
  if cfg.digits < 6 || cfg.digits > 8 then
    invalid_arg "Camavel.Auth.Totp: digits must be between 6 and 8";
  if cfg.period_s < 1 || cfg.period_s > 3600 then
    invalid_arg "Camavel.Auth.Totp: period_s must be between 1 and 3600";
  if cfg.window < 0 || cfg.window > 10 then
    invalid_arg "Camavel.Auth.Totp: window must be between 0 and 10"

(* RFC 4648 Base32 *)
let base32_alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZ234567"

let base32_encode raw =
  let len = String.length raw in
  if len = 0 then ""
  else
    let out_len = ((len * 8) + 4) / 5 in
    let buf = Buffer.create out_len in
    let acc = ref 0 in
    let bits = ref 0 in
    for i = 0 to len - 1 do
      acc := (!acc lsl 8) lor Char.code raw.[i];
      bits := !bits + 8;
      while !bits >= 5 do
        bits := !bits - 5;
        let idx = (!acc lsr !bits) land 0x1f in
        Buffer.add_char buf base32_alphabet.[idx]
      done
    done;
    if !bits > 0 then begin
      let idx = (!acc lsl (5 - !bits)) land 0x1f in
      Buffer.add_char buf base32_alphabet.[idx]
    end;
    Buffer.contents buf

let decode_base32_char = function
  | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
  | 'a' .. 'z' as c -> Char.code c - Char.code 'a'
  | '2' .. '7' as c -> Char.code c - Char.code '2' + 26
  | _ -> -1

let base32_decode s =
  let total_len = String.length s in
  if total_len = 0 then Ok ""
  else
    let rec count_trailing_pad i =
      if i > 0 && s.[i - 1] = '=' then count_trailing_pad (i - 1) else i
    in
    let data_len = count_trailing_pad total_len in
    let pad_len = total_len - data_len in
    let pad_valid =
      if pad_len = 0 then true
      else
        total_len mod 8 = 0
        && (pad_len = 1 || pad_len = 3 || pad_len = 4 || pad_len = 6)
    in
    let rem = data_len mod 8 in
    let len_valid = rem = 0 || rem = 2 || rem = 4 || rem = 5 || rem = 7 in
    if (not pad_valid) || not len_valid then Error `Invalid_base32
    else
      let buf = Buffer.create (data_len * 5 / 8) in
      let acc = ref 0 in
      let bits = ref 0 in
      let valid = ref true in
      let i = ref 0 in
      while !valid && !i < data_len do
        let v = decode_base32_char s.[!i] in
        if v < 0 then valid := false
        else begin
          acc := (!acc lsl 5) lor v;
          bits := !bits + 5;
          if !bits >= 8 then begin
            bits := !bits - 8;
            Buffer.add_char buf (Char.chr ((!acc lsr !bits) land 0xff))
          end;
          incr i
        end
      done;
      if not !valid then Error `Invalid_base32
      else if !bits > 0 && !acc land ((1 lsl !bits) - 1) <> 0 then
        Error `Invalid_base32
      else Ok (Buffer.contents buf)

(* TOTP shared secrets *)
type secret = string

let generate_secret ?(bytes_len = default_secret_bytes) () =
  if bytes_len < 16 || bytes_len > 64 then
    invalid_arg
      "Camavel.Auth.Totp.generate_secret: bytes_len must be between 16 and 64";
  Rng_init.ensure ();
  Mirage_crypto_rng.generate bytes_len

let secret_of_raw_bytes raw =
  if String.length raw = 0 then Error `Empty else Ok raw

let secret_to_raw_bytes s = s

let strip_spaces_and_hyphens s =
  let len = String.length s in
  let buf = Buffer.create len in
  for i = 0 to len - 1 do
    match s.[i] with
    | ' ' | '\t' | '\r' | '\n' | '-' -> ()
    | c -> Buffer.add_char buf c
  done;
  Buffer.contents buf

let secret_of_base32 encoded =
  let cleaned = strip_spaces_and_hyphens encoded in
  if String.length cleaned = 0 then Error `Empty
  else
    match base32_decode cleaned with
    | Error _ as err -> err
    | Ok raw -> if String.length raw = 0 then Error `Empty else Ok raw

let secret_to_base32 s = base32_encode s

let secret_equal a b =
  let da = Digestif.SHA256.(digest_string a |> to_raw_string) in
  let db = Digestif.SHA256.(digest_string b |> to_raw_string) in
  Int.equal (String.length a) (String.length b) && Eqaf.equal da db

let pp_secret fmt _ = Format.pp_print_string fmt "<REDACTED>"

(* RFC 6238 / RFC 4226 TOTP *)
let unix_s_of_ptime (t : Ptime.t) : int64 =
  let d, ps = Ptime.Span.to_d_ps (Ptime.to_span t) in
  let secs_in_day = Int64.div ps 1_000_000_000_000L in
  Int64.add (Int64.mul (Int64.of_int d) 86_400L) secs_in_day

let step_of_ptime ?(period_s = default_config.period_s) now =
  if period_s <= 0 then
    invalid_arg "Camavel.Auth.Totp.step_of_ptime: period_s must be positive";
  let unix_s = unix_s_of_ptime now in
  let p = Int64.of_int period_s in
  let q = Int64.div unix_s p in
  let r = Int64.rem unix_s p in
  if r < 0L then Int64.sub q 1L else q

let encode_be64 (step : int64) =
  let b = Bytes.create 8 in
  Bytes.set_int64_be b 0 step;
  Bytes.unsafe_to_string b

let hmac_raw ~algorithm ~key msg =
  match algorithm with
  | Sha1 -> Digestif.SHA1.(hmac_string ~key msg |> to_raw_string)
  | Sha256 -> Digestif.SHA256.(hmac_string ~key msg |> to_raw_string)
  | Sha512 -> Digestif.SHA512.(hmac_string ~key msg |> to_raw_string)

let modulo_of_digits = function
  | 6 -> 1_000_000l
  | 7 -> 10_000_000l
  | 8 -> 100_000_000l
  | _ -> invalid_arg "Camavel.Auth.Totp: digits must be between 6 and 8"

let generate_for_step_validated ~config ~secret ~step =
  let counter = encode_be64 step in
  let mac = hmac_raw ~algorithm:config.algorithm ~key:secret counter in
  let offset = Char.code mac.[String.length mac - 1] land 0x0f in
  let b0 = Int32.of_int (Char.code mac.[offset] land 0x7f) in
  let b1 = Int32.of_int (Char.code mac.[offset + 1] land 0xff) in
  let b2 = Int32.of_int (Char.code mac.[offset + 2] land 0xff) in
  let b3 = Int32.of_int (Char.code mac.[offset + 3] land 0xff) in
  let bin_code =
    Int32.(
      logor (shift_left b0 24)
        (logor (shift_left b1 16) (logor (shift_left b2 8) b3)))
  in
  let otp =
    Int32.to_int (Int32.rem bin_code (modulo_of_digits config.digits))
  in
  Printf.sprintf "%0*d" config.digits otp

let generate_for_step ?(config = default_config) ~secret ~step () =
  validate_config config;
  generate_for_step_validated ~config ~secret ~step

let generate ?(config = default_config) ~secret ~now () =
  validate_config config;
  let step = step_of_ptime ~period_s:config.period_s now in
  generate_for_step_validated ~config ~secret ~step

let is_all_ascii_digits s =
  let len = String.length s in
  let rec loop i =
    if i >= len then true
    else match s.[i] with '0' .. '9' -> loop (i + 1) | _ -> false
  in
  loop 0

let verify_at_step ?(config = default_config) ?last_used_step ~secret ~now code
    =
  validate_config config;
  let cleaned = strip_spaces_and_hyphens code in
  let input_valid =
    String.length cleaned = config.digits && is_all_ascii_digits cleaned
  in
  let candidate =
    if input_valid then cleaned else String.make config.digits '0'
  in
  let current_step = step_of_ptime ~period_s:config.period_s now in
  let matched = ref None in
  for offset = -config.window to config.window do
    let step = Int64.add current_step (Int64.of_int offset) in
    let expected = generate_for_step_validated ~config ~secret ~step in
    let eq = Eqaf.equal candidate expected in
    let fresh =
      match last_used_step with
      | None -> true
      | Some prev -> Int64.compare step prev > 0
    in
    (* Steps ascend, so this keeps the latest match. A code can be the same in
       two steps, and the earlier one would leave it valid in the later one. *)
    if input_valid && eq && fresh then matched := Some step
  done;
  !matched

let verify ?config ~secret ~now code =
  Option.is_some (verify_at_step ?config ~secret ~now code)

(* otpauth:// URI formatting *)
let has_control_char s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c < 0x20 || c = 0x7f then true else loop (i + 1)
  in
  loop 0

let pct_encode_rfc3986 s =
  let len = String.length s in
  let buf = Buffer.create (len * 2) in
  for i = 0 to len - 1 do
    let c = s.[i] in
    match c with
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' ->
        Buffer.add_char buf c
    | _ -> Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c))
  done;
  Buffer.contents buf

let otpauth_uri ?(config = default_config) ~issuer ~account ~secret () =
  validate_config config;
  if has_control_char issuer then
    invalid_arg
      "Camavel.Auth.Totp.otpauth_uri: issuer must not contain control \
       characters";
  if has_control_char account then
    invalid_arg
      "Camavel.Auth.Totp.otpauth_uri: account must not contain control \
       characters";
  let issuer = String.trim issuer in
  let account = String.trim account in
  if String.length issuer = 0 then
    invalid_arg "Camavel.Auth.Totp.otpauth_uri: issuer must be non-empty";
  if String.contains issuer ':' then
    invalid_arg "Camavel.Auth.Totp.otpauth_uri: issuer must not contain ':'";
  if String.length account = 0 then
    invalid_arg "Camavel.Auth.Totp.otpauth_uri: account must be non-empty";
  let enc_issuer = pct_encode_rfc3986 issuer in
  let enc_account = pct_encode_rfc3986 account in
  let b32_secret = secret_to_base32 secret in
  Printf.sprintf
    "otpauth://totp/%s:%s?secret=%s&issuer=%s&algorithm=%s&digits=%d&period=%d"
    enc_issuer enc_account b32_secret enc_issuer
    (algorithm_to_string config.algorithm)
    config.digits config.period_s

module Enrolment = struct
  type t = { secret : secret; config : config }

  type storage_error =
    [ `Malformed | `Unknown_version | `Unsupported_algorithm | `Out_of_range ]

  let create ?(algorithm = default_config.algorithm)
      ?(digits = default_config.digits) ?(period_s = default_config.period_s)
      secret =
    let config =
      { algorithm; digits; period_s; window = legacy_config.window }
    in
    validate_config config;
    { secret; config }

  let secret t = t.secret
  let algorithm t = t.config.algorithm
  let digits t = t.config.digits
  let period_s t = t.config.period_s

  let to_storage t =
    Printf.sprintf "v1:%s:%d:%d:%s"
      (algorithm_to_string t.config.algorithm)
      t.config.digits t.config.period_s
      (secret_to_base32 t.secret)

  let algorithm_of_string = function
    | "SHA1" -> Ok Sha1
    | "SHA256" -> Ok Sha256
    | "SHA512" -> Ok Sha512
    | _ -> Error `Unsupported_algorithm

  let int_field s = Option.to_result ~none:`Malformed (int_of_string_opt s)

  let secret_field s =
    Result.map_error (fun _ -> `Malformed) (secret_of_base32 s)

  let is_version s =
    String.length s > 1
    && s.[0] = 'v'
    && is_all_ascii_digits (String.sub s 1 (String.length s - 1))

  let of_storage stored =
    let ( let* ) = Result.bind in
    match String.split_on_char ':' stored with
    | [ bare ] ->
        let* secret = secret_field bare in
        Ok { secret; config = legacy_config }
    | [ "v1"; algorithm; digits; period_s; secret ] -> (
        let* algorithm = algorithm_of_string algorithm in
        let* digits = int_field digits in
        let* period_s = int_field period_s in
        let* secret = secret_field secret in
        match create ~algorithm ~digits ~period_s secret with
        | exception Invalid_argument _ -> Error `Out_of_range
        (* [int_of_string_opt] and [secret_of_base32] accept other spellings of
           the same value. Only the form that [to_storage] writes is valid. *)
        | t when String.equal (to_storage t) stored -> Ok t
        | _ -> Error `Malformed)
    | version :: _ when is_version version && version <> "v1" ->
        Error `Unknown_version
    | _ -> Error `Malformed

  let storage_error_to_string = function
    | `Malformed -> "The stored TOTP enrolment is malformed"
    | `Unknown_version ->
        "The stored TOTP enrolment has a version that this release does not \
         support"
    | `Unsupported_algorithm ->
        "The stored TOTP enrolment names an unsupported algorithm"
    | `Out_of_range ->
        "The stored TOTP enrolment has a digit count or period that is out of \
         range"

  let pp_storage_error fmt err =
    Format.pp_print_string fmt (storage_error_to_string err)

  let pp fmt t =
    Format.fprintf fmt "<TOTP enrolment %s, %d digits, %d s, secret REDACTED>"
      (algorithm_to_string t.config.algorithm)
      t.config.digits t.config.period_s

  let otpauth_uri ~issuer ~account t =
    otpauth_uri ~config:t.config ~issuer ~account ~secret:t.secret ()

  let verify_at_step ?(window = legacy_config.window) ?last_used_step ~now t
      code =
    verify_at_step ~config:{ t.config with window } ?last_used_step
      ~secret:t.secret ~now code

  let confirm ?window ~now t code =
    let attempt t =
      Option.map (fun step -> (t, step)) (verify_at_step ?window ~now t code)
    in
    match t.config.algorithm with
    | Sha1 -> attempt t
    | Sha256 | Sha512 -> (
        let sha1 = { t with config = { t.config with algorithm = Sha1 } } in
        match (attempt t, attempt sha1) with
        | (Some _ as confirmed), None | None, (Some _ as confirmed) -> confirmed
        (* A code that fits both algorithms does not show which one the
           authenticator uses. The next code does. *)
        | Some _, Some _ | None, None -> None)
end

(* SHA-256 hashed one-time recovery codes *)
type recovery_code = string
type recovery_code_hash = string

let recovery_alphabet = "23456789ABCDEFGHJKLMNPQRSTUVWXYZ"

let normalize_recovery_code s =
  String.uppercase_ascii (strip_spaces_and_hyphens s)

let hash_recovery_code code =
  let normalized = normalize_recovery_code code in
  Digestif.SHA256.(digest_string normalized |> to_hex)

let is_valid_sha256_hex s =
  if String.length s <> 64 then false
  else
    let rec loop i =
      if i >= 64 then true
      else
        match s.[i] with '0' .. '9' | 'a' .. 'f' -> loop (i + 1) | _ -> false
    in
    loop 0

let recovery_code_hash_to_string h = h

let recovery_code_hash_of_string s =
  if is_valid_sha256_hex s then Ok s else Error `Invalid_hash

let expose_recovery_code c = c
let pp_recovery_code fmt _ = Format.pp_print_string fmt "<REDACTED>"

let generate_one_recovery_code () =
  let raw = Mirage_crypto_rng.generate 16 in
  let buf = Buffer.create 19 in
  for i = 0 to 15 do
    if i > 0 && i mod 4 = 0 then Buffer.add_char buf '-';
    let idx = Char.code raw.[i] land 0x1f in
    Buffer.add_char buf recovery_alphabet.[idx]
  done;
  Buffer.contents buf

let generate_recovery_codes ?(count = default_recovery_code_count) () =
  if count < 1 || count > 32 then
    invalid_arg
      "Camavel.Auth.Totp.generate_recovery_codes: count must be between 1 and \
       32";
  Rng_init.ensure ();
  let rec loop acc seen remaining =
    if remaining = 0 then List.rev acc
    else
      let code = generate_one_recovery_code () in
      let digest = hash_recovery_code code in
      if List.exists (fun h -> Eqaf.equal h digest) seen then
        loop acc seen remaining
      else loop ((code, digest) :: acc) (digest :: seen) (remaining - 1)
  in
  loop [] [] count

let consume_recovery_code ~stored_hashes code =
  let normalized = normalize_recovery_code code in
  let nonempty = String.length normalized > 0 in
  let candidate = Digestif.SHA256.(digest_string normalized |> to_hex) in
  let matched = ref false in
  let remaining_rev = ref [] in
  List.iter
    (fun stored ->
      let eq = Eqaf.equal candidate stored in
      if nonempty && eq && not !matched then matched := true
      else remaining_rev := stored :: !remaining_rev)
    stored_hashes;
  if !matched then `Matched (List.rev !remaining_rev) else `Invalid

let verify_recovery_code ~stored_hashes code =
  match consume_recovery_code ~stored_hashes code with
  | `Matched _ -> true
  | `Invalid -> false
