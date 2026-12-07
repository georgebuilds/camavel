type encoded_hash = string

type cost = {
  m_cost_kib : int;
  t_cost : int;
  parallelism : int;
  hash_len : int;
  salt_len : int;
}

type too_short_detail = { min_bytes : int; actual_bytes : int }
type too_long_detail = { max_bytes : int; actual_bytes : int }

type plain_error =
  [ `Too_short of too_short_detail
  | `Too_long of too_long_detail
  | `Contains_null_byte ]

type error =
  [ `Invalid_cost of string
  | `Malformed_phc
  | `Unsupported_algorithm of string
  | `Unsupported_version of int
  | `Crypto_failure of string ]

let owasp_production =
  {
    m_cost_kib = 19_456;
    t_cost = 2;
    parallelism = 1;
    hash_len = 32;
    salt_len = 16;
  }

let min_password_bytes = 12
let max_password_bytes = 128
let last_worker_domain_id : int option Atomic.t = Atomic.make None
let ensure_rng = Rng_init.ensure

let validate_cost c =
  if c.m_cost_kib < 1024 || c.m_cost_kib > 4_194_304 then
    Error "m_cost_kib must be between 1024 and 4194304 KiB"
  else if c.t_cost < 1 || c.t_cost > 1_000 then
    Error "t_cost must be between 1 and 1000"
  else if c.parallelism < 1 || c.parallelism > 64 then
    Error "parallelism must be between 1 and 64"
  else if c.m_cost_kib < 8 * c.parallelism then
    Error "m_cost_kib must be at least 8 * parallelism"
  else if c.hash_len < 16 || c.hash_len > 1024 then
    Error "hash_len must be between 16 and 1024 bytes"
  else if c.salt_len < 16 || c.salt_len > 1024 then
    Error "salt_len must be between 16 and 1024 bytes"
  else Ok c

let validate_plain ?(min_bytes = min_password_bytes)
    ?(max_bytes = max_password_bytes) s =
  if String.contains s '\x00' then Error `Contains_null_byte
  else
    let actual_bytes = String.length s in
    if actual_bytes < min_bytes then
      Error (`Too_short { min_bytes; actual_bytes })
    else if actual_bytes > max_bytes then
      Error (`Too_long { max_bytes; actual_bytes })
    else Ok s

let is_valid_b64_unpadded s =
  let len = String.length s in
  if len = 0 || len mod 4 = 1 then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      match s.[i] with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '+' | '/' -> ()
      | _ -> ok := false
    done;
    !ok

let decode_b64_unpadded s =
  if not (is_valid_b64_unpadded s) then None
  else
    match Base64.decode ~pad:false s with Ok raw -> Some raw | Error _ -> None

type parsed_phc = {
  m_cost_kib : int;
  t_cost : int;
  parallelism : int;
  salt : string;
  tag : string;
}

let parse_pos_int s =
  let len = String.length s in
  if len = 0 then None
  else
    let digits = ref true in
    for i = 0 to len - 1 do
      match s.[i] with '0' .. '9' -> () | _ -> digits := false
    done;
    if not !digits then None
    else
      match int_of_string_opt s with Some n when n > 0 -> Some n | _ -> None

let parse_phc_params params_str =
  let parts = String.split_on_char ',' params_str in
  let m = ref None and t = ref None and p = ref None in
  let rec loop = function
    | [] -> (
        match (!m, !t, !p) with
        | Some m_v, Some t_v, Some p_v -> Some (m_v, t_v, p_v)
        | _ -> None)
    | item :: rest -> (
        match String.split_on_char '=' item with
        | [ "m"; v ] when Option.is_none !m -> (
            match parse_pos_int v with
            | Some n ->
                m := Some n;
                loop rest
            | None -> None)
        | [ "t"; v ] when Option.is_none !t -> (
            match parse_pos_int v with
            | Some n ->
                t := Some n;
                loop rest
            | None -> None)
        | [ "p"; v ] when Option.is_none !p -> (
            match parse_pos_int v with
            | Some n ->
                p := Some n;
                loop rest
            | None -> None)
        | _ -> None)
  in
  loop parts

let parse_phc encoded : (parsed_phc, error) result =
  match String.split_on_char '$' encoded with
  | [ ""; alg; ver_part; params_part; b64_salt; b64_tag ] -> (
      if not (String.equal alg "argon2id") then
        Error (`Unsupported_algorithm alg)
      else if not (String.starts_with ~prefix:"v=" ver_part) then
        Error `Malformed_phc
      else
        let ver_str = String.sub ver_part 2 (String.length ver_part - 2) in
        match parse_pos_int ver_str with
        | None -> Error `Malformed_phc
        | Some v when v <> 19 -> Error (`Unsupported_version v)
        | Some _ -> (
            match
              ( parse_phc_params params_part,
                decode_b64_unpadded b64_salt,
                decode_b64_unpadded b64_tag )
            with
            | Some (m_cost_kib, t_cost, parallelism), Some salt, Some tag
              when m_cost_kib >= 8 * parallelism
                   && m_cost_kib <= 4_194_304 && t_cost >= 1 && t_cost <= 1_000
                   && parallelism >= 1 && parallelism <= 64
                   && String.length salt >= 8
                   && String.length salt <= 1024
                   && String.length tag >= 16
                   && String.length tag <= 1024 ->
                Ok { m_cost_kib; t_cost; parallelism; salt; tag }
            | _ -> Error `Malformed_phc))
  | _ -> Error `Malformed_phc

let of_phc_string s = match parse_phc s with Ok _ -> Ok s | Error _ as e -> e
let to_phc_string s = s
let pp_encoded_hash fmt _ = Format.pp_print_string fmt "<ARGON2ID_HASH>"

let derive_raw_on_pool ~pool ~t_cost ~m_cost_kib ~parallelism ~pwd ~salt
    ~hash_len =
  Camavel_argon2_preload.Argon2_preload.ensure_preloaded ();
  Eio.Executor_pool.submit_exn pool ~weight:1.0 (fun () ->
      Atomic.set last_worker_domain_id (Some (Domain.self () :> int));
      match
        Argon2.ID.hash_raw ~t_cost ~m_cost:m_cost_kib ~parallelism ~pwd ~salt
          ~hash_len
      with
      | Ok raw_hash -> Ok (Argon2.ID.hash_to_string raw_hash)
      | Error code -> Error (`Crypto_failure (Argon2.ErrorCodes.message code)))

let format_phc ~m_cost_kib ~t_cost ~parallelism ~salt ~tag =
  let b64_salt = Base64.encode_string ~pad:false salt in
  let b64_tag = Base64.encode_string ~pad:false tag in
  Printf.sprintf "$argon2id$v=19$m=%d,t=%d,p=%d$%s$%s" m_cost_kib t_cost
    parallelism b64_salt b64_tag

let hash_with_min_bytes ~min_bytes ~pool ?(cost = owasp_production) plaintext =
  match validate_plain ~min_bytes plaintext with
  | Error pe -> Error (`Plain pe)
  | Ok pwd -> (
      match validate_cost cost with
      | Error msg -> Error (`Invalid_cost msg)
      | Ok c -> (
          ensure_rng ();
          let salt = Mirage_crypto_rng.generate c.salt_len in
          match
            derive_raw_on_pool ~pool ~t_cost:c.t_cost ~m_cost_kib:c.m_cost_kib
              ~parallelism:c.parallelism ~pwd ~salt ~hash_len:c.hash_len
          with
          | Ok tag ->
              Ok
                (format_phc ~m_cost_kib:c.m_cost_kib ~t_cost:c.t_cost
                   ~parallelism:c.parallelism ~salt ~tag)
          | Error (`Crypto_failure msg) -> Error (`Crypto_failure msg)))

let hash ~pool ?cost plaintext =
  hash_with_min_bytes ~min_bytes:min_password_bytes ~pool ?cost plaintext

let rehash_verified ~pool ?cost plaintext =
  hash_with_min_bytes ~min_bytes:1 ~pool ?cost plaintext

let bounded_dummy_input = "camavel-bounded-dummy-password-placeholder"

let verify ~pool ~encoded plaintext =
  match parse_phc encoded with
  | Error _ as e -> e
  | Ok parsed -> (
      let exceeds_or_null =
        String.length plaintext > max_password_bytes
        || String.contains plaintext '\x00'
      in
      let pwd = if exceeds_or_null then bounded_dummy_input else plaintext in
      match
        derive_raw_on_pool ~pool ~t_cost:parsed.t_cost
          ~m_cost_kib:parsed.m_cost_kib ~parallelism:parsed.parallelism ~pwd
          ~salt:parsed.salt ~hash_len:(String.length parsed.tag)
      with
      | Error _ as e -> e
      | Ok derived ->
          let matches =
            String.length derived = String.length parsed.tag
            && Eqaf.equal derived parsed.tag
          in
          Ok ((not exceeds_or_null) && matches))

let hex_of_bytes raw =
  let buf = Buffer.create (String.length raw * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    raw;
  Buffer.contents buf

let make_dummy_hash ~pool ?(cost = owasp_production) () =
  ensure_rng ();
  let random_pwd = hex_of_bytes (Mirage_crypto_rng.generate 32) in
  match hash ~pool ~cost random_pwd with
  | Ok h -> h
  | Error (`Plain _) ->
      invalid_arg "Camavel.Auth.Password.make_dummy_hash: invalid dummy input"
  | Error (`Invalid_cost msg) ->
      invalid_arg ("Camavel.Auth.Password.make_dummy_hash: " ^ msg)
  | Error (`Crypto_failure msg) ->
      failwith ("Camavel.Auth.Password.make_dummy_hash: " ^ msg)
  | Error (`Malformed_phc | `Unsupported_algorithm _ | `Unsupported_version _)
    ->
      failwith "Camavel.Auth.Password.make_dummy_hash: unexpected PHC error"

let verify_user_or_dummy ~pool ~dummy_hash ~stored_hash plaintext =
  match stored_hash with
  | Some h -> (
      match verify ~pool ~encoded:h plaintext with
      | Ok matched -> matched
      | Error _ ->
          ignore (verify ~pool ~encoded:dummy_hash plaintext);
          false)
  | None ->
      ignore (verify ~pool ~encoded:dummy_hash plaintext);
      false

let needs_rehash ?(target_cost = owasp_production) encoded =
  match parse_phc encoded with
  | Error _ -> true
  | Ok parsed ->
      parsed.m_cost_kib < target_cost.m_cost_kib
      || parsed.t_cost < target_cost.t_cost
      || parsed.parallelism <> target_cost.parallelism
      || String.length parsed.tag < target_cost.hash_len

let last_worker_domain_id_for_test () = Atomic.get last_worker_domain_id

let pp_plain_error fmt = function
  | `Too_short { min_bytes; actual_bytes } ->
      Format.fprintf fmt
        "Password must be at least %d bytes long (received %d bytes)." min_bytes
        actual_bytes
  | `Too_long { max_bytes; actual_bytes } ->
      Format.fprintf fmt
        "Password must be at most %d bytes long (received %d bytes)." max_bytes
        actual_bytes
  | `Contains_null_byte ->
      Format.pp_print_string fmt "Password must not contain null bytes."

let pp_error fmt = function
  | `Invalid_cost msg -> Format.fprintf fmt "Invalid Argon2id cost: %s" msg
  | `Malformed_phc -> Format.pp_print_string fmt "Malformed PHC hash string."
  | `Unsupported_algorithm alg ->
      Format.fprintf fmt "Unsupported password hash algorithm: %s" alg
  | `Unsupported_version v ->
      Format.fprintf fmt "Unsupported Argon2 version: %d" v
  | `Crypto_failure msg -> Format.fprintf fmt "Argon2id failure: %s" msg
