(* MIT License. RFC 9562 CSPRNG UUIDv7 generator using Mirage_crypto_rng and Eio.Time.clock. *)

let generate_string ~clock () =
  Rng_init.ensure ();
  let now_ms_f = Float.floor (Eio.Time.now clock *. 1000.0) in
  let ms =
    if Float.is_finite now_ms_f && now_ms_f >= 0.0 then Int64.of_float now_ms_f
    else 0L
  in
  let rand = Mirage_crypto_rng.generate 10 in
  let r i = Char.code rand.[i] in
  let b0 = Int64.to_int (Int64.shift_right_logical ms 40) land 0xff in
  let b1 = Int64.to_int (Int64.shift_right_logical ms 32) land 0xff in
  let b2 = Int64.to_int (Int64.shift_right_logical ms 24) land 0xff in
  let b3 = Int64.to_int (Int64.shift_right_logical ms 16) land 0xff in
  let b4 = Int64.to_int (Int64.shift_right_logical ms 8) land 0xff in
  let b5 = Int64.to_int ms land 0xff in
  let b6 = r 0 land 0x0f lor 0x70 in
  let b7 = r 1 in
  let b8 = r 2 land 0x3f lor 0x80 in
  let b9 = r 3 in
  let b10 = r 4 in
  let b11 = r 5 in
  let b12 = r 6 in
  let b13 = r 7 in
  let b14 = r 8 in
  let b15 = r 9 in
  Printf.sprintf
    "%02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x" b0 b1
    b2 b3 b4 b5 b6 b7 b8 b9 b10 b11 b12 b13 b14 b15

let generate_user_id ~clock () =
  Result.get_ok
    (Camavel_shared.Ids.User_id.of_string (generate_string ~clock ()))

let generate_post_id ~clock () =
  Result.get_ok
    (Camavel_shared.Ids.Post_id.of_string (generate_string ~clock ()))
