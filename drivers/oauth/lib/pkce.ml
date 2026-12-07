(* MIT License. RFC 7636 PKCE S256 generator and constant-time equality. *)

type pair = {
  code_verifier : Camavel.Secret.t;
  code_challenge : string;
  challenge_method : string;
}

let rng_initialized = Atomic.make false

let ensure_rng () =
  if Atomic.compare_and_set rng_initialized false true then
    Mirage_crypto_rng_unix.use_default ()

let b64url_encode_nopad raw =
  Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet raw

let compute_s256_challenge verifier =
  let digest = Digestif.SHA256.(digest_string verifier |> to_raw_string) in
  b64url_encode_nopad digest

let random_token ?(bytes = 32) () =
  if bytes < 16 || bytes > 128 then
    invalid_arg "Camavel_driver_oauth.Pkce.random_token: bytes must be 16..128";
  ensure_rng ();
  let raw = Mirage_crypto_rng.generate bytes in
  b64url_encode_nopad raw

let generate () =
  let raw_verifier = random_token ~bytes:32 () in
  let code_verifier =
    match Camavel.Secret.of_raw_bytes ~min_bytes:32 raw_verifier with
    | Ok s -> s
    | Error _ -> failwith "Pkce.generate: unexpected verifier length"
  in
  let code_challenge = compute_s256_challenge raw_verifier in
  { code_verifier; code_challenge; challenge_method = "S256" }

let constant_time_equal a b =
  Int.equal (String.length a) (String.length b) && Eqaf.equal a b
