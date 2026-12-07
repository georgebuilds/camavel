(* MIT License. RFC 7636 PKCE S256 generator and constant-time comparison. *)

type t = {
  code_verifier : Camavel_http.Secret.t;
  code_challenge : string;
  challenge_method : string;
}

let rng_mutex = Mutex.create ()
let rng_ready = Atomic.make false

let ensure_rng () =
  if not (Atomic.get rng_ready) then (
    Mutex.lock rng_mutex;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock rng_mutex)
      (fun () ->
        if not (Atomic.get rng_ready) then (
          Mirage_crypto_rng_unix.use_default ();
          Atomic.set rng_ready true)))

let b64url_encode_nopad raw =
  Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet raw

let s256_challenge verifier =
  let digest = Digestif.SHA256.(digest_string verifier |> to_raw_string) in
  b64url_encode_nopad digest

let constant_time_equal a b =
  Int.equal (String.length a) (String.length b) && Eqaf.equal a b

let verify_s256 ~verifier ~challenge =
  constant_time_equal (s256_challenge verifier) challenge

let random_token ?(bytes = 32) () =
  if bytes < 16 || bytes > 128 then
    invalid_arg "Camavel_socialite.Pkce.random_token: bytes must be 16..128";
  ensure_rng ();
  let raw = Mirage_crypto_rng.generate bytes in
  b64url_encode_nopad raw

let generate ?(verifier_bytes = 32) () =
  if verifier_bytes < 32 || verifier_bytes > 96 then
    invalid_arg "Camavel_socialite.Pkce.generate: verifier_bytes must be 32..96";
  let raw_verifier = random_token ~bytes:verifier_bytes () in
  let code_verifier =
    match Camavel_http.Secret.of_raw_bytes ~min_bytes:32 raw_verifier with
    | Ok s -> s
    | Error _ ->
        failwith "Camavel_socialite.Pkce.generate: unexpected verifier length"
  in
  let code_challenge = s256_challenge raw_verifier in
  { code_verifier; code_challenge; challenge_method = "S256" }

let pp fmt pkce =
  Format.fprintf fmt
    "{ code_verifier = %a; code_challenge = %S; challenge_method = %S }"
    Camavel_http.Secret.pp pkce.code_verifier pkce.code_challenge
    pkce.challenge_method
