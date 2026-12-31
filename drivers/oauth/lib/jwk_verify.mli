(** Pure-OCaml JWKS parser and OIDC ID-token signature and claim verifier
    supporting [RS256], [ES256], [ES384], and [EdDSA] while unconditionally
    rejecting [alg: "none"] and symmetric HMAC confusion attacks. *)

(** {1 Types and operations} *)

type alg = RS256 | ES256 | ES384 | EdDSA

type jwk = {
  kid : string option;
  alg : alg option;
  key :
    [ `Rsa of Mirage_crypto_pk.Rsa.pub
    | `P256 of Mirage_crypto_ec.P256.Dsa.pub
    | `P384 of Mirage_crypto_ec.P384.Dsa.pub
    | `Ed25519 of Mirage_crypto_ec.Ed25519.pub ];
}

type jwks = jwk list

type verified_claims = {
  iss : string;
  sub : string;
  aud : string list;
  exp : float;
  iat : float option;
  nonce : string option;
  email : string option;
  email_verified : bool;
  name : string option;
  picture : string option;
  raw : Yojson.Safe.t;
}

type verify_error =
  | Malformed_jwt of string
  | Forbidden_algorithm of string
  | Unknown_kid of string option
  | Invalid_signature
  | Issuer_mismatch of { expected : string; actual : string }
  | Audience_mismatch of { expected : string; actual : string list }
  | Azp_mismatch of { expected : string; actual : string option }
  | Token_expired of { exp : float; now : float }
  | Token_not_yet_valid of { nbf : float; now : float }
  | Nonce_mismatch
  | Missing_claim of string

val pp_verify_error : Format.formatter -> verify_error -> unit

val parse_jwks_json : Yojson.Safe.t -> (jwks, string) result
(** Reads the supported signing keys of a JWKS. Skips keys with another [use],
    an unsupported [alg] or curve, and P-384 keys that are malformed or declare
    an [alg] other than [ES384]. *)

val verify_id_token :
  jwks:jwks ->
  expected_issuer:string ->
  expected_audience:string ->
  expected_nonce:string ->
  now_s:float ->
  ?clock_skew_s:float ->
  string ->
  (verified_claims, verify_error) result
(** Enforces [RS256 | ES256 | ES384 | EdDSA] allowlist (unconditionally
    rejecting ["none"] and ["HS256"/"HS384"/"HS512"]), verifies cryptographic
    signature matching JWK key type, checks [iss], [aud] (+ [azp] for
    multi-audience), [exp]/[nbf]/[iat] within [clock_skew_s] (default [60.0]),
    and validates [nonce] via [Eqaf.equal]. *)

(** {1 Test seams}

    Not part of the stable public API. *)
module For_tests : sig
  val verify_signature :
    alg:alg -> signing_input:string -> signature:string -> jwk -> bool
  (** Checks a raw signature against one key, for published test vectors. *)
end
