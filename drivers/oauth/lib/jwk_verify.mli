(** Pure-OCaml JWKS parser and OIDC ID-token signature and claim verifier
    supporting [RS256], [ES256], [ES384], and [EdDSA] while unconditionally
    rejecting [alg: "none"] and symmetric HMAC confusion attacks. *)

(** {1 Types and operations} *)

type alg = RS256 | ES256 | ES384 | EdDSA

(** The algorithms that are accepted from one provider. Unsigned and [HS*]
    tokens cannot be allowed, because {!type-alg} does not contain them. *)
module Policy : sig
  type t

  val default : t
  (** [RS256], [ES256], [ES384], and [EdDSA]. An algorithm that a later release
      adds is not included automatically. *)

  val of_algs : alg list -> (t, [ `Empty ]) result
  (** Accepts only the listed algorithms. *)

  val allows : t -> alg -> bool
end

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
(** Reads the usable signing keys of a JWKS. As RFC 7517 section 5 recommends, a
    key that cannot be used is skipped, and the other keys stay available. That
    covers keys that are malformed, RSA keys shorter than 2048 bits, keys with
    another [use], keys whose [key_ops] does not contain ["verify"], keys with a
    [kid] that is not a string, and keys with an unsupported [alg] or one that
    does not fit the key type and curve. Returns [Error] only when the document
    does not contain a [keys] array. *)

val verify_id_token :
  jwks:jwks ->
  expected_issuer:string ->
  expected_audience:string ->
  expected_nonce:string ->
  now_s:float ->
  ?clock_skew_s:float ->
  ?policy:Policy.t ->
  string ->
  (verified_claims, verify_error) result
(** Checks the token [alg] against [policy] (default {!Policy.default}) before
    it selects a key, and returns [Forbidden_algorithm] when it is not allowed.
    ["none"] and [HS*] are always refused. A header with [crit], or with a [kid]
    that is not a string, is [Malformed_jwt]. Then verifies the signature with a
    JWK whose type fits the algorithm, checks [iss], [aud] (+ [azp] for
    multi-audience), [exp]/[nbf]/[iat] within [clock_skew_s] (default [60.0]),
    and validates [nonce] via [Eqaf.equal]. *)

(** {1 Test seams}

    Not part of the stable public API. *)
module For_tests : sig
  val verify_signature :
    alg:alg -> signing_input:string -> signature:string -> jwk -> bool
  (** Checks a raw signature against one key, for published test vectors. *)
end
