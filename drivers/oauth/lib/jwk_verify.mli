(** Pure-OCaml JWKS parser and OIDC ID-token signature and claim verifier
    supporting [RS256], [PS256], [ES256], [ES384], and [EdDSA] while
    unconditionally rejecting [alg: "none"] and symmetric HMAC confusion
    attacks. *)

(** {1 Types and operations} *)

type alg =
  | RS256
  | PS256
      (** RSASSA-PSS with SHA-256, MGF1 with SHA-256, and a 32-byte salt. *)
  | ES256
  | ES384
  | EdDSA
      (** Ed25519. Tokens and keys can name it ["EdDSA"] or, as in RFC 9864,
          ["Ed25519"]. *)

(** The algorithms that are accepted from one provider. Unsigned and [HS*]
    tokens cannot be allowed, because {!type-alg} does not contain them. *)
module Policy : sig
  type t

  val default : t
  (** [RS256], [ES256], [ES384], and [EdDSA]. [PS256] is not included, so a
      provider that signs with it needs {!of_algs}. An algorithm that a later
      release adds is not included automatically. *)

  val of_algs : alg list -> (t, [ `Empty ]) result
  (** Accepts only the listed algorithms. [EdDSA] covers both of its names. With
      both [RS256] and [PS256], each RSA key must be bound to one of them, see
      {!Key_set.for_policy}. *)

  val allows : t -> alg -> bool

  val equal : t -> t -> bool
  (** Whether both allow the same algorithms. *)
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

(** A provider's JWKS with a reason for each key that is not used. *)
module Key_set : sig
  type skipped = {
    kid : string option;
    reason : string;  (** A fixed text without any content of the key. *)
  }

  type t = { usable : jwks; skipped : skipped list }

  val of_json : Yojson.Safe.t -> (t, string) result
  (** Like {!parse_jwks_json}, and also reports the skipped keys. *)

  val for_policy : Policy.t -> t -> t
  (** Skips the RSA keys that {!verify_id_token} does not use with this policy,
      with a reason. When it allows both [RS256] and [PS256], those are keys
      without an [alg], and keys with the same modulus that are published for
      both algorithms, also under different key IDs. Any other policy does not
      skip a key.

      {!verify_id_token} applies the same rule to the list that it gets, so the
      error for a token that needs a skipped key depends on that list. It is
      [Invalid_signature] with the original keys, and [Unknown_kid] with
      [usable] when no other key there matches the token. *)
end

val parse_jwks_json : Yojson.Safe.t -> (jwks, string) result
(** Reads the usable signing keys of a JWKS. As RFC 7517 section 5 recommends, a
    key that cannot be used is skipped, and the other keys stay available. That
    covers:
    - malformed keys and keys that repeat a JSON member;
    - RSA keys shorter than 2048 bits;
    - keys with a [use] other than ["sig"];
    - keys whose [key_ops] is malformed, repeats a value, does not contain
      ["verify"], or contains an encryption or key agreement operation although
      [use] is ["sig"];
    - keys with a [kid] that is not a string;
    - keys with an unsupported [alg], or one that does not fit the key type and
      curve.

    Returns [Error] only when the document does not contain a [keys] array or
    repeats a member. The list can be empty. *)

val precheck_token : ?policy:Policy.t -> string -> (unit, verify_error) result
(** Makes the checks of {!verify_id_token} that do not need a key: the encoding,
    repeated JSON members, [policy], [crit], and the type of [kid]. It does
    {e not} verify the signature or the claims, so [Ok ()] does not mean that
    the token is genuine. *)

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
    ["none"] and [HS*] are always refused. A header with [crit], a [kid] that is
    not a string, and a header or payload that repeats a JSON member are
    [Malformed_jwt]. Then verifies the signature with a JWK whose type fits the
    algorithm. An RSA key that {!Key_set.for_policy} skips does not verify any
    token. The result is [Unknown_kid] when [jwks] does not contain a key with
    the token's [kid], or any key for a token without one, and
    [Invalid_signature] when it contains such keys but none of them verifies the
    signature. Then checks [iss], [aud] (+ [azp] for multi-audience),
    [exp]/[nbf]/[iat] within [clock_skew_s] (default [60.0]), and validates
    [nonce] via [Eqaf.equal]. *)

(** {1 Test seams}

    Not part of the stable public API. *)
module For_tests : sig
  val verify_signature :
    alg:alg -> signing_input:string -> signature:string -> jwk -> bool
  (** Checks a raw signature against one key, for published test vectors. *)
end
