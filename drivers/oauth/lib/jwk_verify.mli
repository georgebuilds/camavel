(** Pure-OCaml JWKS parser and OIDC ID-token signature and claim verifier
    supporting [RS256], [PS256], [ES256], [ES384], and [EdDSA], and ML-DSA
    through a verifier that the application supplies, while unconditionally
    rejecting [alg: "none"] and symmetric HMAC confusion attacks. *)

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
  | ML_DSA_44
      (** The JOSE name is ["ML-DSA-44"] (RFC 9964). Camavel cannot verify the
          three ML-DSA algorithms itself. Each needs an {!External_verifier}. *)
  | ML_DSA_65  (** ["ML-DSA-65"]. *)
  | ML_DSA_87  (** ["ML-DSA-87"]. *)

(** The algorithms that are accepted from one provider. Unsigned and [HS*]
    tokens cannot be allowed, because {!type-alg} does not contain them. *)
module Policy : sig
  type t

  val default : t
  (** [RS256], [ES256], [ES384], and [EdDSA]. [PS256] and the ML-DSA algorithms
      are not included, so a provider that signs with them needs {!of_algs}. An
      algorithm that a later release adds is not included automatically. *)

  val of_algs : alg list -> (t, [ `Empty ]) result
  (** Accepts only the listed algorithms. [EdDSA] covers both of its names. With
      both [RS256] and [PS256], each RSA key must be bound to one of them, see
      {!Key_set.for_policy}. An ML-DSA algorithm also needs an
      {!External_verifier}. *)

  val allows : t -> alg -> bool

  val equal : t -> t -> bool
  (** Whether both allow the same algorithms. *)
end

(** A connection point for an ML-DSA implementation that the application
    supplies. Camavel does not contain one and has not verified any. An
    implementation that accepts a forged signature lets an attacker sign in as
    any user of the provider, so check it before you connect it. *)
module External_verifier : sig
  type t

  val make :
    alg:string ->
    verify:(public_key:string -> signature:string -> message:string -> bool) ->
    (t, [ `Reserved_algorithm | `Unsupported_algorithm ]) result
  (** [alg] is the exact JOSE name: ["ML-DSA-44"], ["ML-DSA-65"], or
      ["ML-DSA-87"]. ["none"], names that start with [HS], and the algorithms
      that Camavel verifies itself are [`Reserved_algorithm]. Any other name is
      [`Unsupported_algorithm].

      [verify] must do the complete signature verification of pure ML-DSA in
      FIPS 204 (algorithm 3, not HashML-DSA) with an empty context string, as
      RFC 9964 section 5 requires. That includes decoding the public key and the
      signature, and refusing those that FIPS 204 does not allow. It gets raw
      bytes: [public_key] and [signature] without base64url, both already with
      the exact length for [alg], and [message], which is the encoded header, a
      dot, and the encoded payload of the token. It must return [true] only for
      a valid signature.

      [Eio.Cancel.Cancelled], [Out_of_memory], [Stack_overflow], and [Sys.Break]
      from [verify] are raised again with their backtrace, and no other key is
      tried. Any other exception counts as an invalid signature and is not
      reported.

      [verify] can run in several callbacks at the same time.

      A verifier does not have an effect until the policy of the provider also
      lists its algorithm. *)

  val alg : t -> alg
end

type jwk = {
  kid : string option;
  alg : alg option;
  key :
    [ `Rsa of Mirage_crypto_pk.Rsa.pub
    | `P256 of Mirage_crypto_ec.P256.Dsa.pub
    | `P384 of Mirage_crypto_ec.P384.Dsa.pub
    | `Ed25519 of Mirage_crypto_ec.Ed25519.pub
    | `Akp of string
      (** The raw public key of an ML-DSA algorithm. [alg] must name it. *) ];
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
  | Untrusted_audience
      (** The token names [expected_audience] and also an audience that is not
          in [trusted_audiences]. *)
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
  (** Skips the keys that {!verify_id_token} does not use with this policy, with
      a reason:
      - ML-DSA keys whose algorithm it does not allow;
      - when it allows both [RS256] and [PS256], RSA keys without an [alg], and
        RSA keys with the same modulus that are published for both algorithms,
        also under different key IDs.

      {!verify_id_token} applies the same rule to the list that it gets. It
      checks the token's algorithm first, so a token whose algorithm the policy
      does not allow, or an ML-DSA token without exactly one verifier, is
      [Forbidden_algorithm] with any list. Only for a token that passes these
      checks does the error depend on the list. When the token needs a skipped
      key, it is [Invalid_signature] with the original keys, and [Unknown_kid]
      with [usable] when no other key there matches the token. *)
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
      curve;
    - ML-DSA keys (type ["AKP"]) without an [alg], with a [priv] member, or
      whose [pub] does not have the exact length for the [alg].

    The list contains valid ML-DSA keys as [`Akp], also when the application
    does not use ML-DSA. {!Key_set.for_policy} removes the keys that a policy
    does not allow, and {!verify_id_token} does not use them.

    Returns [Error] only when the document does not contain a [keys] array or
    repeats a member. The list can be empty. *)

val precheck_token : ?policy:Policy.t -> string -> (unit, verify_error) result
(** Makes the checks of {!verify_id_token} that do not need a key: the encoding,
    repeated JSON members, [policy], [crit], and the type of [kid]. It does
    {e not} verify the signature or the claims, so [Ok ()] does not mean that
    the token is genuine. It does not know which external verifiers are
    connected. *)

val verify_id_token :
  jwks:jwks ->
  expected_issuer:string ->
  expected_audience:string ->
  expected_nonce:string ->
  now_s:float ->
  ?clock_skew_s:float ->
  ?policy:Policy.t ->
  ?external_verifiers:External_verifier.t list ->
  ?trusted_audiences:string list ->
  string ->
  (verified_claims, verify_error) result
(** Checks the token [alg] against [policy] (default {!Policy.default}) before
    it selects a key, and returns [Forbidden_algorithm] when it is not allowed.
    ["none"] and [HS*] are always refused. An ML-DSA token is also
    [Forbidden_algorithm] unless [external_verifiers] (default [[]]) contains
    exactly one verifier for its algorithm. A header with [crit], a [kid] that
    is not a string, and a header or payload that repeats a JSON member are
    [Malformed_jwt]. Then verifies the signature with a JWK whose type fits the
    algorithm. A key that {!Key_set.for_policy} skips does not verify any token.
    The result is [Unknown_kid] when [jwks] does not contain a key with the
    token's [kid], or any key for a token without one, and [Invalid_signature]
    when it contains such keys but none of them verifies the signature. When
    several keys have the token's [kid], the first four that can verify it are
    tried, in the order of [jwks]. Keys that do not fit the algorithm or the
    policy, or that have a wrong size, do not count. Then checks [iss], [aud],
    [azp], [exp]/[nbf]/[iat] within [clock_skew_s] (default [60.0]), and
    validates [nonce] via [Eqaf.equal].

    [aud] must contain [expected_audience], and every other value must be in
    [trusted_audiences] (default [[]]), compared exactly. A token with several
    values needs an [azp], and an [azp] must be [expected_audience]. *)

(** {1 Test seams}

    Not part of the stable public API. *)
module For_tests : sig
  val verify_signature :
    ?external_verifiers:External_verifier.t list ->
    alg:alg ->
    signing_input:string ->
    signature:string ->
    jwk ->
    bool
  (** Checks a raw signature against one key, for published test vectors. *)
end
