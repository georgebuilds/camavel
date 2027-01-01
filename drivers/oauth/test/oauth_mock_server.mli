(** In-process Eio OAuth2 / OIDC mock provider server supporting PKCE S256
    validation, RS256/PS256/ES256/ES384/EdDSA signing, live JWKS kid rotation,
    OIDC discovery, an [/authorize] page for browsers, and GitHub /user +
    /user/emails endpoints. *)

type key_bundle = {
  rsa_kid : string;
  rsa_priv : Mirage_crypto_pk.Rsa.priv;
  pss_kid : string;
  pss_priv : Mirage_crypto_pk.Rsa.priv;  (** For [PS256]. *)
  ec_kid : string;
  ec_priv : Mirage_crypto_ec.P256.Dsa.priv;
  ec_pub : Mirage_crypto_ec.P256.Dsa.pub;
  p384_kid : string;
  p384_priv : Mirage_crypto_ec.P384.Dsa.priv;
  p384_pub : Mirage_crypto_ec.P384.Dsa.pub;
  ed_kid : string;
  ed_priv : Mirage_crypto_ec.Ed25519.priv;
  ed_pub : Mirage_crypto_ec.Ed25519.pub;
}

val generate_keys : ?suffix:string -> unit -> key_bundle
val b64url : string -> string

val p384_jwk :
  ?alg:string option ->
  ?crv:string ->
  kid:string ->
  Mirage_crypto_ec.P384.Dsa.pub ->
  Yojson.Safe.t

val rsa_jwk :
  ?alg:string -> kid:string -> Mirage_crypto_pk.Rsa.pub -> Yojson.Safe.t

val jwks_of_bundle : key_bundle -> Yojson.Safe.t list
val jwks_json_of_keys : key_bundle list -> Yojson.Safe.t

val sign_rs256 :
  ?alg:string ->
  key:Mirage_crypto_pk.Rsa.priv ->
  kid:string ->
  Yojson.Safe.t ->
  string
(** Signs with PKCS #1 v1.5 and SHA-256, whatever name [alg] puts in the header.
*)

val sign_ps256 :
  ?alg:string ->
  ?slen:int ->
  ?encode:(string -> string) ->
  key:Mirage_crypto_pk.Rsa.priv ->
  kid:string ->
  Yojson.Safe.t ->
  string
(** Signs with PSS and SHA-256. [slen] is the salt length, and [encode] changes
    the signature. *)

val sign_es256 :
  key:Mirage_crypto_ec.P256.Dsa.priv -> kid:string -> Yojson.Safe.t -> string

val sign_es384 :
  ?alg:string ->
  ?encode:(string * string -> string) ->
  key:Mirage_crypto_ec.P384.Dsa.priv ->
  kid:string ->
  Yojson.Safe.t ->
  string
(** [alg] and [encode] override the header name and the [r || s] signature
    encoding, to build tokens that must be refused. *)

val sign_eddsa :
  ?alg:string ->
  key:Mirage_crypto_ec.Ed25519.priv ->
  kid:string ->
  Yojson.Safe.t ->
  string

val sign_unsigned_alg : alg:string -> ?kid:string -> Yojson.Safe.t -> string

type token_alg =
  [ `RS256
  | `PS256
  | `ES256
  | `ES384
  | `EdDSA
  | `Ed25519
  | `Signed_by of Yojson.Safe.t -> string
    (** Makes the whole token from the claims. *) ]

type t

val start :
  sw:Eio.Switch.t ->
  net:[> `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  client_id:string ->
  client_secret:string ->
  unit ->
  t

val port : t -> int
val issuer : t -> string
val base_url : t -> string

val register_auth_code :
  t ->
  code:string ->
  code_challenge:string ->
  nonce:string ->
  sub:string ->
  email:string ->
  email_verified:bool ->
  ?alg:token_alg ->
  ?extra_audience:string ->
  unit ->
  unit
(** [extra_audience] makes [aud] a list of the client ID and this value, and
    adds [azp]. *)

val rotate_keys : ?suffix:string -> t -> unit

val signing_keys : t -> key_bundle
(** The keys that sign new tokens. *)

val set_jwks : t -> Yojson.Safe.t option -> unit
(** Publishes this document instead of the signing keys. *)

val set_jwks_delay : t -> float -> unit
(** How many seconds the JWKS response takes. The default is 0.05. *)

val jwks_requests : t -> int
(** How often the JWKS was requested. *)

val set_github_emails : t -> (string * bool * bool) list -> unit
val close : t -> unit

val set_github_id : t -> Yojson.Safe.t -> unit
(** The [id] in the [/user] response. *)
