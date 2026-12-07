(** In-process Eio OAuth2 / OIDC mock provider server supporting PKCE S256
    validation, RS256/ES256/EdDSA signing, live JWKS kid rotation, OIDC
    discovery, and GitHub /user + /user/emails endpoints. *)

type key_bundle = {
  rsa_kid : string;
  rsa_priv : Mirage_crypto_pk.Rsa.priv;
  ec_kid : string;
  ec_priv : Mirage_crypto_ec.P256.Dsa.priv;
  ec_pub : Mirage_crypto_ec.P256.Dsa.pub;
  ed_kid : string;
  ed_priv : Mirage_crypto_ec.Ed25519.priv;
  ed_pub : Mirage_crypto_ec.Ed25519.pub;
}

val generate_keys : ?suffix:string -> unit -> key_bundle
val jwks_json_of_keys : key_bundle list -> Yojson.Safe.t

val sign_rs256 :
  key:Mirage_crypto_pk.Rsa.priv -> kid:string -> Yojson.Safe.t -> string

val sign_es256 :
  key:Mirage_crypto_ec.P256.Dsa.priv -> kid:string -> Yojson.Safe.t -> string

val sign_eddsa :
  key:Mirage_crypto_ec.Ed25519.priv -> kid:string -> Yojson.Safe.t -> string

val sign_unsigned_alg : alg:string -> ?kid:string -> Yojson.Safe.t -> string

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
  ?alg:[ `RS256 | `ES256 | `EdDSA ] ->
  unit ->
  unit

val rotate_keys : t -> unit
val set_github_emails : t -> (string * bool * bool) list -> unit
val close : t -> unit
