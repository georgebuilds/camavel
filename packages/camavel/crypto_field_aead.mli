(** Purpose-scoped ChaCha20-Poly1305 AEAD for encrypting sensitive database
    columns such as TOTP secrets at rest, with HKDF-SHA256 subkey separation and
    key-rotation fallback via [previous_keys]. *)

(** {1 Types and operations} *)

type t
(** Opaque field AEAD cipher holding the derived primary key and any retired
    fallback keys. Always redacted by {!pp}. *)

type error = [ `Malformed | `Decryption_failed ]
type decrypt_result = { plaintext : string; decrypted_with_previous_key : bool }

val create :
  app_key:Secret.t ->
  ?previous_keys:Secret.t list ->
  purpose:string ->
  unit ->
  t
(** Derives independent 256-bit ChaCha20-Poly1305 subkeys for [app_key] and each
    entry in [previous_keys] using RFC 5869 HKDF-SHA256 scoped to
    ["camavel.crypto.field_aead.v1:" ^ purpose]. Raises [Invalid_argument] if
    [purpose] is empty, whitespace-only, or contains NUL bytes. *)

val purpose : t -> string
(** Returns the purpose identifier bound to this cipher. *)

val encrypt : t -> ?aad:string -> string -> string
(** Encrypts [plaintext] with the primary derived key and a fresh 96-bit CSPRNG
    nonce, returning a versioned URL-safe unpadded Base64 token (["v1.<b64>"]).
    Optional [aad] binds the ciphertext to record-scoped context (such as a user
    ID) in addition to the cipher's [purpose]. *)

val decrypt_with_info :
  t -> ?aad:string -> string -> (decrypt_result, error) result
(** Authenticates and decrypts a token produced by {!encrypt}, trying the
    primary key first and then [previous_keys] in order. Reports
    [decrypted_with_previous_key = true] when a fallback key succeeded so
    callers can lazily re-encrypt with the primary key. *)

val decrypt : t -> ?aad:string -> string -> (string, error) result
(** Equivalent to {!decrypt_with_info}, returning only the authenticated
    plaintext. *)

val pp : Format.formatter -> t -> unit
(** Always prints ["<REDACTED>"]. *)

val pp_error : Format.formatter -> error -> unit
val error_to_string : error -> string
