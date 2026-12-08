(** HKDF-SHA256 subkey derivation and HMAC-SHA256 signed temporary URLs for
    local storage downloads, email links, and other capability URLs. *)

(** {1 Types and errors} *)

type error = [ `Malformed | `Invalid_signature | `Expired ]

val pp_error : Format.formatter -> error -> unit
val error_to_string : error -> string

(** {1 URL issuance} *)

val sign :
  app_key:Secret.t ->
  ?base_url:string ->
  ?query:(string * string) list ->
  meth:Method.t ->
  path:string ->
  expires:int64 ->
  unit ->
  string
(** Signs [meth], the encoded absolute [path], sorted [query] pairs, and the
    [expires] Unix epoch second. The signature uses HMAC-SHA256 with a dedicated
    subkey derived by
    [Secret.derive_subkey app_key ~context:"camavel.signed_url.v1"
     ~bytes_len:32], encoded as 43-character unpadded URL-safe Base64 in the
    [signature] query parameter. [expires] is emitted as a decimal [expires]
    query parameter.

    [base_url] defaults to the empty string, producing an origin-relative URL.
    When supplied, it must be an HTTP(S) origin without userinfo, a path prefix,
    query, or fragment. [path] must start with one ['/'] and must not contain a
    query or fragment. [query] must not contain the reserved [expires] or
    [signature] keys. Duplicate non-reserved keys are supported and sorted by
    key and then value. Raises [Invalid_argument] for invalid inputs or a
    negative [expires]. The URL host is deliberately outside the signed
    representation; verification covers the request method, path, query, and
    expiry. *)

val temporary :
  app_key:Secret.t ->
  ?base_url:string ->
  ?query:(string * string) list ->
  meth:Method.t ->
  path:string ->
  now:int64 ->
  ttl_s:int ->
  unit ->
  string
(** Calls {!sign} with [expires = now + ttl_s]. Raises [Invalid_argument] when
    [now] is negative, [ttl_s <= 0], or the expiry overflows [int64]. *)

(** {1 Verification} *)

val verify :
  app_key:Secret.t ->
  meth:Method.t ->
  now:int64 ->
  string ->
  (unit, error) result
(** Verifies an absolute or origin-relative signed URL. Query ordering and
    equivalent percent encodings do not affect verification. Exactly one
    canonical decimal [expires] and one canonical Base64URL [signature] are
    required; fragments, duplicates, and malformed values return [`Malformed].
    HMAC candidates are compared as raw 32-byte strings with [Eqaf.equal] before
    expiry is reported. A URL is valid strictly while [now < expires]. *)

val verify_request :
  app_key:Secret.t -> now:int64 -> Request.t -> (unit, error) result
(** Verifies [Request.meth] and [Request.raw_target], making this suitable for
    direct-style handlers and router middleware serving temporary local-disk
    storage URLs or consuming signed email links. *)
