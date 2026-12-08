(** Stripe-style timestamped HMAC-SHA256 webhook signature verification.

    A signature header has the form [t=<unix-seconds>,v1=<hex-hmac-sha256>]. The
    authenticated message is [<timestamp>.<raw-body>], where [<timestamp>] is
    the exact canonical decimal value from the header and [raw-body] is the
    request body bytes before any JSON or form decoding. The HMAC key is the
    provider's configured webhook secret used directly, without HKDF subkey
    derivation. A header may carry more than one [v1] value; verification
    succeeds when any value matches. Unknown scheme keys such as [v0] are
    ignored.

    Missing and malformed headers, timestamps outside the tolerance window, and
    signature mismatches are reported separately so callers can map
    [`Missing_header], [`Malformed_header], [`Stale_timestamp], and
    [`Future_timestamp] to [400 Bad Request] and [`Invalid_signature] to
    [401 Unauthorized]. *)

(** {1 Types and errors} *)

type timestamp_error = { timestamp : int64; now : int64; tolerance_s : int }
(** Details of a timestamp outside the accepted window. [timestamp] is the
    supplied header timestamp, [now] is the comparison time, and [tolerance_s]
    is the configured window in seconds. *)

type error =
  [ `Missing_header
  | `Malformed_header
  | `Stale_timestamp of timestamp_error
  | `Future_timestamp of timestamp_error
  | `Invalid_signature ]

val pp_error : Format.formatter -> error -> unit
val error_to_string : error -> string

val default_tolerance_s : int
(** Equal to [300] seconds. *)

val default_header_name : string
(** Equal to ["Stripe-Signature"]. *)

(** {1 Signing} *)

val signature_hex : secret:Secret.t -> timestamp:int64 -> body:string -> string
(** Returns the lowercase hexadecimal HMAC-SHA256 of ["<timestamp>.<body>"]
    using [secret] directly as the key. *)

val sign : secret:Secret.t -> timestamp:int64 -> body:string -> string
(** Returns a complete ["t=<timestamp>,v1=<hex>"] header value for tests and
    local development. The timestamp is emitted as a canonical decimal. *)

(** {1 Verification} *)

val verify :
  secret:Secret.t ->
  ?now:int64 ->
  ?tolerance_s:int ->
  header:string option ->
  string ->
  (unit, error) result
(** [verify ~secret ~header body] verifies [header] against the raw [body].
    [now] defaults to the current Unix time in seconds, and [tolerance_s]
    defaults to {!default_tolerance_s}. A header is accepted when its timestamp
    is within [now - tolerance_s] through [now + tolerance_s] inclusive and at
    least one [v1] digest equals the expected HMAC. Digests are compared as raw
    32-byte values with [Eqaf.equal], and every supplied digest is compared.

    [None] returns [`Missing_header]. Empty values, missing [t] or [v1],
    duplicate [t], non-canonical or non-decimal timestamps, and non-hex or
    non-32-byte digests return [`Malformed_header]. Timestamps below or above
    the window return [`Stale_timestamp] or [`Future_timestamp]. A well-formed
    header with no matching digest returns [`Invalid_signature]. Raises
    [Invalid_argument] when [tolerance_s] is negative. *)

val verify_request :
  secret:Secret.t ->
  ?now:int64 ->
  ?tolerance_s:int ->
  ?header_name:string ->
  Request.t ->
  (unit, error) result
(** Reads [header_name] (default {!default_header_name}) and the buffered raw
    request body, then calls {!verify}. Use this for Stripe-style webhooks where
    the body must remain byte-for-byte identical to the signed payload. A
    missing header returns [`Missing_header] without reading the body. Raises
    [Request.Payload_too_large] when the body exceeds the request's effective
    cap and [Invalid_argument] when [tolerance_s] is negative. *)
