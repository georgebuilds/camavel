(** Redacted cryptographic secret wrapper enforcing minimum byte length for
    [APP_KEY] and preventing accidental string serialization. *)

(** {1 Types and operations} *)

type t = Camavel_http.Secret.t

type too_short_detail = Camavel_http.Secret.too_short_detail = {
  decoded_bytes : int;
  min_bytes : int;
}

type decode_error =
  [ `Empty | `Invalid_base64 | `Invalid_hex | `Too_short of too_short_detail ]

val min_app_key_bytes : int
(** Equal to [32] (256 bits). *)

val redacted : string
(** Equal to ["<REDACTED>"]. *)

val decode_app_key : string -> (t, decode_error) result
(** Decodes ["base64:..."], ["hex:..."], or raw byte strings and enforces
    [String.length decoded >= min_app_key_bytes]. Error values do not retain or
    echo the input string. *)

val of_raw_bytes : ?min_bytes:int -> string -> (t, decode_error) result
(** Wraps raw binary or ASCII secret material enforcing [min_bytes] (defaults to
    [32]). *)

val of_nonempty_token : string -> (t, [ `Empty ]) result
(** Wraps third-party API credentials that may be shorter than 32 bytes while
    preserving redaction and constant-time equality. *)

val derive_subkey : t -> context:string -> bytes_len:int -> string
(** Derives [bytes_len] pseudorandom bytes via RFC 5869 HKDF-SHA256 using
    [info = context] and a fixed framework salt ["camavel.hkdf.v1"]. Raises
    [Invalid_argument] when [bytes_len <= 0 || bytes_len > 8160]. *)

val expose_for_crypto : t -> string
(** Explicit low-level accessor reserved for cryptographic primitives. *)

val byte_length : t -> int

val equal : t -> t -> bool
(** Constant-time equality: compares lengths with [Int.equal] and SHA-256
    digests of both secrets with [Eqaf.equal] so timing does not leak secret
    contents or prefix matches. *)

val pp : Format.formatter -> t -> unit
(** Always prints ["<REDACTED>"]. *)

val pp_decode_error : Format.formatter -> decode_error -> unit
val decode_error_to_string : decode_error -> string
