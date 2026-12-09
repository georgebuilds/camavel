(** Sanctum-style token generation, parsing, checksums, and hashing. *)

(** {1 Constants} *)

val default_prefix : string
(** Equal to ["cmv_pat_"]. *)

val max_token_bytes : int
(** Equal to [256]. Parsing rejects longer input before any other check. *)

val lookup_id_length : int
(** Equal to [12] base62 characters. *)

val secret_length : int
(** Equal to [43] base62 characters, about 256 bits. *)

val checksum_length : int
(** Equal to [6] base62 characters of CRC-32 output. *)

(** {1 Prefixes} *)

val validate_prefix : string -> (string, [ `Invalid_prefix ]) result
(** Accepts a non-empty prefix of at most 32 lowercase ASCII letters and
    underscores. The default prefix ends with an underscore but a custom prefix
    does not have to. *)

(** {1 Errors} *)

type error =
  [ `Invalid_prefix
  | `Token_too_long
  | `Invalid_length
  | `Invalid_characters
  | `Bad_checksum ]

val pp_error : Format.formatter -> error -> unit
val error_to_string : error -> string

(** {1 Redacted plain text} *)

module Plain : sig
  type t
  (** A complete token string. The only way to obtain the string is
      {!val:reveal}. *)

  val equal : t -> t -> bool
  (** Constant-time equality for equal-length values. *)

  val reveal : t -> string
  (** Explicitly exposes the secret. Call this only at issuance and in the one
      response that carries a newly created token. *)

  val pp : Format.formatter -> t -> unit
  (** Always prints ["<REDACTED>"]. *)

  val show : t -> string
  (** Always returns ["<REDACTED>"]. *)
end

(** {1 Tokens} *)

type t
(** A parsed token: prefix, public lookup id, secret digest, and checksum. The
    secret itself is retained only inside the redacted {!Plain.t}. *)

val generate : ?prefix:string -> unit -> t
(** Generates a fresh token from [Mirage_crypto_rng] by rejection sampling.
    Raises [Invalid_argument] when [?prefix] does not satisfy
    {!val:validate_prefix}. *)

val parse : ?prefix:string -> string -> (t, error) result
(** Validates the prefix, length, base62 characters, and CRC-32 checksum. It
    does not touch the database. *)

val prefix : t -> string

val lookup_id : t -> string
(** The public handle, safe to log and show in lists. *)

val hash : t -> string
(** Lowercase 64-character hex SHA-256 digest of the secret. This is the value
    stored in [personal_access_tokens.token_hash]. *)

val checksum : t -> string
val plain : t -> Plain.t
val equal : t -> t -> bool

val pp : Format.formatter -> t -> unit
(** Always prints ["<REDACTED>"]. *)

val show : t -> string
(** Always returns ["<REDACTED>"]. *)
