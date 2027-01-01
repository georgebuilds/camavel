(** Pure-OCaml RFC 6238 TOTP (time-based one-time passwords), RFC 4648 Base32
    secret handling, [otpauth://] URI formatting, and SHA-256 hashed one-time
    recovery codes with constant-time verification. *)

(** {1 Types and configuration} *)

type algorithm = Sha1 | Sha256 | Sha512

type config = {
  algorithm : algorithm;
  digits : int;  (** Number of OTP digits; valid range [6..8], default [6]. *)
  period_s : int;
      (** Time-step duration in seconds; valid range [1..3600], default [30]. *)
  window : int;
      (** Allowed step drift in each direction (for example [1] accepts
          [-1, 0, +1] steps); valid range [0..10], default [1]. *)
}

val default_config : config
(** [{ algorithm = Sha1; digits = 6; period_s = 30; window = 1 }]. Applications
    that store only a secret rely on these values when they verify a code. *)

val legacy_config : config
(** The configuration of a stored secret that does not record one: SHA-1, 6
    digits, 30 seconds, and a window of 1. These values are permanent and do not
    follow {!default_config}. *)

val algorithm_to_string : algorithm -> string
(** Returns ["SHA1"], ["SHA256"], or ["SHA512"]. *)

(** {1 Base32 encoding and decoding} *)

val base32_encode : string -> string
(** Encodes raw bytes as uppercase unpadded RFC 4648 Base32. *)

val base32_decode : string -> (string, [ `Invalid_base32 ]) result
(** Decodes RFC 4648 Base32 (case-insensitive, with optional canonical ['=']
    padding), rejecting invalid characters, invalid lengths, and non-zero
    trailing padding bits. *)

(** {1 TOTP shared secrets} *)

type secret
(** Opaque TOTP shared secret; always redacted by {!pp_secret}. *)

val default_secret_bytes : int
(** Equal to [20] (160 bits, RFC 4226 / RFC 6238 recommended HMAC-SHA1 key
    length). *)

val generate_secret : ?bytes_len:int -> unit -> secret
(** Generates [bytes_len] CSPRNG bytes (default [20]; valid range [16..64]).
    Raises [Invalid_argument] when [bytes_len] is out of range. *)

val secret_of_raw_bytes : string -> (secret, [ `Empty ]) result
(** Wraps existing raw secret bytes, rejecting empty input. *)

val secret_to_raw_bytes : secret -> string
(** Exposes raw secret bytes for cryptographic interoperability. *)

val secret_of_base32 : string -> (secret, [ `Empty | `Invalid_base32 ]) result
(** Strips ASCII spaces and hyphens, then decodes an RFC 4648 Base32 secret. *)

val secret_to_base32 : secret -> string
(** Encodes [secret] as canonical uppercase unpadded RFC 4648 Base32 for manual
    setup keys or encrypted storage via {!Camavel.Crypto.Field_aead}. *)

val secret_equal : secret -> secret -> bool
(** Constant-time equality over SHA-256 digests using [Eqaf.equal]. *)

val pp_secret : Format.formatter -> secret -> unit
(** Always prints ["<REDACTED>"]. *)

(** {1 RFC 6238 TOTP generation and verification} *)

val step_of_ptime : ?period_s:int -> Ptime.t -> int64
(** Computes the floor time-step counter [floor(unix_seconds / period_s)]
    without floating-point rounding. Raises [Invalid_argument] if
    [period_s <= 0]. *)

val generate_for_step :
  ?config:config -> secret:secret -> step:int64 -> unit -> string
(** Generates a zero-padded [config.digits]-digit HOTP/TOTP code for [step]. *)

val generate : ?config:config -> secret:secret -> now:Ptime.t -> unit -> string
(** Generates the current zero-padded TOTP code for [now]. *)

val verify_at_step :
  ?config:config ->
  ?last_used_step:int64 ->
  secret:secret ->
  now:Ptime.t ->
  string ->
  int64 option
(** Verifies [code] (ignoring ASCII spaces and hyphens) across
    [[current_step - window .. current_step + window]] without short-circuiting,
    comparing every candidate with [Eqaf.equal]. When [last_used_step] is
    provided, rejects any matching step [<= last_used_step] to prevent same-step
    replay. Returns [Some matched_step] on success or [None] otherwise. In the
    rare case that [code] matches several steps in the window, this is the
    latest one, so storing it as the last used step rejects [code] for all of
    them, and also every other code of an earlier step. The same digits can
    match again in a later step outside this window.

    Store the step with one atomic update that accepts a user without a stored
    step ([NULL] in SQL) as well as a lower one, and sign the user in only when
    it changed a row. *)

val verify : ?config:config -> secret:secret -> now:Ptime.t -> string -> bool
(** Equivalent to [Option.is_some (verify_at_step ?config ~secret ~now code)].
*)

val otpauth_uri :
  ?config:config ->
  issuer:string ->
  account:string ->
  secret:secret ->
  unit ->
  string
(** Formats a percent-encoded
    [otpauth://totp/<issuer>:<account>?secret=...&issuer=...&algorithm=...&digits=...&period=...]
    provisioning URI. Raises [Invalid_argument] if [issuer] or [account] is
    empty, contains control characters, or if [issuer] contains [':']. *)

(** {1 Enrolments} *)

(** A secret together with the algorithm, digits, and period that the user's
    authenticator app uses. Store this instead of the secret alone, so that
    sign-in does not depend on a default. *)
module Enrolment : sig
  type t

  type storage_error =
    [ `Malformed  (** Not a secret and not a recorded enrolment. *)
    | `Unknown_version  (** Written by a later format, such as [v2:...]. *)
    | `Unsupported_algorithm  (** Not [SHA1], [SHA256], or [SHA512]. *)
    | `Out_of_range  (** The digits or period are outside {!config} limits. *)
    ]

  val create :
    ?algorithm:algorithm -> ?digits:int -> ?period_s:int -> secret -> t
  (** Uses the values of {!default_config} for omitted arguments, so the default
      algorithm is SHA-1. Some authenticator apps ignore any other algorithm and
      show codes that fail, so use {!confirm} when you offer one. Raises
      [Invalid_argument] when [digits] or [period_s] is out of range. *)

  val secret : t -> secret
  val algorithm : t -> algorithm
  val digits : t -> int
  val period_s : t -> int

  val to_storage : t -> string
  (** Returns [v1:<algorithm>:<digits>:<period>:<Base32 secret>], for example
      [v1:SHA1:6:30:JBSWY3DPEHPK3PXP]. The value contains the secret, so encrypt
      it with {!Camavel.Crypto.Field_aead} before you store it. *)

  val of_storage : string -> (t, storage_error) result
  (** Reads a value from {!to_storage}. A Base32 secret alone, as stored by
      earlier applications, is read with {!legacy_config}. If your application
      used another algorithm, digits, or period for such secrets, read them with
      [Totp.secret_of_base32] and {!create} instead, because this function
      cannot detect it. Errors do not contain any part of the stored value.

      [Ok] does not mean that the secret is strong. Like
      [Totp.secret_of_base32], this accepts short secrets, so that existing
      users can still sign in. Use [Totp.generate_secret] for new ones. *)

  val storage_error_to_string : storage_error -> string
  val pp_storage_error : Format.formatter -> storage_error -> unit

  val pp : Format.formatter -> t -> unit
  (** Prints the algorithm, digits, and period, and does not print the secret.
  *)

  val otpauth_uri : issuer:string -> account:string -> t -> string
  (** The provisioning URI for this enrolment. See [Totp.otpauth_uri]. *)

  val confirm : ?window:int -> now:Ptime.t -> t -> string -> (t * int64) option
  (** Checks the first code of a new enrolment, and returns the enrolment to
      store with the time step that the code used. Store that step as the last
      used step. {!verify_at_step} then refuses the code in every step of the
      window in which it was confirmed. The same digits can match again in a
      later step outside this window.

      When the offered algorithm is not SHA-1, the code is also checked with
      SHA-1. If only SHA-1 matches, the app ignored the offered algorithm, and
      the returned enrolment records SHA-1. The digits and period are not tried
      with other values. Store the returned enrolment and not the offered one. A
      code that matches both is refused, because it does not show which
      algorithm the app uses; ask for a later code.

      With the default window, two algorithms accept up to six different codes,
      compared with up to three for one algorithm. Limit the attempts for each
      user, also for sign-in codes.

      Use this only during enrolment. Use {!verify_at_step} for sign-in. *)

  val verify_at_step :
    ?window:int ->
    ?last_used_step:int64 ->
    now:Ptime.t ->
    t ->
    string ->
    int64 option
  (** Checks a sign-in code with the recorded algorithm only. [window] defaults
      to [1]. Otherwise the same as [Totp.verify_at_step]. *)
end

(** {1 SHA-256 hashed one-time recovery codes} *)

type recovery_code
(** Single-use plaintext recovery code; always redacted by {!pp_recovery_code}.
*)

type recovery_code_hash = private string
(** 64-character lowercase hex SHA-256 digest of a normalized recovery code. *)

val default_recovery_code_count : int
(** Equal to [8]. *)

val generate_recovery_codes :
  ?count:int -> unit -> (recovery_code * recovery_code_hash) list
(** Generates [count] (default [8]; valid range [1..32]) distinct 80-bit CSPRNG
    recovery codes formatted as ["XXXX-XXXX-XXXX-XXXX"] paired with their
    SHA-256 digests for database storage. Raises [Invalid_argument] if [count]
    is out of range. *)

val expose_recovery_code : recovery_code -> string
(** Returns the formatted recovery code string to display once to the user. *)

val pp_recovery_code : Format.formatter -> recovery_code -> unit
(** Always prints ["<REDACTED>"]. *)

val hash_recovery_code : string -> recovery_code_hash
(** Normalizes [code] (trims whitespace, removes spaces and hyphens, uppercases
    ASCII) and returns its 64-character lowercase hex SHA-256 digest. *)

val recovery_code_hash_to_string : recovery_code_hash -> string

val recovery_code_hash_of_string :
  string -> (recovery_code_hash, [ `Invalid_hash ]) result
(** Validates a 64-character lowercase hex SHA-256 digest loaded from storage.
*)

val verify_recovery_code :
  stored_hashes:recovery_code_hash list -> string -> bool
(** Compares the SHA-256 digest of [code] against every digest in
    [stored_hashes] using [Eqaf.equal] without short-circuiting. *)

val consume_recovery_code :
  stored_hashes:recovery_code_hash list ->
  string ->
  [ `Matched of recovery_code_hash list | `Invalid ]
(** Verifies [code] against every digest in [stored_hashes] using [Eqaf.equal]
    without short-circuiting. On a match, returns [`Matched remaining_hashes]
    with the consumed digest removed so callers can persist the remaining set
    atomically. *)
