(** Validated, redacted database connection URL parser supporting SQLite 3 and
    PostgreSQL 16 schemes without leaking credentials in logs. *)

(** {1 Types and operations} *)

type t
type malformed_uri_detail = { redacted_input : string; reason : string }
type unsupported_scheme_detail = { scheme : string; redacted_input : string }
type redacted_input_detail = { redacted_input : string }

type error =
  [ `Empty
  | `Malformed_uri of malformed_uri_detail
  | `Unsupported_scheme of unsupported_scheme_detail
  | `Missing_postgres_host of redacted_input_detail
  | `Missing_sqlite_target of redacted_input_detail ]

val parse : string -> (t, error) result
(** Accepts ["postgresql://..."] and ["postgres://..."] ([Dialect.Postgres]),
    plus ["sqlite3://..."], ["sqlite://..."], ["sqlite3::memory:"], and
    ["sqlite::memory:"] ([Dialect.Sqlite]). *)

val dialect : t -> Dialect.t

val expose_uri_for_driver : t -> Uri.t
(** Returns the Caqti-compatible [Uri.t] (normalizing ["sqlite:"] to
    ["sqlite3:"]). Reserved for [Camavel_db.Pool] and [Camavel_migrations]. *)

val redact_raw : string -> string
(** Replaces URI userinfo passwords (["scheme://user:<REDACTED>@host"]) and
    query values for case-insensitive keys ["password"], ["pass"], ["pwd"],
    ["sslpassword"], ["secret"], ["token"], and ["api_key"] with ["<REDACTED>"],
    falling back to raw authority scrubbing on broken URIs. *)

val to_redacted_string : t -> string

val non_secret_fingerprint_input : t -> string
(** Deterministic string containing normalized dialect, host, port, path, and
    non-secret query parameters while omitting username and password. *)

val equal : t -> t -> bool

val pp : Format.formatter -> t -> unit
(** Prints [to_redacted_string t]. *)

val pp_error : Format.formatter -> error -> unit
val error_to_string : error -> string
