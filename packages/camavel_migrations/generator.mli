(** Deterministic scaffolding for [camavel make:migration]. *)

(** {1 Types and operations} *)

type numbering = Utc_timestamp | Sequential

type options = {
  migrations_dir : string;
  name : string;
  tx_mode : Splitter.tx_mode;
  numbering : numbering;
  sqlite_override : bool;
  postgres_override : bool;
  now : Ptime.t option;
}

type generated = {
  version : string;
  slug : string;
  tx_mode : Splitter.tx_mode;
  created_files : string list;
}

val normalize_slug : string -> (string, string) result
(** Normalizes CamelCase, kebab-case, or snake_case input to lowercase
    [snake_case] matching [^[a-z][a-z0-9_]*$]. *)

val create : options -> (generated, string) result
(** Scaffolds [<version>_<slug>.sql] (plus optional [.sqlite.sql] /
    [.postgres.sql] override files). In [Utc_timestamp] mode, formats
    [YYYYMMDDHHMMSS] in UTC and increments by 1 second if that version prefix
    already exists in [migrations_dir]. In [Sequential] mode, emits the next
    4-digit zero-padded version ([0001..9999]) after the highest existing
    4-digit file. Does not overwrite an existing file. *)

val generated_data_to_yojson : generated -> Yojson.Safe.t
