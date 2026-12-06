type dialect =
  | Postgres
  | Sqlite

type migration_state =
  | Applied
  | Failed_nontx

type tx_mode =
  | Transactional
  | Non_transactional

type migration_file = {
  version : string;
  name : string;
  path : string;
  dialect_override : dialect option;
  tx_mode : tx_mode;
  sql : string;
  checksum_sha256 : string;
}

type ledger_row = {
  version : string;
  name : string;
  checksum_sha256 : string;
  state : migration_state;
  applied_at : string;
}

type entry_status =
  | Applied
  | Pending
  | Failed_nontx
  | Checksum_mismatch of { recorded : string; current : string }
  | Missing_file

type status_entry = {
  version : string;
  name : string;
  status : entry_status;
  tx_mode : tx_mode option;
  applied_at : string option;
  checksum_sha256 : string;
}

type drift_object_kind =
  | Table
  | Column
  | Index
  | Foreign_key
  | Check_constraint

type drift_diff = {
  object_kind : drift_object_kind;
  table_name : string;
  object_name : string;
  detail : string;
}

type drift_report = {
  dialect : dialect;
  matches : bool;
  live_fingerprint : string;
  expected_fingerprint : string;
  diffs : drift_diff list;
}

type apply_summary = {
  dialect : dialect;
  applied_versions : string list;
  already_applied_count : int;
  elapsed_ms : int;
}

type error =
  | Lock_timeout of { lock_key : int64; timeout_ms : int }
  | Checksum_mismatch of {
      version : string;
      name : string;
      expected : string;
      actual : string;
    }
  | Blocked_by_failed_nontx of {
      version : string;
      name : string;
      applied_at : string;
    }
  | Invalid_migration_dir of string
  | Sql_execution_failed of {
      version : string;
      name : string;
      statement_index : int;
      tx_mode : tx_mode;
      message : string;
    }
  | Connection_failed of string

type config = {
  migrations_dir : string;
  lock_timeout_ms : int;
  advisory_lock_key : int64 option;
}

val default_config : config

val dialect_of_database_url : Uri.t -> (dialect, error) result
val dialect_to_string : dialect -> string
val normalize_and_checksum : string -> string
val derive_advisory_lock_key : database_name:string -> int64
val split_sql_statements : string -> string list

val discover :
  dialect:dialect ->
  migrations_dir:string ->
  (migration_file list, error) result

val status :
  sw:Eio.Switch.t ->
  env:Caqti_eio.stdenv ->
  database_url:Uri.t ->
  config:config ->
  (status_entry list, error) result

val pretend :
  dialect:dialect ->
  migrations_dir:string ->
  ((migration_file * string list) list, error) result

val up :
  sw:Eio.Switch.t ->
  env:Caqti_eio.stdenv ->
  database_url:Uri.t ->
  config:config ->
  (apply_summary, error) result

val up_migrations :
  sw:Eio.Switch.t ->
  env:Caqti_eio.stdenv ->
  database_url:Uri.t ->
  config:config ->
  migrations:migration_file list ->
  (apply_summary, error) result

val resolve_failed_nontx :
  sw:Eio.Switch.t ->
  env:Caqti_eio.stdenv ->
  database_url:Uri.t ->
  config:config ->
  version:string ->
  action:[ `Mark_applied | `Delete_record ] ->
  (unit, error) result

val check_drift :
  sw:Eio.Switch.t ->
  env:Caqti_eio.stdenv ->
  database_url:Uri.t ->
  config:config ->
  (drift_report, error) result

val check_drift_with_migrations :
  sw:Eio.Switch.t ->
  env:Caqti_eio.stdenv ->
  database_url:Uri.t ->
  config:config ->
  migrations:migration_file list ->
  (drift_report, error) result

val inspect_catalog_fingerprint :
  sw:Eio.Switch.t ->
  env:Caqti_eio.stdenv ->
  database_url:Uri.t ->
  (string, error) result

val exit_code_of_error : error -> int
val error_to_string : error -> string
val status_to_yojson : dialect:dialect -> status_entry list -> Yojson.Safe.t
val apply_summary_to_yojson : apply_summary -> Yojson.Safe.t
val drift_report_to_yojson : drift_report -> Yojson.Safe.t
