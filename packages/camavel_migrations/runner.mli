(** Migration file discovery, lock coordination, execution, status, pretend, and
    non-transactional operator recovery. *)

(** {1 API} *)

val pg_advisory_lock_class_id : int32
(** Registered two-key PostgreSQL advisory lock class ID for Camavel_migrations.
    Equal to [1819436652l]. Paired with [hashtext(schema_name)] as key 2. *)

type migration_file = {
  version : string;
  name : string;
  path : string;
  dialect_override : Camavel_db.Dialect.t option;
  tx_mode : Splitter.tx_mode;
  sql : string;
  checksum_sha256 : string;
}

type applied_item = {
  version : string;
  name : string;
  tx_mode : Splitter.tx_mode;
  execution_ms : int;
  checksum_sha256 : string;
}

type apply_summary = {
  dialect : Camavel_db.Dialect.t;
  applied : applied_item list;
  already_applied_count : int;
  elapsed_ms : int;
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
  path : string option;
  dialect_override : Camavel_db.Dialect.t option;
  status : entry_status;
  tx_mode : Splitter.tx_mode option;
  execution_ms : int option;
  applied_at : string option;
  checksum_sha256 : string;
}

type resolution_action = Mark_applied | Delete_record

type error =
  | Invalid_database_url of string
  | Invalid_migration_dir of string
  | Connection_failed of string
  | Lock_timeout of {
      dialect : Camavel_db.Dialect.t;
      class_id : int32 option;
      obj_id : int32 option;
      schema : string option;
      timeout_ms : int;
    }
  | Checksum_mismatch of {
      version : string;
      name : string;
      expected : string;
      actual : string;
    }
  | Missing_applied_file of {
      version : string;
      name : string;
      recorded_checksum : string;
    }
  | Blocked_by_failed_nontx of {
      version : string;
      name : string;
      applied_at : string;
      recovery_commands : string list;
    }
  | Sql_execution_failed of {
      version : string;
      name : string;
      statement_index : int;
      tx_mode : Splitter.tx_mode;
      state_recorded : Ledger.state option;
      recovery_commands : string list;
      message : string;
    }
  | Resolution_failed of { version : string; message : string }

type config = {
  migrations_dir : string;
  lock_timeout_ms : int;
  target_schema : string option;
  advisory_lock_obj_id : int32 option;
}

val default_config : config
(** [{ migrations_dir = "database/migrations"; lock_timeout_ms = 15_000;
     target_schema = None; advisory_lock_obj_id = None }] *)

val dialect_of_uri : Uri.t -> (Camavel_db.Dialect.t, error) result
val redact_uri : Uri.t -> string
val recovery_commands_for : version:string -> string list

val discover :
  dialect:Camavel_db.Dialect.t ->
  migrations_dir:string ->
  (migration_file list, error) result

val pretend :
  dialect:Camavel_db.Dialect.t ->
  migrations_dir:string ->
  ((migration_file * string list) list, error) result

val status :
  sw:Eio.Switch.t ->
  env:Caqti_eio.stdenv ->
  database_url:Uri.t ->
  config:config ->
  (Camavel_db.Dialect.t * status_entry list, error) result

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
  action:resolution_action ->
  (Camavel_db.Dialect.t, error) result

val error_code : error -> string
val error_to_string : error -> string
val error_details_to_yojson : error -> Yojson.Safe.t option
val apply_summary_data_to_yojson : apply_summary -> Yojson.Safe.t

val status_data_to_yojson :
  dialect:Camavel_db.Dialect.t -> status_entry list -> Yojson.Safe.t

val pretend_data_to_yojson :
  dialect:Camavel_db.Dialect.t ->
  (migration_file * string list) list ->
  Yojson.Safe.t
