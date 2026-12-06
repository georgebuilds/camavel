(** Live database catalog introspection, fresh-vs-incremental drift checking,
    and PostgreSQL 16 vs. SQLite 3 structural schema parity verification. *)

(** {1 Types and operations} *)

type sort_dir = Asc | Desc
type fk_action = No_action | Restrict | Cascade | Set_null | Set_default

type column_snapshot = {
  name : string;
  physical_type : string;
  nullable : bool;
  pk_ordinal : int option;
  default_expr : string option;
}

type index_snapshot = {
  name : string;
  columns : (string * sort_dir) list;
  is_unique : bool;
  is_primary : bool;
  is_partial : bool;
  definition : string;
}

type fk_snapshot = {
  name : string;
  from_columns : string list;
  ref_table : string;
  to_columns : string list;
  on_delete : fk_action;
  on_update : fk_action;
}

type check_snapshot = { name : string; expression : string }

type table_snapshot = {
  name : string;
  columns : column_snapshot list;
  indexes : index_snapshot list;
  foreign_keys : fk_snapshot list;
  checks : check_snapshot list;
}

type catalog_snapshot = {
  dialect : Camavel_db.Dialect.t;
  tables : table_snapshot list;
}

type object_kind =
  | Table
  | Column
  | Primary_key
  | Unique_constraint
  | Index
  | Foreign_key
  | Check_constraint

type diff_item = {
  object_kind : object_kind;
  table_name : string;
  object_name : string;
  detail : string;
}

type parity_report = {
  checked : bool;
  matches : bool;
  postgres_logical_fingerprint : string option;
  sqlite_logical_fingerprint : string option;
  diffs : diff_item list;
}

type report = {
  dialect : Camavel_db.Dialect.t;
  matches : bool;
  live_matches : bool;
  live_fingerprint : string;
  expected_fingerprint : string;
  diffs : diff_item list;
  dialect_parity : parity_report;
}

val inspect_catalog :
  sw:Eio.Switch.t ->
  env:Caqti_eio.stdenv ->
  database_url:Uri.t ->
  ?target_schema:string ->
  unit ->
  (catalog_snapshot, Runner.error) result

val catalog_fingerprint : catalog_snapshot -> string

val diff_catalogs :
  live:catalog_snapshot -> expected:catalog_snapshot -> diff_item list

val compare_dialect_parity :
  postgres:catalog_snapshot -> sqlite:catalog_snapshot -> parity_report
(** Projects physical PostgreSQL 16 and SQLite 3 catalog snapshots into the
    portable logical schema (tables, column names, logical type families,
    nullability, primary keys, unique column tuples, secondary indexes, and
    foreign key actions) and returns structural parity diffs plus fingerprints.
*)

val check :
  sw:Eio.Switch.t ->
  env:Caqti_eio.stdenv ->
  database_url:Uri.t ->
  ?postgres_parity_url:Uri.t ->
  ?check_parity:bool ->
  config:Runner.config ->
  unit ->
  (report, Runner.error) result
(** Verifies SHA-256 ledger integrity, compares the live database catalog
    against a freshly migrated disposable reference target for all applied
    versions, and (unless [~check_parity:false]) verifies structural parity
    against the sibling dialect (automatically using a temporary SQLite 3 file
    when [database_url] is PostgreSQL 16, or [?postgres_parity_url] when
    [database_url] is SQLite 3). *)

val report_data_to_yojson : report -> Yojson.Safe.t
