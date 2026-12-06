(** Live SQL query verifier inspecting registered Caqti queries against
    PostgreSQL 16 and SQLite 3 schemas without PPX syntax extensions. *)

(** {1 Types and operations} *)

type issue_kind =
  | Prepare_failed
  | Param_count_mismatch
  | Column_count_mismatch
  | Param_type_mismatch
  | Column_type_mismatch
  | Sqlite_prepare_failed

type check_issue = {
  kind : issue_kind;
  position : int option;
  expected : string;
  actual : string;
  message : string;
}

type query_check_result = {
  name : string;
  module_path : string;
  dialects : Query_registry.dialect_scope;
  passed : bool;
  param_count : int;
  column_count : int;
  issues : check_issue list;
}

type report = {
  passed : bool;
  checked_count : int;
  skipped_count : int;
  failed_count : int;
  sqlite_checked_count : int;
  results : query_check_result list;
}

val run :
  database_url:Uri.t ->
  ?sqlite_url:Uri.t ->
  entries:Query_registry.entry list ->
  unit ->
  (report, string) result

val issue_kind_to_string : issue_kind -> string
val report_data_to_yojson : report -> Yojson.Safe.t
val report_to_yojson : report -> Yojson.Safe.t
