type col_type =
  | Uuid
  | Text
  | Bigint
  | Int32
  | Bool
  | Timestamptz
  | Jsonb
  | Bigserial

type on_delete =
  | Restrict
  | Cascade
  | Set_null

type col_constraint =
  | Primary_key
  | Not_null
  | Unique
  | Default_int of int
  | Default_text of string
  | Default_now
  | Default_raw of { postgres : string; sqlite : string }
  | Check of { name : string; postgres_expr : string; sqlite_expr : string }
  | References of { table : string; column : string; on_delete : on_delete }

type column_def = {
  col_name : string;
  col_type : col_type;
  constraints : col_constraint list;
}

type table_constraint =
  | Unique_cols of { name : string; columns : string list }
  | Table_check of { name : string; postgres_expr : string; sqlite_expr : string }

type index_order =
  | Asc
  | Desc

type op =
  | Create_table of {
      table : string;
      columns : column_def list;
      table_constraints : table_constraint list;
    }
  | Add_column of { table : string; column : column_def }
  | Create_index of {
      name : string;
      table : string;
      columns : (string * index_order) list;
      unique : bool;
      concurrently : bool;
    }
  | Drop_index of { name : string; concurrently : bool }
  | Raw_sql of { postgres : string; sqlite : string }

type migration = {
  version : string;
  name : string;
  tx_mode : Migrations.tx_mode;
  ops : op list;
}

val col : ?constraints:col_constraint list -> string -> col_type -> column_def

val create_table :
  ?table_constraints:table_constraint list ->
  string ->
  column_def list ->
  op

val add_column : table:string -> column_def -> op

val create_index :
  ?unique:bool ->
  ?concurrently:bool ->
  name:string ->
  table:string ->
  (string * index_order) list ->
  op

val drop_index : ?concurrently:bool -> string -> op

val raw_sql : postgres:string -> sqlite:string -> op

val render : dialect:Migrations.dialect -> migration -> string

val to_migration_file :
  dialect:Migrations.dialect -> migration -> Migrations.migration_file

val m0004_add_post_subtitle_and_attachment_ref : migration
val starter_migrations : migration list
