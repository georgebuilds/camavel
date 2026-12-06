(** Persistent [schema_migrations] ledger operations across PostgreSQL 16 and
    SQLite 3. *)

(** {1 Types and operations} *)

type state = Applied | Failed_nontx

type row = {
  version : string;
  name : string;
  checksum_sha256 : string;
  state : state;
  execution_ms : int;
  applied_at : string;
}

val state_to_string : state -> string
val bootstrap_sql : Camavel_db.Dialect.t -> string

val exists :
  dialect:Camavel_db.Dialect.t -> Caqti_eio.connection -> (bool, string) result

val ensure_table :
  dialect:Camavel_db.Dialect.t -> Caqti_eio.connection -> (unit, string) result

val list_rows :
  dialect:Camavel_db.Dialect.t ->
  Caqti_eio.connection ->
  (row list, string) result
(** Reads all rows ordered by [length(version) ASC, version ASC], formatting
    PostgreSQL [applied_at] as UTC ISO-8601 [YYYY-MM-DDTHH:MM:SS.sssZ]. *)

val insert_row :
  Caqti_eio.connection ->
  version:string ->
  name:string ->
  checksum_sha256:string ->
  state:state ->
  execution_ms:int ->
  (unit, string) result

val mark_applied :
  dialect:Camavel_db.Dialect.t ->
  Caqti_eio.connection ->
  version:string ->
  execution_ms:int ->
  (unit, string) result

val delete_failed_nontx :
  Caqti_eio.connection -> version:string -> (unit, string) result
