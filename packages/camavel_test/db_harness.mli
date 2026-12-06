type pg_isolation = Disposable_schema | Disposable_database

val apply_migrations_dir :
  sw:Eio.Switch.t ->
  stdenv:Eio_unix.Stdenv.base ->
  migrations_dir:string ->
  uri:Uri.t ->
  unit
(** Deterministic SQL migration loader applying ordered [NNNN_*.sql] files (and
    matching [.sqlite.sql] / [.postgres.sql] dialect overrides). *)

val with_sqlite_pool :
  ?max_size:int ->
  ?migrations_dir:string ->
  (Camavel_db.Pool.t -> Uri.t -> 'a) ->
  'a
(** Creates a fresh temporary [.sqlite3] file in
    [Filename.get_temp_dir_name ()], applies [migrations_dir] when provided,
    yields the pool and URI, drains on exit, and removes [.sqlite3], [-wal], and
    [-shm] files inside [Fun.protect]. *)

val with_postgres_pool :
  ?admin_url:string ->
  ?isolation:pg_isolation ->
  ?max_size:int ->
  ?migrations_dir:string ->
  (Camavel_db.Pool.t -> Uri.t -> 'a) ->
  'a
(** Creates an isolated PostgreSQL 16 schema (or database when
    [isolation = Disposable_database]), runs [migrations_dir], yields the pool
    and URI, asserts zero [idle in transaction] sessions on teardown, and drops
    the schema or database cleanly inside [Fun.protect]. Reads
    [CAMAVEL_TEST_PG_URL] (falling back to
    [postgresql://postgres:postgres@127.0.0.1:5432/postgres]). *)

val dual_dialect_cases :
  ?migrations_dir:string ->
  string ->
  (Camavel_db.Dialect.t -> Camavel_db.Pool.t -> unit) ->
  unit Alcotest.test_case list
(** Produces paired ["<name> [sqlite]"] and ["<name> [postgres]"] Alcotest cases
    running the same assertion function against both engines. *)
