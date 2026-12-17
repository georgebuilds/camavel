(** Dual-dialect SQLite 3 and PostgreSQL 16 test database harnesses with
    disposable schemas, disposable databases, and migration helpers. *)

(** {1 Types and operations} *)

type pg_isolation = Disposable_schema | Disposable_database

val apply_migrations_dir :
  sw:Eio.Switch.t ->
  stdenv:Eio_unix.Stdenv.base ->
  migrations_dir:string ->
  uri:Uri.t ->
  unit
(** Deterministic SQL migration loader applying ordered [NNNN_*.sql] files (and
    matching [.sqlite.sql] / [.postgres.sql] dialect overrides). *)

val sqlite_version : unit -> string
(** Human-readable version of the linked SQLite library, matching
    {!Camavel_db.Pool.sqlite_version}. *)

val sqlite_supports_returning : unit -> bool
(** [true] when the linked SQLite library is at least
    {!Camavel_db.Pool.sqlite_minimum_version}. *)

val skip_unless_sqlite_returning : unit -> unit
(** Calls [Alcotest.skip ()] with a clear diagnostic when the linked SQLite
    library is older than {!Camavel_db.Pool.sqlite_minimum_version} and lacks
    [RETURNING]. *)

val with_sqlite_pool :
  ?max_size:int ->
  ?migrations_dir:string ->
  (Camavel_db.Pool.t -> Uri.t -> 'a) ->
  'a
(** Skips via {!skip_unless_sqlite_returning} on unsupported SQLite, then
    creates a fresh temporary [.sqlite3] file in
    [Filename.get_temp_dir_name ()], applies [migrations_dir] when provided,
    yields the pool and URI, drains on exit, and removes [.sqlite3], [-wal], and
    [-shm] files inside [Fun.protect]. *)

val postgres_available : ?admin_url:string -> unit -> bool
(** Returns [true] when a PostgreSQL server responds to [SELECT 1] at
    [admin_url] (or the configured test PostgreSQL URL). *)

val skip_unless_postgres : ?admin_url:string -> unit -> unit
(** Calls [Alcotest.skip ()] when no PostgreSQL test environment variable
    ([CAMAVEL_TEST_PG_URL], [TEST_PG_ADMIN_URL], [TEST_DATABASE_URL], or
    [DATABASE_URL] with a [postgres] scheme) is set and the default local
    PostgreSQL server is unreachable. Never skips when a PostgreSQL environment
    variable is configured so CI PostgreSQL suites fail loudly on errors. *)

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
    [CAMAVEL_TEST_PG_URL] / [TEST_DATABASE_URL] / [DATABASE_URL] (falling back
    to [postgresql://postgres:postgres@127.0.0.1:5432/postgres]). *)

val dual_dialect_cases :
  ?migrations_dir:string ->
  string ->
  (Camavel_db.Dialect.t -> Camavel_db.Pool.t -> unit) ->
  unit Alcotest.test_case list
(** Produces paired ["<name> [sqlite]"] and ["<name> [postgres]"] Alcotest cases
    running the same assertion function against both engines. *)
