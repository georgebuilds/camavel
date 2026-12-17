(** Bounded, cancellation-safe Eio database connection pool with SQLite 3 WAL
    pragma initialization and PostgreSQL 16 support. *)

(** {1 Types and operations} *)

type config = {
  uri : Uri.t;
  max_size : int;
  acquire_timeout_s : float;
  rollback_timeout_s : float;
  disconnect_timeout_s : float;
  statement_timeout_ms : int option;
  sqlite_busy_timeout_ms : int;
  application_name : string;
  dev_nested_check : bool;
}

val default_config :
  ?max_size:int ->
  ?acquire_timeout_s:float ->
  ?rollback_timeout_s:float ->
  ?disconnect_timeout_s:float ->
  ?statement_timeout_ms:int ->
  ?sqlite_busy_timeout_ms:int ->
  ?dev_nested_check:bool ->
  ?application_name:string ->
  Uri.t ->
  config

type stats = {
  dialect : Dialect.t;
  max_size : int;
  in_use : int;
  idle : int;
  poisoned_total : int;
  active_txs : int;
}

type t

val with_pool :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  stdenv:Eio_unix.Stdenv.base ->
  config:config ->
  (t -> 'a) ->
  'a
(** Opens a pool and runs [f] with it. For SQLite pools, raises
    [Camavel_db.Error.Sqlite_version_too_old] before connecting when the linked
    SQLite library is older than {!sqlite_minimum_version}. *)

val sqlite_minimum_version : string
(** Minimum supported linked SQLite library version, ["3.35.0"]. *)

val sqlite_version : unit -> string
(** Human-readable version of the linked SQLite library (for example
    ["3.45.1"]). *)

val sqlite_version_supported : unit -> bool
(** [true] when the linked SQLite library is at least {!sqlite_minimum_version}.
    Camavel queries require SQLite [RETURNING], introduced in SQLite 3.35.0. *)

val make_mock : dialect:Dialect.t -> ?max_size:int -> unit -> t
val dialect : t -> Dialect.t
val max_size : t -> int
val is_draining : t -> bool
val stats : t -> stats

val ping : ?timeout_s:float -> t -> (float, string) result
(** Readiness connectivity check (default [timeout_s = 1.0]): 1. Returns
    [Error "pool_draining"] immediately if [is_draining t] is [true]. 2.
    Acquires a pool slot and executes registered [SELECT 1] inside a single
    [Eio.Time.with_timeout] budget of [timeout_s] seconds (poisoning and
    discarding the checked-out connection if [SELECT 1] errors or times out). 3.
    Returns [Ok latency_ms] when [SELECT 1] yields [1], or [Error reason] on
    timeout, checkout exhaustion, or driver failure. *)

val ensure_registered : unit -> unit

val drain : t -> timeout_s:float -> unit
(** Marks the pool as draining so new checkouts raise [Error.Pool_draining],
    disconnects all currently idle connections, waits up to [timeout_s] for
    [in_use = 0], and disconnects returning handles. *)

val close : t -> unit

val with_connection : t -> (Caqti_eio.connection -> 'a) -> 'a
(** Infrastructure checkout for migration advisory locks and catalog checks.
    Enforces the [Nested_pool_checkout] fiber guard. *)

(**/**)

module Internal : sig
  val active_tx_key : int64 Eio.Fiber.key
  val check_nested_guard : t -> attempted_op:string -> unit
  val with_slot : t -> (Caqti_eio.connection -> bool ref -> 'a) -> 'a

  val with_timeout_slot :
    timeout_s:float ->
    t ->
    (Caqti_eio.connection -> bool ref -> 'a) ->
    ('a, string) result

  val clock : t -> float Eio.Time.clock_ty Eio.Resource.t
  val config : t -> config
  val incr_active_txs : t -> unit
  val decr_active_txs : t -> unit

  val exec_oneshot :
    Caqti_eio.connection ->
    string ->
    (unit, Caqti_error.call_or_retrieve) result

  val check_sqlite_version : int -> unit
end

module Admin : sig
  val pg_conninfo_of_uri : Uri.t -> string
  val pg_exec : conninfo:string -> string -> (unit, string) result
  val pg_query_int : conninfo:string -> string -> (int, string) result

  val pg_count_backends :
    conninfo:string -> application_name:string -> (int, string) result

  val pg_count_idle_in_tx :
    conninfo:string -> application_name:string -> (int, string) result

  val sqlite_exec_statements :
    file_path:string -> string list -> (unit, string) result

  val sqlite_file_path_of_uri : Uri.t -> string
end
