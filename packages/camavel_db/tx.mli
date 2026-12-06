type t

val dialect : t -> Dialect.t
val id : t -> int64

type isolation = [ `Read_committed | `Repeatable_read | `Serializable ]
type sqlite_mode = [ `Deferred | `Immediate ]

val transaction :
  ?isolation:isolation ->
  ?sqlite_mode:sqlite_mode ->
  Pool.t ->
  (t -> ('a, 'e) result) ->
  ('a, 'e) result
(** Defaults [sqlite_mode] to [`Immediate] so SQLite 3 write transactions
    acquire the reserved write lock at [BEGIN IMMEDIATE] and respect
    [busy_timeout = 5000] instead of failing mid-transaction with lock-upgrade
    conflicts. *)

val savepoint : t -> (t -> ('a, 'e) result) -> ('a, 'e) result

val on_unique :
  ?sqlite_columns:string list ->
  constraint_:string ->
  (unit -> 'e) ->
  (unit -> ('a, 'e) result) ->
  ('a, 'e) result
(** Catches [Error.Db_error] matching [constraint_] on PostgreSQL
    ([`Unique_violation]) or [sqlite_columns] on SQLite 3 and returns
    [Error (on_conflict ())]. When subsequent SQL statements follow a handled
    conflict inside a PostgreSQL transaction, wrap the tentative write in
    [savepoint] or call [savepoint_on_unique]. *)

val savepoint_on_unique :
  t ->
  ?sqlite_columns:string list ->
  constraint_:string ->
  (unit -> 'e) ->
  (t -> ('a, 'e) result) ->
  ('a, 'e) result

val matches_unique :
  ?sqlite_columns:string list ->
  constraint_:string ->
  cause:Caqti_error.cause option ->
  Caqti_error.t ->
  bool

(**/**)

module Internal : sig
  val run_call :
    ?emit_observer:bool ->
    t ->
    op:string ->
    ?name:string ->
    ((module Caqti_eio.CONNECTION) -> ('a, [< Caqti_error.t ]) result) ->
    'a
end
