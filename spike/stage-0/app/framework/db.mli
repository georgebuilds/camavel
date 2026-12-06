type dialect =
  | Postgres
  | Sqlite

type pool_backend =
  | Wrapped_caqti
  | Owned_eio

type pool_config = {
  uri : Uri.t;
  max_size : int;
  acquire_timeout_s : float;
  rollback_timeout_s : float;
  disconnect_timeout_s : float;
  statement_timeout_ms : int option;
  sqlite_busy_timeout_ms : int;
  application_name : string;
  dev_nested_check : bool;
  backend : pool_backend;
}

val default_config :
  ?max_size:int ->
  ?backend:pool_backend ->
  ?dev_nested_check:bool ->
  ?application_name:string ->
  Uri.t ->
  pool_config

type pool_stats = {
  dialect : dialect;
  backend : pool_backend;
  max_size : int;
  in_use : int;
  idle : int;
  poisoned_total : int;
  active_txs : int;
}

exception Db_error of {
  caqti_error : Caqti_error.t;
  cause : Caqti_error.cause option;
  query_name : string option;
}
exception Tx_closed of { tx_id : int64; op : string }
exception Tx_concurrent_use of { tx_id : int64; op : string; active_op : string }
exception Nested_pool_checkout of { active_tx_id : int64; attempted_op : string }
exception Pool_acquire_timeout of { max_size : int; timeout_s : float }
exception Pool_draining
exception Uncertain_commit of { tx_id : int64; cause : exn }

module Pool : sig
  type t

  val with_pool :
    sw:Eio.Switch.t ->
    clock:_ Eio.Time.clock ->
    stdenv:Eio_unix.Stdenv.base ->
    config:pool_config ->
    (t -> 'a) ->
    'a

  val dialect : t -> dialect
  val stats : t -> pool_stats

  val drain : t -> timeout_s:float -> unit
  val close : t -> unit

  val with_connection :
    t ->
    (Caqti_eio.connection -> 'a) ->
    'a
end

module Tx : sig
  type t

  val dialect : t -> dialect
  val id : t -> int64
end

module Query_registry : sig
  type dialect_scope = [ `Both | `Postgres_only | `Sqlite_only ]

  type entry =
    | Entry : {
        name : string;
        module_path : string;
        dialects : dialect_scope;
        request : ('a, 'b, 'm) Caqti_request.t;
      } -> entry

  val register :
    ?dialects:dialect_scope ->
    name:string ->
    module_path:string ->
    ('a, 'b, 'm) Caqti_request.t ->
    ('a, 'b, 'm) Caqti_request.t

  val all : unit -> entry list
  val clear_for_test : unit -> unit
end

val transaction :
  ?isolation:[ `Read_committed | `Repeatable_read | `Serializable ] ->
  ?sqlite_mode:[ `Deferred | `Immediate ] ->
  Pool.t ->
  (Tx.t -> ('a, 'e) result) ->
  ('a, 'e) result

val savepoint :
  Tx.t ->
  (Tx.t -> ('a, 'e) result) ->
  ('a, 'e) result

val on_unique :
  ?sqlite_columns:string list ->
  constraint_:string ->
  (unit -> 'e) ->
  (unit -> ('a, 'e) result) ->
  ('a, 'e) result

val exec :
  ?name:string ->
  Tx.t ->
  ('a, unit, [< `Zero ]) Caqti_request.t ->
  'a ->
  unit

val find :
  ?name:string ->
  Tx.t ->
  ('a, 'b, [< `One ]) Caqti_request.t ->
  'a ->
  'b

val find_opt :
  ?name:string ->
  Tx.t ->
  ('a, 'b, [< `Zero | `One ]) Caqti_request.t ->
  'a ->
  'b option

val collect_list :
  ?name:string ->
  Tx.t ->
  ('a, 'b, [< `Zero | `One | `Many ]) Caqti_request.t ->
  'a ->
  'b list

val notify : Tx.t -> channel:string -> payload:string -> unit

val query_find_opt :
  ?name:string ->
  Pool.t ->
  ('a, 'b, [< `Zero | `One ]) Caqti_request.t ->
  'a ->
  'b option

val query_collect_list :
  ?name:string ->
  Pool.t ->
  ('a, 'b, [< `Zero | `One | `Many ]) Caqti_request.t ->
  'a ->
  'b list

val query_exec :
  ?name:string ->
  Pool.t ->
  ('a, unit, [< `Zero ]) Caqti_request.t ->
  'a ->
  unit
