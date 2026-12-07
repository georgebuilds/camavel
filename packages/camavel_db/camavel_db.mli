(** Public umbrella module for Camavel's cancellation-safe Eio database pool,
    transactions, query helpers, durable job queues, and [Db_check]. *)

(** {1 Modules and types} *)

module Dialect = Dialect
module Database_url = Database_url
module Error = Error
module Trace_context = Trace_context
module Observer = Observer
module Query_registry = Query_registry
module Pool = Pool
module Tx = Tx
module Query = Query
module Patch_sql = Patch_sql
module Jobs = Jobs
module Failed_jobs = Failed_jobs
module Pg_listener = Pg_listener
module Worker = Worker
module Workflow_store = Workflow_store
module Db_check = Db_check

val ensure_bytecode_shim : unit -> unit
