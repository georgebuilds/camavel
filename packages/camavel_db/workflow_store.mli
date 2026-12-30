(** Dual-dialect PostgreSQL 16 and SQLite 3 WAL persistence layer for durable
    step workflows, memoized step outputs, buffered events, and saga rollback
    checkpoints. *)

(** {1 Opt-in migration} *)

module Migration : sig
  val version : string
  (** Equal to ["0010"]. *)

  val slug : string
  (** Equal to ["create_workflows"]. *)

  val sql_postgres : string
  val sql_sqlite : string
  val sql_of_dialect : Dialect.t -> string

  val write_to_dir :
    ?version:string ->
    migrations_dir:string ->
    unit ->
    (string list, string) result
  (** Writes [<version>_create_workflows.sql] and
      [<version>_create_workflows.sqlite.sql] without overwriting existing
      files. *)
end

(** {1 Types and conversions} *)

type run_status =
  | Pending
  | Running
  | Sleeping
  | Waiting_event
  | Compensating
  | Completed
  | Compensated
  | Failed
  | Cancelled

val run_status_to_string : run_status -> string
val run_status_of_string : string -> (run_status, string) result

type step_kind = Step_run | Step_sleep | Step_wait_event

type step_status =
  | Step_running
  | Step_completed
  | Step_failed
  | Step_waiting
  | Step_compensating
  | Step_compensated
  | Step_compensation_failed

val step_kind_to_string : step_kind -> string
val step_status_to_string : step_status -> string

type run_record = {
  id : string;
  workflow_name : string;
  workflow_version : int;
  idempotency_key : string;
  queue : string;
  status : run_status;
  input_json : string;
  output_json : string option;
  last_error : string option;
  correlation_id : string option;
  traceparent : string option;
  wake_at : Ptime.t option;
  waiting_event_name : string option;
  waiting_step_key : string option;
  cancel_requested_at : Ptime.t option;
  started_at : Ptime.t option;
  completed_at : Ptime.t option;
  created_at : Ptime.t;
  updated_at : Ptime.t;
}

type step_record = {
  id : int64;
  run_id : string;
  step_key : string;
  step_kind : step_kind;
  sequence_no : int;
  status : step_status;
  attempts : int;
  max_attempts : int;
  has_compensation : bool;
  output_json : string option;
  last_error : string option;
  compensation_attempts : int;
  compensation_error : string option;
  completed_at : Ptime.t option;
  compensated_at : Ptime.t option;
  created_at : Ptime.t;
  updated_at : Ptime.t;
}

type event_record = {
  id : int64;
  run_id : string;
  event_name : string;
  idempotency_key : string option;
  payload_json : string;
  consumed_by_step_key : string option;
  consumed_at : Ptime.t option;
  created_at : Ptime.t;
}

type create_run_outcome = Created of run_record | Existing of run_record

(** {1 Run operations} *)

val create_run :
  Tx.t ->
  id:string ->
  workflow_name:string ->
  workflow_version:int ->
  idempotency_key:string ->
  queue:string ->
  input_json:string ->
  trace_context:Trace_context.t option ->
  create_run_outcome
(** Inserts a [workflow_runs] row with [status = Pending] inside [tx], using
    [Tx.savepoint_on_unique] on [(workflow_name, idempotency_key)] to return
    [Existing row] idempotently without aborting the surrounding transaction. *)

val find_run : Pool.t -> id:string -> run_record option

val find_run_tx : Tx.t -> id:string -> run_record option
(** Serializes run transitions with signals and cancellation. PostgreSQL locks
    the row until the transaction ends. *)

val list_runs :
  Pool.t ->
  ?status:run_status ->
  ?workflow_name:string ->
  ?limit:int ->
  unit ->
  run_record list
(** Returns runs ordered by [created_at DESC, id DESC], clamping [limit] to
    [1..500] (default [50]). *)

val list_steps : Pool.t -> run_id:string -> step_record list
val list_steps_tx : Tx.t -> run_id:string -> step_record list

val find_step_tx :
  Tx.t -> run_id:string -> step_key:string -> step_record option

val list_events :
  Pool.t -> run_id:string -> ?limit:int -> unit -> event_record list

val mark_run_running_tx : Tx.t -> run_id:string -> now:Ptime.t -> bool

val mark_run_sleeping_tx :
  Tx.t ->
  run_id:string ->
  step_key:string ->
  wake_at:Ptime.t ->
  now:Ptime.t ->
  unit

val mark_run_waiting_event_tx :
  Tx.t ->
  run_id:string ->
  step_key:string ->
  event_name:string ->
  wake_at:Ptime.t option ->
  now:Ptime.t ->
  unit

val mark_run_compensating_tx :
  Tx.t -> run_id:string -> error:string option -> now:Ptime.t -> unit

val mark_run_completed_tx :
  Tx.t -> run_id:string -> output_json:string -> now:Ptime.t -> unit

val mark_run_terminal_tx :
  Tx.t ->
  run_id:string ->
  status:[ `Compensated | `Failed | `Cancelled ] ->
  error:string option ->
  now:Ptime.t ->
  unit

val request_cancel_tx :
  Tx.t ->
  run_id:string ->
  reason:string option ->
  now:Ptime.t ->
  [ `Updated of run_record | `Already_terminal of run_record | `Not_found ]

val reset_failed_for_retry_tx :
  Tx.t ->
  run_id:string ->
  now:Ptime.t ->
  [ `Ready of run_record | `Not_failed of run_record | `Not_found ]
(** Makes a failed run runnable again. A run that failed after its rollback
    started returns to [Compensating], so the next tick finishes the rollback
    without repeating steps that were already undone. Any other failed run
    returns to [Running] and continues from its last completed step. *)

(** {1 Step operations} *)

val upsert_step_started_tx :
  Tx.t ->
  run_id:string ->
  step_key:string ->
  step_kind:step_kind ->
  max_attempts:int ->
  has_compensation:bool ->
  now:Ptime.t ->
  step_record

val complete_step_tx :
  Tx.t ->
  run_id:string ->
  step_key:string ->
  output_json:string ->
  now:Ptime.t ->
  step_record

val fail_step_tx :
  Tx.t ->
  run_id:string ->
  step_key:string ->
  error:string ->
  terminal:bool ->
  now:Ptime.t ->
  step_record

val park_step_waiting_tx :
  Tx.t ->
  run_id:string ->
  step_key:string ->
  output_json:string option ->
  now:Ptime.t ->
  step_record

val update_step_compensation_tx :
  Tx.t ->
  run_id:string ->
  step_key:string ->
  status:[ `Compensating | `Compensated | `Compensation_failed ] ->
  error:string option ->
  now:Ptime.t ->
  step_record

(** {1 Event operations} *)

val record_event_tx :
  Tx.t ->
  run_id:string ->
  event_name:string ->
  idempotency_key:string option ->
  payload_json:string ->
  [ `Recorded of event_record | `Duplicate of event_record ]

val claim_next_event_tx :
  Tx.t ->
  run_id:string ->
  event_name:string ->
  step_key:string ->
  now:Ptime.t ->
  event_record option
(** Atomically selects and claims the oldest unconsumed event for
    [(run_id, event_name)] ([ORDER BY id ASC LIMIT 1 FOR UPDATE SKIP LOCKED] on
    PG 16, inside [BEGIN IMMEDIATE] on SQLite 3). *)

(** {1 Query registry opt-in} *)

val ensure_registered : unit -> unit
(** Registers all [Workflow_store] Caqti queries in [Query_registry] for both
    PostgreSQL and SQLite so [camavel db:check] verifies them when opted in. *)
