(** Zero-PPX durable step workflow DSL built over [Camavel_db.Workflow_store],
    [Camavel_db.Tx], [Camavel_db.Jobs], [Camavel_db.Worker], and
    [Camavel_db.Trace_context]. *)

(** {1 Codecs and retry policies} *)

module Codec : sig
  type 'a t

  val make :
    encode:('a -> Yojson.Safe.t) ->
    decode:(Yojson.Safe.t -> ('a, string) result) ->
    'a t

  val of_contract : 'a Camavel_shared.Contract.t -> 'a t
  (** Derives a workflow codec directly from any [Camavel_shared.Contract.t] via
      [Camavel_http.Contract_yojson]. *)

  val unit : unit t
  val string : string t
  val int : int t
  val int64 : int64 t
  val bool : bool t
  val yojson : Yojson.Safe.t t
end

module Retry : sig
  type t = { max_attempts : int; backoff : Camavel_db.Jobs.backoff }

  val once : t
  (** [max_attempts = 1]; fails into saga compensation on first error. *)

  val default : t
  (** [max_attempts = 3],
      [Exponential { base_s = 1.0; max_s = 30.0; jitter = true }]. *)

  val make : ?max_attempts:int -> ?backoff:Camavel_db.Jobs.backoff -> unit -> t
end

(** {1 Execution context and durable steps} *)

module Context : sig
  type t

  val run_id : t -> string
  val workflow_name : t -> string
  val workflow_version : t -> int
  val correlation_id : t -> string option
  val pool : t -> Camavel_db.Pool.t
  val clock : t -> float Eio.Time.clock_ty Eio.Resource.t
  val now : t -> Ptime.t
  val is_cancelling : t -> bool
end

module Step : sig
  val run :
    Context.t ->
    name:string ->
    codec:'a Codec.t ->
    ?retry:Retry.t ->
    ?compensate:('a -> (unit, string) result) ->
    (unit -> ('a, string) result) ->
    'a
  (** Persists deterministic JSON output keyed by [(run_id, name)] before
      returning ['a]. Validates [name] against [^[a-z0-9][a-z0-9._:-]{0,127}$]
      and rejects duplicate step names within one workflow execution with
      [Invalid_argument]. On replay after a crash, returns the memoized ['a]
      without re-executing [fn] while still re-binding [?compensate] in case a
      later step triggers saga rollback. *)

  val sleep : Context.t -> name:string -> duration_s:float -> unit
  (** Durably suspends the workflow for [duration_s] seconds without holding a
      worker slot, atomically scheduling a wake [camavel.workflow.tick] job at
      [available_at = now + duration_s]. *)

  val wait_event :
    Context.t ->
    name:string ->
    event_name:string ->
    codec:'a Codec.t ->
    ?timeout_s:float ->
    unit ->
    ('a, [ `Timed_out ]) result
  (** Claims the earliest buffered unconsumed [workflow_events] row matching
      [(run_id, event_name)], or parks the workflow in [Waiting_event] until
      [Workflow.signal] arrives or [?timeout_s] expires. *)
end

(** {1 Workflow definitions and transactional operations} *)

type ('input, 'output) spec

val define :
  name:string ->
  version:int ->
  ?queue:string ->
  ?lease_s:float ->
  ?compensation_retry:Retry.t ->
  input:'input Codec.t ->
  output:'output Codec.t ->
  run:(Context.t -> 'input -> 'output) ->
  unit ->
  ('input, 'output) spec
(** Validates [name] ([^[a-z0-9][a-z0-9._:-]{0,127}$]), [version >= 1], [queue]
    via [Jobs.validate_queue_name], and [lease_s > 0.0] (default [30.0]). *)

val spec_name : ('input, 'output) spec -> string
val spec_version : ('input, 'output) spec -> int
val spec_queue : ('input, 'output) spec -> string

type start_result =
  | Started of Camavel_db.Workflow_store.run_record
  | Already_started of Camavel_db.Workflow_store.run_record

val start :
  Camavel_db.Tx.t ->
  ('input, 'output) spec ->
  idempotency_key:string ->
  'input ->
  (start_result, string) result
(** Atomically creates a [workflow_runs] row (capturing fiber-local
    [Trace_context.current ()]) and enqueues [camavel.workflow.tick] inside the
    caller's [Db.Tx.t]. Duplicate [(spec.name, idempotency_key)] returns
    [Ok (Already_started existing)] without enqueueing a second tick job. *)

type signal_outcome =
  | Delivered of { event_id : int64; woke_run : bool }
  | Duplicate_ignored of { event_id : int64 }

val signal :
  Camavel_db.Tx.t ->
  run_id:string ->
  event_name:string ->
  ?idempotency_key:string ->
  codec:'a Codec.t ->
  'a ->
  (signal_outcome, [ `Run_not_found | `Run_terminal of string ]) result
(** Inserts the event into [workflow_events] inside [tx] and, if the run is
    parked in [Waiting_event] for [event_name], atomically transitions it to
    [Running] and enqueues an immediate [camavel.workflow.tick] job. *)

val cancel :
  Camavel_db.Tx.t ->
  run_id:string ->
  ?reason:string ->
  unit ->
  ( Camavel_db.Workflow_store.run_record,
    [ `Run_not_found | `Already_terminal of string ] )
  result
(** Sets [cancel_requested_at] and enqueues an immediate tick job so registered
    compensations execute in reverse completion order before the run transitions
    to [Cancelled]. *)

(** {1 Lifecycle events and worker registry} *)

type lifecycle_event = {
  run_id : string;
  workflow_name : string;
  workflow_version : int;
  status : Camavel_db.Workflow_store.run_status;
  step_key : string option;
  correlation_id : string option;
  error : string option;
}

val tick_job_name : string
(** Equal to ["camavel.workflow.tick"]. *)

module Registry : sig
  type t

  val create : unit -> t
  val register : t -> ('input, 'output) spec -> unit
  val names : t -> (string * int) list

  val register_on_jobs_registry :
    jobs_registry:Camavel_db.Jobs.Registry.t ->
    workflow_registry:t ->
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    ?on_event:(lifecycle_event -> unit) ->
    unit ->
    unit
  (** Calls [Workflow_store.ensure_registered ()] and registers
      [camavel.workflow.tick] onto [jobs_registry] so standard
      [camavel queue:work] workers execute all registered workflows. *)
end

(** {1 Deterministic test seams}

    Implementation details exposed for codec and validation tests. Not part of
    the stable public API. *)
module For_tests : sig
  val encode : 'a Codec.t -> 'a -> Yojson.Safe.t
  (** Encode a value through a workflow codec. *)

  val decode : 'a Codec.t -> Yojson.Safe.t -> ('a, string) result
  (** Decode a JSON value through a workflow codec. *)
end
