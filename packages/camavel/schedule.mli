(** Declarative recurring task scheduler supporting cron expressions, overlap
    locks, and timezone evaluation. *)

(** {1 Modules and types} *)

module Timezone = Schedule_cron.Timezone
module Cron = Schedule_cron.Cron

type overlap_policy =
  | Allow_overlap
  | Without_overlapping of { lease_s : int }
      (** [lease_s] must be in [5..86_400] (default [300] seconds). *)

type action =
  | Inline of (Env.t -> (unit, string) result)
  | Enqueue_job : {
      spec : 'a Camavel_db.Jobs.spec;
      make_payload : now:Ptime.t -> 'a;
    }
      -> action

module Task : sig
  type t = private {
    name : string;
    description : string option;
    schedule : Cron.t;
    timezone : Timezone.t option;
        (** [None] inherits [Config.schedule_timezone]. *)
    overlap : overlap_policy;
    timeout_s : float;  (** Bounded inline timeout, default [55.0]. *)
    action : action;
  }

  val inline :
    name:string ->
    ?description:string ->
    ?timezone:Timezone.t ->
    ?overlap:overlap_policy ->
    ?timeout_s:float ->
    schedule:Cron.t ->
    (Env.t -> (unit, string) result) ->
    t
  (** Validates [name] against [^[a-z0-9][a-z0-9._:-]{0,127}$]; raises
      [Invalid_argument] on invalid task names, non-positive [timeout_s], or
      out-of-range [lease_s]. *)

  val job :
    name:string ->
    ?description:string ->
    ?timezone:Timezone.t ->
    ?overlap:overlap_policy ->
    schedule:Cron.t ->
    'a Camavel_db.Jobs.spec ->
    (now:Ptime.t -> 'a) ->
    t

  val without_overlapping : ?lease_s:int -> t -> t
  (** Returns [t] updated with [Without_overlapping { lease_s }] (default
      [300]). *)

  val allow_overlap : t -> t
end

module Registry : sig
  type t

  val create : unit -> t
  val register : t -> Task.t -> (unit, [ `Duplicate_task of string ]) result
  val register_exn : t -> Task.t -> unit
  val of_list_exn : Task.t list -> t
  val list : t -> Task.t list
  val find : t -> string -> Task.t option
end

type status =
  | Executed
  | Enqueued of int64
  | Skipped_not_due
  | Skipped_overlapping
  | Failed of string
  | Timed_out of float

type task_outcome = {
  task_name : string;
  slot_utc : Ptime.t;
  status : status;
  duration_ms : float;
}

type tick_report = {
  evaluated_at : Ptime.t;
  slot_utc : Ptime.t;
  owner_id : string;
  due_count : int;
  executed_count : int;
  enqueued_count : int;
  skipped_overlapping_count : int;
  skipped_not_due_count : int;
  failed_count : int;
  outcomes : task_outcome list;
}

val register_queries : unit -> unit
(** Idempotently ensures all PostgreSQL 16 and SQLite 3 [scheduler_leases]
    queries are registered in [Camavel_db.Query_registry] for [db:check]. *)

val generate_owner_id : unit -> string
(** Formats ["<hostname>:<pid>:<16-hex-csprng>"]. *)

val describe_tasks :
  Registry.t -> default_tz:Timezone.t -> now:Ptime.t -> Yojson.Safe.t list

val run_due :
  Env.t ->
  Registry.t ->
  ?owner_id:string ->
  ?now:Ptime.t ->
  ?max_concurrency:int ->
  ?on_task_outcome:(task_outcome -> unit) ->
  unit ->
  tick_report
(** Evaluates one scheduler tick at [now] (default
    [Ptime.of_float_s (Eio.Time.now env.clock)]), executing due tasks up to
    [max_concurrency] (default [8]) fibers inside a scoped [Eio.Switch.run]. *)

val tick_report_to_yojson : tick_report -> Yojson.Safe.t

val work :
  sw:Eio.Switch.t ->
  shutdown:Shutdown.t ->
  ?owner_id:string ->
  ?poll_interval_s:float ->
  ?max_concurrency:int ->
  ?on_tick:(tick_report -> unit) ->
  ?on_task_outcome:(task_outcome -> unit) ->
  Env.t ->
  Registry.t ->
  unit
(** Runs the continuous minute-aligned scheduler loop until
    [Shutdown.stop_promise shutdown] resolves. *)
