(** Durable background job worker loop supporting queue priorities, concurrency
    limits, lease heartbeats, and graceful shutdown. *)

(** {1 Types and operations} *)

type stop_reason =
  | Once_completed
  | Max_jobs_reached
  | Shutdown_signal
  | Stop_requested

type job_outcome =
  | Succeeded
  | Retried of { delay_s : float; error : string }
  | Archived_exhausted of { failed_job_id : int64 option; error : string }
  | Archived_poison of { failed_job_id : int64 option; error : string }
  | Lease_lost
  | Released_on_shutdown

type job_event = {
  worker_id : string;
  job_id : int64;
  queue : string;
  job_name : string;
  attempt : int;
  max_attempts : int;
  payload_version : int;
  duration_ms : float;
  outcome : job_outcome;
}

type summary = {
  worker_id : string;
  dialect : Dialect.t;
  queues : string list;
  concurrency : int;
  once : bool;
  listen_enabled : bool;
  stop_reason : stop_reason;
  drained_cleanly : bool;
  claimed : int;
  succeeded : int;
  retried : int;
  failed_archived : int;
  poison_archived : int;
  lease_renewals : int;
  released_on_shutdown : int;
  listen_wakeups : int;
  listen_reconnects : int;
  poll_wakeups : int;
  elapsed_ms : float;
}

type unknown_job_policy = Archive_immediately | Retry_until_max_attempts

type config = {
  worker_id : string;
  queues : string list;
  concurrency : int;
  once : bool;
  max_jobs : int option;
  poll_interval_s : float;
  default_lease_s : float;
  drain_timeout_s : float;
  enable_pg_listen : bool;
  listen_uri : Uri.t option;
  unknown_job_policy : unknown_job_policy;
  around_handler :
    (Jobs.job_record ->
    (unit -> (unit, string) result) ->
    (unit, string) result)
    option;
  on_job_event : (job_event -> unit) option;
  on_ready : (unit -> unit) option;
}

val default_config :
  ?worker_id:string ->
  ?queues:string list ->
  ?concurrency:int ->
  ?once:bool ->
  ?max_jobs:int ->
  ?poll_interval_s:float ->
  ?default_lease_s:float ->
  ?drain_timeout_s:float ->
  ?enable_pg_listen:bool ->
  ?listen_uri:Uri.t ->
  ?unknown_job_policy:unknown_job_policy ->
  ?around_handler:
    (Jobs.job_record ->
    (unit -> (unit, string) result) ->
    (unit, string) result) ->
  ?on_job_event:(job_event -> unit) ->
  ?on_ready:(unit -> unit) ->
  Dialect.t ->
  config
(** Defaults: [queues = ["default"; "mail"]], [concurrency = 4], [once = false],
    [max_jobs = None], [poll_interval_s = 1.0] on [Postgres] and [0.25] on
    [Sqlite], [default_lease_s = 30.0], [drain_timeout_s = 10.0],
    [enable_pg_listen = (dialect = Postgres)], and
    [unknown_job_policy = Archive_immediately]. *)

type wakeup_hook =
  sw:Eio.Switch.t ->
  queues:string list ->
  stop:unit Eio.Promise.t ->
  on_wakeup:(unit -> unit) ->
  on_ready:(unit -> unit) ->
  unit

val run :
  sw:Eio.Switch.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?stop:unit Eio.Promise.t ->
  ?wakeup_hook:wakeup_hook ->
  pool:Pool.t ->
  registry:Jobs.Registry.t ->
  config:config ->
  unit ->
  summary
(** Runs the worker loop until stopped, [once] completes, or [max_jobs] is
    reached. When [wakeup_hook] is supplied (and [not config.once]), [run] forks
    the hook inside the worker switch, triggers immediate claim wakeups and
    increments [listen_wakeups] on each notification, and keeps fallback polling
    active so transient broker outages do not stall job processing. *)

val stop_reason_to_string : stop_reason -> string
val summary_to_yojson : summary -> Yojson.Safe.t
