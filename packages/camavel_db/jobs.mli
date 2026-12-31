(** Typed transactional job specifications, retry backoff policies, payload
    upcasters, and durable enqueue helpers. *)

(** {1 Types and operations} *)

type backoff =
  | Fixed of float
  | Exponential of { base_s : float; max_s : float; jitter : bool }

type upcaster = Yojson.Safe.t -> (Yojson.Safe.t, string) result

type 'a spec = {
  name : string;
  queue : string;
  payload_version : int;
  upcasters : (int * upcaster) list;
      (** Association list mapping [from_version]
          ([1 <= from_version < payload_version]) to a pure JSON transformer
          producing a [from_version + 1] JSON value. *)
  contract : 'a Camavel_shared.Contract.t;
  encode_json : 'a -> Yojson.Safe.t;
  decode_json : Yojson.Safe.t -> ('a, string) result;
  max_attempts : int;
  lease_s : float;
  backoff : backoff;
  handler : Pool.t -> 'a -> (unit, string) result;
}

val make_spec :
  name:string ->
  ?queue:string ->
  ?payload_version:int ->
  ?upcasters:(int * upcaster) list ->
  ?max_attempts:int ->
  ?lease_s:float ->
  ?backoff:backoff ->
  contract:'a Camavel_shared.Contract.t ->
  encode_json:('a -> Yojson.Safe.t) ->
  decode_json:(Yojson.Safe.t -> ('a, string) result) ->
  handler:(Pool.t -> 'a -> (unit, string) result) ->
  unit ->
  'a spec
(** Validates [name <> ""], [queue] against [^[a-z0-9][a-z0-9_-]{0,63}$],
    [payload_version >= 1], [max_attempts >= 1], [lease_s > 0.0], and
    duplicate-free [upcasters] bounds ([1 <= v < payload_version]), raising
    [Invalid_argument] at construction time on malformed configuration.
    Defaults: [queue = "default"], [payload_version = 1], [upcasters = []],
    [max_attempts = 5], [lease_s = 30.0],
    [backoff = Exponential { base_s = 1.0; max_s = 60.0; jitter = true }]. *)

val validate_spec : 'a spec -> unit

type job_record = {
  id : int64;
  queue : string;
  job_name : string;
  payload_version : int;
  payload_json : string;
  attempts : int;
  max_attempts : int;
  available_at : Ptime.t;
  leased_until : Ptime.t option;
  leased_by : string option;
  created_at : Ptime.t;
}

type decode_failure =
  | Invalid_json of string
  | Unsupported_future_version of { stored : int; current : int }
  | Missing_upcaster of { from_version : int; target_version : int }
  | Upcaster_failed of { from_version : int; reason : string }
  | Decode_failed of string

val pp_decode_failure : Format.formatter -> decode_failure -> unit
val decode_failure_to_string : decode_failure -> string

val decode_payload :
  'a spec ->
  stored_version:int ->
  payload_json:string ->
  ('a, decode_failure) result
(** Parses [payload_json], applies [spec.upcasters] step-by-step from
    [stored_version] up to [spec.payload_version], and runs [spec.decode_json].
*)

val compute_backoff_s : ?rng:(float -> float) -> backoff -> attempt:int -> float
(** Computes non-negative retry delay in seconds for 1-based [attempt]. For
    [Exponential { base_s; max_s; jitter }], computes
    [exp_s = min max_s (base_s *. 2^(attempt - 1))]. When [jitter = false],
    returns [exp_s]; when [jitter = true], returns equal-jitter
    [0.5 *. exp_s +. rng (0.5 *. exp_s)] (defaulting [rng] to [Random.float]).
*)

val backoff_seconds : backoff -> attempts:int -> float

module Registry : sig
  type packed = Packed : 'a spec -> packed
  type t

  val create : unit -> t

  val register : t -> 'a spec -> unit
  (** Calls [validate_spec spec] before inserting [Packed spec] under
      [spec.name]. *)

  val has : t -> string -> bool
  val lookup : t -> string -> packed option
  val names : t -> string list
end

val validate_queue_name : string -> unit
(** Validates [queue] against [^[a-z0-9][a-z0-9_-]{0,63}$]; raises
    [Invalid_argument] otherwise. *)

val defer_current : delay_s:float -> bool
(** Request a delayed retry without consuming an attempt. Return [Ok ()] from
    the handler if this returns [true]. Returns [false] outside a worker or
    [run_record]. *)

val with_deferral : (unit -> 'a) -> 'a * float option
(** Worker context for [defer_current]. *)

val defer : Pool.t -> job_id:int64 -> worker_id:string -> delay_s:float -> bool
(** Release the owned lease, delay availability and refund the attempt
    atomically. *)

val current_job_id : unit -> int64 option
val with_job_id : int64 -> (unit -> 'a) -> 'a

val enqueue : ?available_at:Ptime.t -> Tx.t -> 'a spec -> 'a -> int64
(** Encodes the payload with [spec.encode_json], inserts into [jobs] on [tx]'s
    checked-out connection, emits [pg_notify('camavel_jobs', spec.queue)] on
    PostgreSQL, and returns the assigned 64-bit job ID. Rolls back atomically
    with any surrounding business writes if [tx] aborts. *)

val sweep_expired_exhausted : Pool.t -> queues:string list -> int
(** Atomically moves jobs in [queues] with [attempts >= max_attempts] and an
    expired lease into [failed_jobs] and removes them from [jobs]. *)

val claim_next :
  Pool.t ->
  worker_id:string ->
  queues:string list ->
  lease_s:float ->
  job_record option

val renew_lease :
  Pool.t -> job_id:int64 -> worker_id:string -> lease_s:float -> bool
(** Extends [leased_until] by [lease_s] seconds from current database/wall UTC
    time only when [id = job_id AND leased_by = worker_id]. Returns [false] if
    ownership was lost or the row no longer exists. *)

val complete : Pool.t -> job_id:int64 -> worker_id:string -> bool
(** Deletes [jobs] row matching [id = job_id AND leased_by = worker_id],
    returning [true] when deleted. *)

val reschedule_retry :
  Pool.t -> job_id:int64 -> worker_id:string -> delay_s:float -> bool
(** Sets [available_at = now + delay_s], [leased_until = NULL], and
    [leased_by = NULL] when [id = job_id AND leased_by = worker_id]. *)

val release_lease :
  Pool.t -> job_id:int64 -> worker_id:string -> decrement_attempt:bool -> bool
(** Clears [leased_until = NULL] and [leased_by = NULL] (and decrements
    [attempts] floored at [0] when [decrement_attempt = true]) during graceful
    shutdown drain timeout so another worker can claim the job immediately. *)

val archive_failed :
  Pool.t ->
  job_id:int64 ->
  worker_id:string ->
  last_error:string ->
  int64 option
(** Atomically deletes [jobs] where [id = job_id AND leased_by = worker_id] and
    upserts into [failed_jobs] ([ON CONFLICT (original_job_id) DO UPDATE])
    preserving the stored [payload_version] and [payload] inside one
    [Tx.transaction], returning [Some failed_job_id] when owned or [None] if
    ownership was already lost. *)

val fail_or_retry :
  Pool.t ->
  record:job_record ->
  backoff:backoff ->
  error_msg:string ->
  [ `Retried of Ptime.t | `Dead_lettered | `Lease_lost ]
(** Re-schedules [record] with backoff when
    [record.attempts < record.max_attempts], or atomically moves it into
    [failed_jobs] when exhausted. Returns [`Lease_lost] without changing the job
    when the record has no leased_by owner or another worker has since claimed
    it. *)

val run_job : Pool.t -> 'a spec -> job_record -> (unit, string) result
(** Decodes [record.payload_json] (applying any upcasters) and runs
    [spec.handler] with [current_job_id () = Some record.id]. *)

val run_record : Pool.t -> Registry.t -> job_record -> (unit, string) result
(** Looks up [record.job_name] in [registry], executes the handler with
    [current_job_id () = Some record.id], and calls [complete] or
    [fail_or_retry]. *)

type enqueue_event = {
  job_id : int64;
  queue : string;
  job_name : string;
  payload_version : int;
  trace_context : Trace_context.t option;
}

type queue_lag = { ready_depth : int; oldest_lag_s : float }

val set_enqueue_hook : (enqueue_event -> unit) option -> unit
(** Installs or clears the lock-free [Atomic.t] callback invoked after each
    [Jobs.enqueue] row insert. *)

val queue_lag_stats :
  ?timeout_s:float -> ?queue:string -> Pool.t -> (queue_lag, string) result
(** Queries ready, unleased [jobs] rows ([available_at <= now] and
    [leased_until IS NULL OR leased_until <= now]), returning [ready_depth] and
    [max 0.0 (now -. oldest_available_at)] bounded by [timeout_s] (default
    [1.0s]). Registered in [Query_registry] for both PostgreSQL and SQLite. *)

val ensure_registered : unit -> unit
