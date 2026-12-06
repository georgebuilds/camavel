type backoff =
  | Fixed of float
  | Exponential of { base_s : float; max_s : float; jitter : bool }

type 'a spec = {
  name : string;
  queue : string;
  payload_version : int;
  contract : 'a Camavel_shared.Contract.t;
  encode_json : 'a -> Yojson.Safe.t;
  decode_json : Yojson.Safe.t -> ('a, string) result;
  max_attempts : int;
  lease_s : float;
  backoff : backoff;
  handler : Pool.t -> 'a -> (unit, string) result;
}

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

module Registry : sig
  type t

  val create : unit -> t
  val register : t -> 'a spec -> unit
  val has : t -> string -> bool
end

val validate_queue_name : string -> unit
(** Validates [queue] against [^[a-z0-9][a-z0-9_-]{0,63}$]; raises
    [Invalid_argument] otherwise. *)

val backoff_seconds : backoff -> attempts:int -> float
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

val complete : Pool.t -> job_id:int64 -> unit
(** Deletes a completed job row from [jobs]. *)

val fail_or_retry :
  Pool.t ->
  record:job_record ->
  backoff:backoff ->
  error_msg:string ->
  [ `Retried of Ptime.t | `Dead_lettered ]
(** Re-schedules [record] with backoff when
    [record.attempts < record.max_attempts], or atomically moves it into
    [failed_jobs] when exhausted. *)

val run_job : Pool.t -> 'a spec -> job_record -> (unit, string) result
(** Decodes [record.payload_json] and runs [spec.handler] with
    [current_job_id () = Some record.id]. *)

val run_record : Pool.t -> Registry.t -> job_record -> (unit, string) result
(** Looks up [record.job_name] in [registry], executes the handler with
    [current_job_id () = Some record.id], and calls [complete] or
    [fail_or_retry]. *)
