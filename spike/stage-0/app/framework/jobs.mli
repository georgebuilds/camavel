type backoff =
  | Fixed of float
  | Exponential of { base_s : float; max_s : float; jitter : bool }

type 'a spec = {
  name : string;
  queue : string;
  payload_version : int;
  contract : 'a Shared.Contract.t;
  max_attempts : int;
  lease_s : float;
  backoff : backoff;
  handler : Db.Pool.t -> 'a -> (unit, string) result;
}

type job_record = {
  id : Shared.Ids.Job_id.t;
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

type worker_config = {
  worker_id : string;
  queues : string list;
  concurrency : int;
  poll_interval_s : float;
  heartbeat_interval_s : float;
  drain_timeout_s : float;
  max_jobs : int option;
  enable_pg_listen : bool;
}

type worker_summary = {
  claimed : int;
  succeeded : int;
  retried : int;
  failed_terminal : int;
  listen_wakeups : int;
  poll_wakeups : int;
}

module Registry : sig
  type t

  val create : unit -> t
  val register : t -> 'a spec -> unit
  val has : t -> string -> bool
end

val enqueue :
  ?available_at:Ptime.t ->
  Db.Tx.t ->
  'a spec ->
  'a ->
  Shared.Ids.Job_id.t

val claim_next :
  Db.Pool.t ->
  worker_id:string ->
  queues:string list ->
  lease_s:float ->
  job_record option

val renew_lease :
  Db.Pool.t ->
  job_id:Shared.Ids.Job_id.t ->
  worker_id:string ->
  lease_s:float ->
  bool

val run_worker :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  pool:Db.Pool.t ->
  listen_uri:Uri.t option ->
  registry:Registry.t ->
  config:worker_config ->
  worker_summary
