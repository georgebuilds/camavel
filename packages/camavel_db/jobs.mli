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

val enqueue : ?available_at:Ptime.t -> Tx.t -> 'a spec -> 'a -> int64
(** Encodes the payload with [spec.encode_json], inserts into [jobs] on [tx]'s
    checked-out connection, emits [pg_notify('camavel_jobs', spec.queue)] on
    PostgreSQL, and returns the assigned 64-bit job ID. Rolls back atomically
    with any surrounding business writes if [tx] aborts. *)

val claim_next :
  Pool.t ->
  worker_id:string ->
  queues:string list ->
  lease_s:float ->
  job_record option
