(** Inspection, retry, and cleanup operations for permanently failed background
    jobs recorded in the [failed_jobs] ledger. *)

(** {1 Types and operations} *)

type failed_record = {
  id : int64;
  original_job_id : int64;
  queue : string;
  job_name : string;
  payload_version : int;
  payload_json : string;
  last_error : string;
  failed_at : Ptime.t;
}

type retried_item = {
  failed_job_id : int64;
  original_job_id : int64;
  new_job_id : int64;
  queue : string;
  job_name : string;
  payload_version : int;
}

val list : Pool.t -> ?queue:string -> ?limit:int -> unit -> failed_record list
(** Returns archived failures ordered by [failed_at DESC, id DESC], clamping
    [limit] to [1..500] (default [50]). *)

val find_by_id : Pool.t -> int64 -> failed_record option

val retry_one :
  Pool.t ->
  ?max_attempts:int ->
  failed_job_id:int64 ->
  unit ->
  (retried_item, [ `Not_found of int64 ]) result
(** Moves [failed_jobs.id = failed_job_id] back into [jobs] with [attempts = 0],
    [max_attempts] (default [5]), [available_at = now()], [leased_until = NULL],
    and [leased_by = NULL], deletes the [failed_jobs] row, and emits
    [Query.notify tx ~channel:"camavel_jobs" ~payload:queue] inside a single
    [Tx.transaction]. *)

val retry_all :
  Pool.t -> ?queue:string -> ?max_attempts:int -> unit -> retried_item list
(** Moves all matching [failed_jobs] rows (ordered by [id ASC]) back into [jobs]
    inside one [Tx.transaction] and emits one [pg_notify('camavel_jobs', q)] per
    distinct queue restored. Returns [[]] idempotently when zero rows match. *)

val ensure_registered : unit -> unit
