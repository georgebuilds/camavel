(** Transactional mail outbox enqueueing and durable background worker dispatch.
*)

(** {1 Types and operations} *)

type status = Queued | Sent | Failed

type audit_row = {
  id : int64;
  job_id : Mail_mailable.Job_id.t;
  mailable_name : string;
  queue : string;
  payload_version : int;
  idempotency_key : string option;
  recipient_to : string;
  subject : string;
  status : status;
  driver : string option;
  provider_message_id : string option;
  last_error : string option;
  queued_at : string;
  sent_at : string option;
}

(** {2 Delivery guarantee}

    The outbox claims an audit row before handing the message to the driver. A
    claim at or past the configured stale timeout is treated as crashed and may
    be reclaimed by another worker. Because the provider send happens before
    [mark_sent], a crash in that window can deliver the message twice; this is
    an accepted at-least-once tradeoff. A controlled failure calls
    [mark_failed], which clears the claim marker. Claims written by older
    releases without a timestamp are not reclaimed automatically. *)

val default_claim_stale_after_s : float
(** Safe default stale-claim timeout, in seconds. *)

val claim_for_send :
  ?now_s:float ->
  ?stale_after_s:float ->
  Camavel_db.Pool.t ->
  job_id:Mail_mailable.Job_id.t ->
  bool
(** Claims the outbox row for delivery. Returns [false] when another worker
    holds a live claim, and reclaims a claim older than [stale_after_s]. [now_s]
    defaults to the wall clock and exists for deterministic boundary tests. The
    default timeout is [default_claim_stale_after_s]. *)

val queue_checked :
  ?app_key:Secret.t ->
  ?available_at:Ptime.t ->
  Camavel_db.Tx.t ->
  'a Mail_mailable.Mailable.t ->
  'a ->
  (Mail_mailable.Job_id.t, Mail_mailable.error) result

val queue :
  ?app_key:Secret.t ->
  Camavel_db.Tx.t ->
  'a Mail_mailable.Mailable.t ->
  'a ->
  Mail_mailable.Job_id.t

val queue_later :
  ?app_key:Secret.t ->
  available_at:Ptime.t ->
  Camavel_db.Tx.t ->
  'a Mail_mailable.Mailable.t ->
  'a ->
  Mail_mailable.Job_id.t

val job_spec :
  config:Config.t ->
  mail:Mail_mailable.t ->
  ?claim_stale_after_s:float ->
  'a Mail_mailable.Mailable.t ->
  'a Camavel_db.Jobs.spec

val register :
  Camavel_db.Jobs.Registry.t ->
  config:Config.t ->
  mail:Mail_mailable.t ->
  ?claim_stale_after_s:float ->
  'a Mail_mailable.Mailable.t ->
  unit

val find_by_job_id :
  Camavel_db.Pool.t -> Mail_mailable.Job_id.t -> audit_row option

val list_recent : Camavel_db.Pool.t -> ?limit:int -> unit -> audit_row list
val ensure_registered : unit -> unit
