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
  'a Mail_mailable.Mailable.t ->
  'a Camavel_db.Jobs.spec

val register :
  Camavel_db.Jobs.Registry.t ->
  config:Config.t ->
  mail:Mail_mailable.t ->
  'a Mail_mailable.Mailable.t ->
  unit

val find_by_job_id :
  Camavel_db.Pool.t -> Mail_mailable.Job_id.t -> audit_row option

val list_recent : Camavel_db.Pool.t -> ?limit:int -> unit -> audit_row list
val ensure_registered : unit -> unit
