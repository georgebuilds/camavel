(* MIT License. Strictly opt-in chaos verification fixtures enabled solely when
   [CAMAVEL_ENABLE_CHAOS_PROBES=true]. Disabled across all normal dev, test,
   and production boots. *)

val is_enabled : (string -> string option) -> bool

val job_name : string
(** Equal to ["camavel.chaos_lease_probe"]. Payload JSON carries
    [{"probeId": string, "postId": string, "firstAttemptHoldMs": int}]. When
    [attempts = 1] and [firstAttemptHoldMs > 0], sleeps inside the worker switch
    (allowing heartbeat renewal until [SIGKILL] strikes); on recovery attempt
    (or once the hold finishes), transitions [postId] from ['draft'] to
    ['published'] inside [Camavel_db.Tx.transaction] idempotently. *)

val register_jobs : env:Camavel.Env.t -> Camavel_db.Jobs.Registry.t -> unit
(** Registers [camavel.chaos_lease_probe] solely when
    [is_enabled Sys.getenv_opt] is [true]. *)

val maybe_handle_http :
  enabled:bool ->
  env:Camavel.Env.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t option
(** When [enabled = false], immediately returns [None]. When [enabled = true]:
    - [POST /_chaos/enqueue-lease-probe]: creates or binds a draft post and
      enqueues [camavel.chaos_lease_probe] on queue ["chaos"], returning [201]
      [{"schemaVersion": 1, "jobId": ..., "postId": ...}].
    - [GET /_chaos/pg-sleep?ms=N]: opens [Camavel_db.Tx.transaction] and
      executes bounded [SELECT pg_sleep($1)] to test mid-query client disconnect
      cancellation and pool slot recovery. *)
