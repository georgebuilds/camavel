(** Redis/Valkey pub/sub wakeup hook for [Camavel_db.Worker.run]. *)

(** {1 Types and operations} *)

val notify_queue :
  Redis_client.t -> queue:string -> (unit, Redis_client.error) result

val worker_hook :
  net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?tls_upgrader:Redis_config.tls_upgrader ->
  config:Redis_config.t ->
  unit ->
  Camavel_db.Worker.wakeup_hook
