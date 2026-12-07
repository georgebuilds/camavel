(** Cross-instance Redis/Valkey pub/sub realtime broker implementing
    [Camavel_http.Realtime.Broker.Driver.S] with bounded [Last-Event-ID] replay
    lists. *)

(** {1 Types and operations} *)

type t

val driver_name : string

val create :
  sw:Eio.Switch.t ->
  net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?tls_upgrader:Redis_config.tls_upgrader ->
  ?replay_buffer_size:int ->
  ?replay_ttl_s:int ->
  Redis_client.t ->
  (t, Redis_client.error) result

val to_broker : t -> Camavel_http.Realtime.Broker.t
val close : t -> unit
