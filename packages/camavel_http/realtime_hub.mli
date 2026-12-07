(** Channel hub managing realtime backpressure configuration, broker fanout,
    typed contract publishing, metrics, and graceful shutdown. *)

(** {1 Types and operations} *)

type backpressure_policy = Drop_oldest | Disconnect_slow_consumer

type config = {
  max_queue_depth : int;  (** Default [64] queued events per connection. *)
  backpressure : backpressure_policy;
      (** Default [Disconnect_slow_consumer]. *)
  max_channels_per_connection : int;  (** Default [32]. *)
  max_message_bytes : int;
      (** Default [65_536] (64 KiB) for WebSocket frames/messages. *)
  heartbeat_interval_s : float;  (** Default [15.0] seconds. *)
  pong_timeout_s : float;  (** Default [10.0] seconds. *)
  replay_limit : int;  (** Default [50] replayed events on [Last-Event-ID]. *)
  allowed_origins : string list;
      (** Exact scheme+host[:port] origins; empty falls back to {!Trusted_proxy}
          request origin. *)
  trusted_proxies : Trusted_proxy.t;
}

val default_config : config

type stats = {
  active_sse_connections : int;
  active_ws_connections : int;
  active_subscriptions : int;
  published_events : int64;
  dropped_events : int64;
  slow_consumer_disconnects : int64;
}

type t

val create :
  ?config:config ->
  ?broker:Realtime_broker.t ->
  authorizer:Realtime_channel.authorizer ->
  unit ->
  t

val stats : t -> stats

val publish_raw :
  t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  channel:string ->
  event_name:string ->
  ?id:string ->
  Yojson.Safe.t ->
  (Realtime_channel.event, string) result

val publish :
  t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  'a Realtime_channel.t ->
  ?id:string ->
  'a ->
  (Realtime_channel.event, string) result
(** Encodes ['a] via [Contract_yojson.encode channel.contract] and publishes
    through [t]'s configured [Realtime.Broker.t] (in-memory or Redis/Valkey). *)

val shutdown : t -> unit
(** Signals every active SSE and WebSocket connection registered on [t] to emit
    its terminal frame ([Close 1001 Going Away] for WebSockets) and exit
    cleanly. *)

(**/**)

module Internal : sig
  val config : t -> config
  val broker : t -> Realtime_broker.t
  val authorizer : t -> Realtime_channel.authorizer
  val shutdown_promise : t -> unit Eio.Promise.t
  val is_shutdown : t -> bool
  val incr_sse : t -> unit
  val decr_sse : t -> unit
  val incr_ws : t -> unit
  val decr_ws : t -> unit
  val incr_sub : t -> unit
  val decr_sub : t -> unit
  val incr_dropped : t -> unit
  val incr_slow_disconnect : t -> unit
end
