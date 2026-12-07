(** Zero-external-dependency Eio Server-Sent Events (SSE) and RFC 6455 WebSocket
    realtime channels with [Camavel.Gate]-compatible authorization, bounded
    per-connection backpressure, heartbeat keepalives, graceful drain, and
    pluggable multi-node pub/sub brokers. *)

(** {1 Authorization types} *)

type auth_decision = Realtime_channel.auth_decision
type authorizer = Realtime_channel.authorizer

(** {1 Submodules} *)

module Channel : sig
  type name = Realtime_channel.name

  val validate_name : string -> (name, string) result
  (** Accepts [^[a-z0-9][a-z0-9._:/-]{0,127}$]; rejects empty strings,
      whitespace, wildcards ([*], [?]), NUL, and control characters. *)

  val name_to_string : name -> string

  type 'a t = 'a Realtime_channel.t = {
    name : name;
    event_name : string;
    contract : 'a Camavel_shared.Contract.t;
  }

  val make :
    name:string ->
    event_name:string ->
    contract:'a Camavel_shared.Contract.t ->
    ('a t, string) result
end

type event = Realtime_channel.event = {
  id : string;
  channel : string;
  event_name : string;
  data_json : Yojson.Safe.t;
  published_at_s : float;
}

val event_to_yojson : event -> Yojson.Safe.t
val event_of_yojson : Yojson.Safe.t -> (event, string) result

module Broker : sig
  type subscription = Realtime_broker.subscription

  type t = Realtime_broker.t = {
    driver_name : string;
    publish : channel:string -> event:event -> (unit, string) result;
    subscribe :
      sw:Eio.Switch.t ->
      channel:string ->
      on_event:(event -> unit) ->
      (subscription, string) result;
    unsubscribe : subscription -> unit;
    replay_since :
      channel:string ->
      last_event_id:string ->
      limit:int ->
      (event list, string) result;
  }

  module Driver : sig
    module type S = sig
      type driver

      val driver_name : string
      val to_broker : driver -> t
    end

    val create_subscription : (unit -> unit) -> subscription
    val run_unsubscribe : subscription -> unit

    val make :
      driver_name:string ->
      publish:(channel:string -> event:event -> (unit, string) result) ->
      subscribe:
        (sw:Eio.Switch.t ->
        channel:string ->
        on_event:(event -> unit) ->
        (subscription, string) result) ->
      unsubscribe:(subscription -> unit) ->
      ?replay_since:
        (channel:string ->
        last_event_id:string ->
        limit:int ->
        (event list, string) result) ->
      unit ->
      t
  end

  val in_memory : ?replay_buffer_size:int -> unit -> t
  (** Thread-safe single-node broker with a bounded per-channel ring buffer
      (default [64] events) for [Last-Event-ID] replay. *)
end

module Hub = Realtime_hub
module Sse = Realtime_sse
module Ws = Realtime_ws

(** {1 HTTP transport handlers} *)

val sse :
  hub:Hub.t ->
  channel:string ->
  ?retry_ms:int ->
  ?on_replay:(last_event_id:string -> event list) ->
  principal:Session.Principal.t ->
  Request.t ->
  Response.t
(** Validates [channel], authorizes [principal] via [hub]'s [authorizer]
    (returning HTTP [403 Forbidden] before opening a stream when denied), reads
    optional [Last-Event-ID] header, subscribes through [hub]'s broker, replays
    missed events, emits heartbeat comments, and unsubscribes on disconnect or
    [SIGTERM]. *)

val websocket :
  hub:Hub.t ->
  ?initial_channels:string list ->
  principal:Session.Principal.t ->
  Request.t ->
  Response.t
(** Validates RFC 6455 upgrade headers and strict [Origin] (returning [403] on
    Origin mismatch, [426 Upgrade Required] on missing upgrade headers, [400] on
    malformed key/version), authorizes any [initial_channels], and returns
    {!Response.upgrade} running the multiplexed JSON channel session over
    bounded queues with per-subscribe re-authorization, Ping/Pong liveness, and
    [1001] shutdown drain. *)
