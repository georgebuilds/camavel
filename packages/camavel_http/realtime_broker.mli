(** Pluggable realtime publish/subscribe broker abstraction and default
    in-memory single-node broker with bounded replay ring buffers. *)

(** {1 Types and operations} *)

type subscription

type t = {
  driver_name : string;
  publish :
    channel:string -> event:Realtime_channel.event -> (unit, string) result;
  subscribe :
    sw:Eio.Switch.t ->
    channel:string ->
    on_event:(Realtime_channel.event -> unit) ->
    (subscription, string) result;
  unsubscribe : subscription -> unit;
  replay_since :
    channel:string ->
    last_event_id:string ->
    limit:int ->
    (Realtime_channel.event list, string) result;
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
    publish:
      (channel:string -> event:Realtime_channel.event -> (unit, string) result) ->
    subscribe:
      (sw:Eio.Switch.t ->
      channel:string ->
      on_event:(Realtime_channel.event -> unit) ->
      (subscription, string) result) ->
    unsubscribe:(subscription -> unit) ->
    ?replay_since:
      (channel:string ->
      last_event_id:string ->
      limit:int ->
      (Realtime_channel.event list, string) result) ->
    unit ->
    t
end

val in_memory : ?replay_buffer_size:int -> unit -> t
(** Thread-safe single-node broker with a bounded per-channel ring buffer
    (default [64] events) for [Last-Event-ID] replay. History is kept for at
    most 1,024 channels that do not have a subscriber. Beyond that, the broker
    discards the history of the channel that was used least recently. *)
