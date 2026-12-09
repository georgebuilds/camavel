(* MIT License. Realtime channel hub with metrics, typed publishing, and graceful shutdown. *)

type backpressure_policy = Drop_oldest | Disconnect_slow_consumer

type config = {
  max_queue_depth : int;
  backpressure : backpressure_policy;
  max_channels_per_connection : int;
  max_message_bytes : int;
  heartbeat_interval_s : float;
  pong_timeout_s : float;
  replay_limit : int;
  allowed_origins : string list;
  trusted_proxies : Trusted_proxy.t;
}

let default_config =
  {
    max_queue_depth = 64;
    backpressure = Disconnect_slow_consumer;
    max_channels_per_connection = 32;
    max_message_bytes = 65_536;
    heartbeat_interval_s = 15.0;
    pong_timeout_s = 10.0;
    replay_limit = 50;
    allowed_origins = [];
    trusted_proxies = Trusted_proxy.none;
  }

type stats = {
  active_sse_connections : int;
  active_ws_connections : int;
  active_subscriptions : int;
  published_events : int64;
  dropped_events : int64;
  slow_consumer_disconnects : int64;
}

type t = {
  config : config;
  broker : Realtime_broker.t;
  authorizer : Realtime_channel.authorizer;
  active_sse_connections : int Atomic.t;
  active_ws_connections : int Atomic.t;
  active_subscriptions : int Atomic.t;
  published_events : int64 Atomic.t;
  dropped_events : int64 Atomic.t;
  slow_consumer_disconnects : int64 Atomic.t;
  event_seq : int64 Atomic.t;
  shutdown_p : unit Eio.Promise.t;
  shutdown_u : unit Eio.Promise.u;
  shutdown_resolved : bool Atomic.t;
}

let validate_config (c : config) =
  if c.max_queue_depth < 1 then
    invalid_arg "Camavel_http.Realtime.Hub: max_queue_depth must be >= 1";
  if c.max_channels_per_connection < 1 then
    invalid_arg
      "Camavel_http.Realtime.Hub: max_channels_per_connection must be >= 1";
  if c.max_message_bytes < 64 then
    invalid_arg "Camavel_http.Realtime.Hub: max_message_bytes must be >= 64";
  if
    (not (Float.is_finite c.heartbeat_interval_s))
    || c.heartbeat_interval_s <= 0.0
  then
    invalid_arg
      "Camavel_http.Realtime.Hub: heartbeat_interval_s must be finite and > 0.0";
  if (not (Float.is_finite c.pong_timeout_s)) || c.pong_timeout_s <= 0.0 then
    invalid_arg
      "Camavel_http.Realtime.Hub: pong_timeout_s must be finite and > 0.0";
  if c.replay_limit < 0 then
    invalid_arg "Camavel_http.Realtime.Hub: replay_limit must be >= 0"

let create ?(config = default_config) ?broker ~authorizer () =
  validate_config config;
  let broker =
    match broker with Some b -> b | None -> Realtime_broker.in_memory ()
  in
  let shutdown_p, shutdown_u = Eio.Promise.create () in
  {
    config;
    broker;
    authorizer;
    active_sse_connections = Atomic.make 0;
    active_ws_connections = Atomic.make 0;
    active_subscriptions = Atomic.make 0;
    published_events = Atomic.make 0L;
    dropped_events = Atomic.make 0L;
    slow_consumer_disconnects = Atomic.make 0L;
    event_seq = Atomic.make 0L;
    shutdown_p;
    shutdown_u;
    shutdown_resolved = Atomic.make false;
  }

let stats t =
  {
    active_sse_connections = Atomic.get t.active_sse_connections;
    active_ws_connections = Atomic.get t.active_ws_connections;
    active_subscriptions = Atomic.get t.active_subscriptions;
    published_events = Atomic.get t.published_events;
    dropped_events = Atomic.get t.dropped_events;
    slow_consumer_disconnects = Atomic.get t.slow_consumer_disconnects;
  }

let atomic_incr64 a =
  let rec loop () =
    let cur = Atomic.get a in
    if Atomic.compare_and_set a cur (Int64.succ cur) then () else loop ()
  in
  loop ()

let next_event_id t ~now_s =
  let rec next_seq () =
    let cur = Atomic.get t.event_seq in
    let nxt = Int64.succ cur in
    if Atomic.compare_and_set t.event_seq cur nxt then nxt else next_seq ()
  in
  let seq = next_seq () in
  let ms = Int64.of_float (now_s *. 1000.0) in
  Printf.sprintf "evt_%Ld_%Ld" ms seq

let publish_raw t ~clock ~channel ~event_name ?id data_json =
  match Realtime_channel.validate_name channel with
  | Error _ as err -> err
  | Ok _ when not (Realtime_channel.is_valid_event_name event_name) ->
      Error "event_name must be 1..128 bytes without ASCII control characters"
  | Ok valid_name -> (
      let ch_str = Realtime_channel.name_to_string valid_name in
      let now_s = Eio.Time.now clock in
      let ev_id =
        match id with
        | Some s when String.length (String.trim s) > 0 -> String.trim s
        | _ -> next_event_id t ~now_s
      in
      let event : Realtime_channel.event =
        {
          id = ev_id;
          channel = ch_str;
          event_name;
          data_json;
          published_at_s = now_s;
        }
      in
      match t.broker.publish ~channel:ch_str ~event with
      | Error _ as err -> err
      | Ok () ->
          atomic_incr64 t.published_events;
          Ok event)

let publish t ~clock (ch : 'a Realtime_channel.t) ?id value =
  let data_json = Contract_yojson.encode ch.contract value in
  publish_raw t ~clock
    ~channel:(Realtime_channel.name_to_string ch.name)
    ~event_name:ch.event_name ?id data_json

let shutdown t =
  if Atomic.compare_and_set t.shutdown_resolved false true then
    Eio.Promise.resolve t.shutdown_u ()

module Internal = struct
  let config t = t.config
  let broker t = t.broker
  let authorizer t = t.authorizer
  let shutdown_promise t = t.shutdown_p
  let is_shutdown t = Atomic.get t.shutdown_resolved
  let incr_sse t = Atomic.incr t.active_sse_connections
  let decr_sse t = Atomic.decr t.active_sse_connections
  let incr_ws t = Atomic.incr t.active_ws_connections
  let decr_ws t = Atomic.decr t.active_ws_connections
  let incr_sub t = Atomic.incr t.active_subscriptions
  let decr_sub t = Atomic.decr t.active_subscriptions
  let incr_dropped t = atomic_incr64 t.dropped_events
  let incr_slow_disconnect t = atomic_incr64 t.slow_consumer_disconnects
end
