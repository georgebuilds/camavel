(* MIT License. Zero-external-dep Eio SSE and RFC 6455 WebSocket realtime handlers. *)

type auth_decision = Realtime_channel.auth_decision
type authorizer = Realtime_channel.authorizer

module Channel = Realtime_channel

type event = Realtime_channel.event = {
  id : string;
  channel : string;
  event_name : string;
  data_json : Yojson.Safe.t;
  published_at_s : float;
}

let event_to_yojson = Realtime_channel.event_to_yojson
let event_of_yojson = Realtime_channel.event_of_yojson

module Broker = Realtime_broker
module Hub = Realtime_hub
module Sse = Realtime_sse
module Ws = Realtime_ws

module Bounded_queue = struct
  type close_reason = Open | Shutdown | Slow_consumer | Closed

  type 'a t = {
    mu : Eio.Mutex.t;
    cond : Eio.Condition.t;
    items : 'a Queue.t;
    max_depth : int;
    policy : Hub.backpressure_policy;
    hub : Hub.t;
    mutable state : close_reason;
  }

  let create ~hub ~max_depth ~policy =
    {
      mu = Eio.Mutex.create ();
      cond = Eio.Condition.create ();
      items = Queue.create ();
      max_depth;
      policy;
      hub;
      state = Open;
    }

  let push q item =
    Eio.Mutex.use_rw ~protect:true q.mu (fun () ->
        match q.state with
        | Open ->
            if Queue.length q.items >= q.max_depth then (
              match q.policy with
              | Hub.Drop_oldest ->
                  ignore (Queue.take_opt q.items);
                  Hub.Internal.incr_dropped q.hub;
                  Queue.add item q.items;
                  Eio.Condition.broadcast q.cond
              | Hub.Disconnect_slow_consumer ->
                  Queue.clear q.items;
                  q.state <- Slow_consumer;
                  Hub.Internal.incr_slow_disconnect q.hub;
                  Eio.Condition.broadcast q.cond)
            else (
              Queue.add item q.items;
              Eio.Condition.broadcast q.cond)
        | Shutdown | Slow_consumer | Closed -> ())

  let close q reason =
    Eio.Mutex.use_rw ~protect:true q.mu (fun () ->
        if q.state = Open then (
          if reason = Slow_consumer then Queue.clear q.items;
          q.state <- reason);
        Eio.Condition.broadcast q.cond)

  let pop q =
    Eio.Mutex.lock q.mu;
    Fun.protect
      ~finally:(fun () -> Eio.Mutex.unlock q.mu)
      (fun () ->
        let rec loop () =
          match (q.state, Queue.take_opt q.items) with
          | Slow_consumer, _ -> `Slow_consumer
          | _, Some v -> `Item v
          | Shutdown, None -> `Shutdown
          | Closed, None -> `Closed
          | Open, None ->
              Eio.Condition.await q.cond q.mu;
              loop ()
        in
        loop ())
end

let json_error_response status ~code ~message =
  Response.json status
    (`Assoc [ ("error", `String code); ("message", `String message) ])
  |> Response.with_header "Cache-Control" "no-store, private"

let sse_event_frame ?retry_ms (ev : event) =
  Sse.encode_frame
    {
      id = Some ev.id;
      event = Some ev.event_name;
      data = Yojson.Safe.to_string ev.data_json;
      retry_ms;
    }

let sse ~hub ~channel ?retry_ms ?on_replay ~principal req =
  match Channel.validate_name channel with
  | Error msg ->
      json_error_response Status.bad_request ~code:"invalid_channel"
        ~message:msg
  | Ok valid_ch -> (
      let ch = Channel.name_to_string valid_ch in
      let auth = Hub.Internal.authorizer hub in
      match auth ~principal ~channel:ch ~request:req with
      | `Deny msg ->
          json_error_response Status.forbidden ~code:"forbidden" ~message:msg
      | `Allow ->
          let cfg = Hub.Internal.config hub in
          let broker = Hub.Internal.broker hub in
          let last_event_id =
            match Request.header req "Last-Event-ID" with
            | Some s when String.length (String.trim s) > 0 ->
                Some (String.trim s)
            | _ -> (
                match Request.query_param req "lastEventId" with
                | Some s when String.length (String.trim s) > 0 ->
                    Some (String.trim s)
                | _ -> None)
          in
          let stop_opt = Request.attr Server.stop_key req in
          let clock_opt = Request.attr Server.clock_key req in
          let headers =
            Headers.of_list
              [
                ("Content-Type", "text/event-stream; charset=utf-8");
                ("Cache-Control", "no-store, no-cache, private");
                ("X-Accel-Buffering", "no");
              ]
          in
          Response.stream ~headers Status.ok (fun sink ->
              Hub.Internal.incr_sse hub;
              let sub_ref : Broker.subscription option ref = ref None in
              let sub_cleaned = Atomic.make false in
              let cleanup_sub () =
                if Atomic.compare_and_set sub_cleaned false true then
                  match !sub_ref with
                  | None -> ()
                  | Some sub ->
                      sub_ref := None;
                      broker.unsubscribe sub;
                      Hub.Internal.decr_sub hub
              in
              Fun.protect
                ~finally:(fun () ->
                  Eio.Cancel.protect (fun () ->
                      cleanup_sub ();
                      Hub.Internal.decr_sse hub))
                (fun () ->
                  if Hub.Internal.is_shutdown hub then ()
                  else
                    Eio.Switch.run (fun stream_sw ->
                        let queue =
                          Bounded_queue.create ~hub
                            ~max_depth:cfg.max_queue_depth
                            ~policy:cfg.backpressure
                        in
                        let seen_replayed : (string, unit) Hashtbl.t =
                          Hashtbl.create 16
                        in
                        match
                          broker.subscribe ~sw:stream_sw ~channel:ch
                            ~on_event:(fun ev ->
                              Bounded_queue.push queue (`Event ev))
                        with
                        | Error _ -> ()
                        | Ok sub ->
                            sub_ref := Some sub;
                            Hub.Internal.incr_sub hub;
                            let sent_retry = ref false in
                            let write_raw payload =
                              try
                                Eio.Flow.copy_string payload sink;
                                true
                              with
                              | Eio.Cancel.Cancelled _ as exn -> raise exn
                              | _ -> false
                            in
                            let replayed =
                              match last_event_id with
                              | None -> []
                              | Some last_id -> (
                                  match on_replay with
                                  | Some fn -> fn ~last_event_id:last_id
                                  | None -> (
                                      match
                                        broker.replay_since ~channel:ch
                                          ~last_event_id:last_id
                                          ~limit:cfg.replay_limit
                                      with
                                      | Ok evs -> evs
                                      | Error _ -> []))
                            in
                            let write_ok = ref true in
                            List.iter
                              (fun (ev : event) ->
                                if !write_ok then (
                                  Hashtbl.replace seen_replayed ev.id ();
                                  let r_ms =
                                    if !sent_retry then None
                                    else (
                                      sent_retry := true;
                                      retry_ms)
                                  in
                                  write_ok :=
                                    write_raw
                                      (sse_event_frame ?retry_ms:r_ms ev)))
                              replayed;
                            (if !write_ok && not !sent_retry then
                               match retry_ms with
                               | Some ms when ms >= 0 ->
                                   sent_retry := true;
                                   write_ok :=
                                     write_raw
                                       (Printf.sprintf "retry: %d\n\n" ms)
                               | _ -> ());
                            if !write_ok then (
                              Eio.Fiber.fork_daemon ~sw:stream_sw (fun () ->
                                  (match stop_opt with
                                  | Some stop_p ->
                                      Eio.Fiber.first
                                        (fun () -> Eio.Promise.await stop_p)
                                        (fun () ->
                                          Eio.Promise.await
                                            (Hub.Internal.shutdown_promise hub))
                                  | None ->
                                      Eio.Promise.await
                                        (Hub.Internal.shutdown_promise hub));
                                  Bounded_queue.close queue Shutdown;
                                  `Stop_daemon);
                              (match clock_opt with
                              | Some clock ->
                                  Eio.Fiber.fork_daemon ~sw:stream_sw (fun () ->
                                      let rec hb_loop () =
                                        Eio.Time.sleep clock
                                          cfg.heartbeat_interval_s;
                                        Bounded_queue.push queue `Heartbeat;
                                        hb_loop ()
                                      in
                                      hb_loop ())
                              | None -> ());
                              let rec drain () =
                                match Bounded_queue.pop queue with
                                | `Shutdown | `Closed | `Slow_consumer -> ()
                                | `Item `Heartbeat ->
                                    if write_raw Sse.heartbeat_comment then
                                      drain ()
                                | `Item (`Event ev) ->
                                    if Hashtbl.mem seen_replayed ev.id then (
                                      Hashtbl.remove seen_replayed ev.id;
                                      drain ())
                                    else if write_raw (sse_event_frame ev) then
                                      drain ()
                              in
                              drain ())))))

let ws_json_event (ev : event) =
  Yojson.Safe.to_string
    (`Assoc
       [
         ("type", `String "event");
         ("channel", `String ev.channel);
         ("id", `String ev.id);
         ("event", `String ev.event_name);
         ("data", ev.data_json);
       ])

let ws_json_ack ~typ ~channel =
  Yojson.Safe.to_string
    (`Assoc [ ("type", `String typ); ("channel", `String channel) ])

let ws_json_error ?channel ~code ~message () =
  let fields =
    [
      ("type", `String "error");
      ("code", `String code);
      ("message", `String message);
    ]
    @ match channel with Some c -> [ ("channel", `String c) ] | None -> []
  in
  Yojson.Safe.to_string (`Assoc fields)

let ws_text_frame payload =
  Ws.encode_frame
    { fin = true; opcode = Ws.Text; masked = false; mask_key = None; payload }

let ws_ping_frame payload =
  Ws.encode_frame
    { fin = true; opcode = Ws.Ping; masked = false; mask_key = None; payload }

let ws_pong_frame payload =
  Ws.encode_frame
    { fin = true; opcode = Ws.Pong; masked = false; mask_key = None; payload }

exception Ws_conn_done

let websocket ~hub ?(initial_channels = []) ~principal req =
  let cfg = Hub.Internal.config hub in
  let auth = Hub.Internal.authorizer hub in
  match
    Ws.validate_handshake ~trusted_proxies:cfg.trusted_proxies
      ~allowed_origins:cfg.allowed_origins req
  with
  | Error Ws.Not_get_method ->
      json_error_response Status.method_not_allowed ~code:"method_not_allowed"
        ~message:"WebSocket upgrades require HTTP GET"
  | Error Ws.Missing_upgrade_headers ->
      json_error_response Status.upgrade_required ~code:"upgrade_required"
        ~message:"Missing WebSocket upgrade headers"
      |> Response.with_header "Upgrade" "websocket"
  | Error (Ws.Unsupported_version v) ->
      json_error_response Status.upgrade_required ~code:"unsupported_version"
        ~message:(Printf.sprintf "Unsupported Sec-WebSocket-Version %S" v)
      |> Response.with_header "Sec-WebSocket-Version" "13"
  | Error Ws.Invalid_websocket_key ->
      json_error_response Status.bad_request ~code:"invalid_websocket_key"
        ~message:"Invalid or missing Sec-WebSocket-Key header"
  | Error Ws.Missing_origin ->
      json_error_response Status.forbidden ~code:"missing_origin"
        ~message:"WebSocket upgrades require a valid Origin header"
  | Error (Ws.Forbidden_origin { observed; _ }) ->
      json_error_response Status.forbidden ~code:"forbidden_origin"
        ~message:(Printf.sprintf "Origin %S is not permitted" observed)
  | Ok accept_key -> (
      if List.length initial_channels > cfg.max_channels_per_connection then
        json_error_response Status.bad_request ~code:"channel_limit"
          ~message:"Too many initial channels requested"
      else
        let rec check_initial acc = function
          | [] -> Ok (List.rev acc)
          | raw_ch :: rest -> (
              match Channel.validate_name raw_ch with
              | Error msg ->
                  Error
                    (json_error_response Status.bad_request
                       ~code:"invalid_channel" ~message:msg)
              | Ok valid_ch -> (
                  let ch = Channel.name_to_string valid_ch in
                  match auth ~principal ~channel:ch ~request:req with
                  | `Deny msg ->
                      Error
                        (json_error_response Status.forbidden ~code:"forbidden"
                           ~message:msg)
                  | `Allow -> check_initial (ch :: acc) rest))
        in
        match check_initial [] initial_channels with
        | Error resp -> resp
        | Ok validated_initial ->
            let headers =
              Headers.of_list
                [
                  ("Upgrade", "websocket");
                  ("Connection", "Upgrade");
                  ("Sec-WebSocket-Accept", accept_key);
                ]
            in
            let broker = Hub.Internal.broker hub in
            Response.upgrade ~headers (fun ~sw:_ ~clock ~stop ~input ~output ->
                Hub.Internal.incr_ws hub;
                let write_mu = Eio.Mutex.create () in
                let close_sent = Atomic.make false in
                let subs_mu = Eio.Mutex.create () in
                let subs : (string, Broker.subscription) Hashtbl.t =
                  Hashtbl.create 8
                in
                let unsubscribe_all () =
                  let all =
                    Eio.Mutex.use_rw ~protect:true subs_mu (fun () ->
                        let list =
                          Hashtbl.fold (fun _ s acc -> s :: acc) subs []
                        in
                        Hashtbl.clear subs;
                        list)
                  in
                  List.iter
                    (fun sub ->
                      broker.unsubscribe sub;
                      Hub.Internal.decr_sub hub)
                    all
                in
                let send_raw raw =
                  Eio.Mutex.lock write_mu;
                  Fun.protect
                    ~finally:(fun () -> Eio.Mutex.unlock write_mu)
                    (fun () ->
                      Eio.Buf_write.string output raw;
                      Eio.Buf_write.flush output)
                in
                let send_close_once ?reason code =
                  if Atomic.compare_and_set close_sent false true then
                    try send_raw (Ws.encode_close ?reason code) with _ -> ()
                in
                Fun.protect
                  ~finally:(fun () ->
                    Eio.Cancel.protect (fun () ->
                        unsubscribe_all ();
                        Hub.Internal.decr_ws hub))
                  (fun () ->
                    if
                      Hub.Internal.is_shutdown hub
                      || Eio.Promise.is_resolved stop
                    then send_close_once ~reason:"server_shutdown" 1001
                    else
                      try
                        Eio.Switch.run (fun conn_sw ->
                            let queue =
                              Bounded_queue.create ~hub
                                ~max_depth:cfg.max_queue_depth
                                ~policy:cfg.backpressure
                            in
                            let last_pong_s =
                              Atomic.make (Eio.Time.now clock)
                            in
                            let fail_conn () =
                              Eio.Switch.fail conn_sw Ws_conn_done
                            in
                            let subscribe_channel ~channel ~last_event_id =
                              let already =
                                Eio.Mutex.use_rw ~protect:true subs_mu
                                  (fun () -> Hashtbl.mem subs channel)
                              in
                              if already then
                                Bounded_queue.push queue
                                  (ws_text_frame
                                     (ws_json_ack ~typ:"subscribed" ~channel))
                              else
                                let count =
                                  Eio.Mutex.use_rw ~protect:true subs_mu
                                    (fun () -> Hashtbl.length subs)
                                in
                                if count >= cfg.max_channels_per_connection then
                                  Bounded_queue.push queue
                                    (ws_text_frame
                                       (ws_json_error ~channel
                                          ~code:"channel_limit"
                                          ~message:
                                            "Maximum channels per connection \
                                             reached"
                                          ()))
                                else
                                  let seen : (string, unit) Hashtbl.t =
                                    Hashtbl.create 16
                                  in
                                  let buffering = ref true in
                                  let slow_closed = ref false in
                                  let buffered_live : event Queue.t =
                                    Queue.create ()
                                  in
                                  let seen_mu = Stdlib.Mutex.create () in
                                  match
                                    broker.subscribe ~sw:conn_sw ~channel
                                      ~on_event:(fun ev ->
                                        let action =
                                          Stdlib.Mutex.protect seen_mu
                                            (fun () ->
                                              if !slow_closed then `Ignore
                                              else if !buffering then
                                                if
                                                  Queue.length buffered_live
                                                  >= cfg.max_queue_depth
                                                then (
                                                  match cfg.backpressure with
                                                  | Hub.Drop_oldest ->
                                                      ignore
                                                        (Queue.take_opt
                                                           buffered_live);
                                                      Hub.Internal.incr_dropped
                                                        hub;
                                                      Queue.add ev buffered_live;
                                                      `Buffered
                                                  | Hub.Disconnect_slow_consumer
                                                    ->
                                                      Queue.clear buffered_live;
                                                      slow_closed := true;
                                                      Hub.Internal
                                                      .incr_slow_disconnect hub;
                                                      `Disconnect_slow)
                                                else (
                                                  Queue.add ev buffered_live;
                                                  `Buffered)
                                              else if Hashtbl.mem seen ev.id
                                              then (
                                                Hashtbl.remove seen ev.id;
                                                `Ignore)
                                              else `Push_now)
                                        in
                                        match action with
                                        | `Buffered | `Ignore -> ()
                                        | `Push_now ->
                                            Bounded_queue.push queue
                                              (ws_text_frame (ws_json_event ev))
                                        | `Disconnect_slow ->
                                            Bounded_queue.close queue
                                              Slow_consumer)
                                  with
                                  | Error msg ->
                                      Bounded_queue.push queue
                                        (ws_text_frame
                                           (ws_json_error ~channel
                                              ~code:"broker_error" ~message:msg
                                              ()))
                                  | Ok sub ->
                                      Eio.Mutex.use_rw ~protect:true subs_mu
                                        (fun () ->
                                          Hashtbl.replace subs channel sub);
                                      Hub.Internal.incr_sub hub;
                                      Bounded_queue.push queue
                                        (ws_text_frame
                                           (ws_json_ack ~typ:"subscribed"
                                              ~channel));
                                      (match last_event_id with
                                      | Some lid
                                        when String.length (String.trim lid) > 0
                                        -> (
                                          match
                                            broker.replay_since ~channel
                                              ~last_event_id:(String.trim lid)
                                              ~limit:cfg.replay_limit
                                          with
                                          | Ok evs ->
                                              List.iter
                                                (fun (ev : event) ->
                                                  let keep =
                                                    Stdlib.Mutex.protect seen_mu
                                                      (fun () ->
                                                        if !slow_closed then
                                                          false
                                                        else (
                                                          Hashtbl.replace seen
                                                            ev.id ();
                                                          true))
                                                  in
                                                  if keep then
                                                    Bounded_queue.push queue
                                                      (ws_text_frame
                                                         (ws_json_event ev)))
                                                evs
                                          | Error _ -> ())
                                      | _ -> ());
                                      let rec drain_buffered () =
                                        let batch =
                                          Stdlib.Mutex.protect seen_mu
                                            (fun () ->
                                              if !slow_closed then (
                                                buffering := false;
                                                Queue.clear buffered_live;
                                                None)
                                              else if
                                                Queue.is_empty buffered_live
                                              then (
                                                buffering := false;
                                                None)
                                              else
                                                let items = ref [] in
                                                while
                                                  not
                                                    (Queue.is_empty
                                                       buffered_live)
                                                do
                                                  let ev =
                                                    Queue.take buffered_live
                                                  in
                                                  if Hashtbl.mem seen ev.id then
                                                    Hashtbl.remove seen ev.id
                                                  else items := ev :: !items
                                                done;
                                                Some (List.rev !items))
                                        in
                                        match batch with
                                        | None -> ()
                                        | Some evs ->
                                            List.iter
                                              (fun (ev : event) ->
                                                Bounded_queue.push queue
                                                  (ws_text_frame
                                                     (ws_json_event ev)))
                                              evs;
                                            drain_buffered ()
                                      in
                                      drain_buffered ()
                            in
                            let unsubscribe_channel ~channel =
                              let removed_opt =
                                Eio.Mutex.use_rw ~protect:true subs_mu
                                  (fun () ->
                                    let opt = Hashtbl.find_opt subs channel in
                                    Hashtbl.remove subs channel;
                                    opt)
                              in
                              (match removed_opt with
                              | None -> ()
                              | Some sub ->
                                  broker.unsubscribe sub;
                                  Hub.Internal.decr_sub hub);
                              Bounded_queue.push queue
                                (ws_text_frame
                                   (ws_json_ack ~typ:"unsubscribed" ~channel))
                            in
                            List.iter
                              (fun ch ->
                                subscribe_channel ~channel:ch
                                  ~last_event_id:None)
                              validated_initial;
                            (* Shutdown watcher *)
                            Eio.Fiber.fork_daemon ~sw:conn_sw (fun () ->
                                Eio.Fiber.first
                                  (fun () -> Eio.Promise.await stop)
                                  (fun () ->
                                    Eio.Promise.await
                                      (Hub.Internal.shutdown_promise hub));
                                send_close_once ~reason:"server_shutdown" 1001;
                                Bounded_queue.close queue Shutdown;
                                fail_conn ();
                                `Stop_daemon);
                            (* Heartbeat Ping/Pong liveness fiber *)
                            Eio.Fiber.fork_daemon ~sw:conn_sw (fun () ->
                                let rec hb_loop () =
                                  Eio.Time.sleep clock cfg.heartbeat_interval_s;
                                  let ping_sent = Eio.Time.now clock in
                                  (try send_raw (ws_ping_frame "hb") with
                                  | Eio.Cancel.Cancelled _ as exn -> raise exn
                                  | _ -> fail_conn ());
                                  Eio.Time.sleep clock cfg.pong_timeout_s;
                                  if Atomic.get last_pong_s < ping_sent then (
                                    send_close_once ~reason:"pong_timeout" 1001;
                                    Bounded_queue.close queue Closed;
                                    fail_conn ();
                                    `Stop_daemon)
                                  else hb_loop ()
                                in
                                hb_loop ());
                            (* Bounded outbound writer fiber *)
                            Eio.Fiber.fork ~sw:conn_sw (fun () ->
                                let rec write_loop () =
                                  match Bounded_queue.pop queue with
                                  | `Item raw -> (
                                      try
                                        send_raw raw;
                                        write_loop ()
                                      with
                                      | Eio.Cancel.Cancelled _ as exn ->
                                          raise exn
                                      | _ -> fail_conn ())
                                  | `Slow_consumer ->
                                      send_close_once ~reason:"slow_consumer"
                                        1013;
                                      fail_conn ()
                                  | `Shutdown | `Closed -> fail_conn ()
                                in
                                write_loop ());
                            (* Reader fiber *)
                            let handle_client_text text =
                              if not (Ws.is_valid_utf8 text) then (
                                send_close_once ~reason:"invalid_utf8" 1007;
                                Bounded_queue.close queue Closed;
                                fail_conn ())
                              else
                                match Yojson.Safe.from_string text with
                                | exception Yojson.Json_error _ ->
                                    Bounded_queue.push queue
                                      (ws_text_frame
                                         (ws_json_error ~code:"invalid_json"
                                            ~message:
                                              "Expected valid JSON object"
                                            ()))
                                | `Assoc fields -> (
                                    match List.assoc_opt "type" fields with
                                    | Some (`String "subscribe") -> (
                                        match
                                          List.assoc_opt "channel" fields
                                        with
                                        | Some (`String raw_ch) -> (
                                            let last_event_id =
                                              match
                                                List.assoc_opt "lastEventId"
                                                  fields
                                              with
                                              | Some (`String s) -> Some s
                                              | _ -> None
                                            in
                                            match
                                              Channel.validate_name raw_ch
                                            with
                                            | Error msg ->
                                                Bounded_queue.push queue
                                                  (ws_text_frame
                                                     (ws_json_error
                                                        ~channel:raw_ch
                                                        ~code:"invalid_channel"
                                                        ~message:msg ()))
                                            | Ok valid_ch -> (
                                                let ch =
                                                  Channel.name_to_string
                                                    valid_ch
                                                in
                                                match
                                                  auth ~principal ~channel:ch
                                                    ~request:req
                                                with
                                                | `Deny msg ->
                                                    Bounded_queue.push queue
                                                      (ws_text_frame
                                                         (ws_json_error
                                                            ~channel:ch
                                                            ~code:"forbidden"
                                                            ~message:msg ()))
                                                | `Allow ->
                                                    subscribe_channel
                                                      ~channel:ch ~last_event_id
                                                ))
                                        | _ ->
                                            Bounded_queue.push queue
                                              (ws_text_frame
                                                 (ws_json_error
                                                    ~code:"invalid_message"
                                                    ~message:
                                                      "subscribe requires a \
                                                       string channel"
                                                    ())))
                                    | Some (`String "unsubscribe") -> (
                                        match
                                          List.assoc_opt "channel" fields
                                        with
                                        | Some (`String ch) ->
                                            unsubscribe_channel ~channel:ch
                                        | _ ->
                                            Bounded_queue.push queue
                                              (ws_text_frame
                                                 (ws_json_error
                                                    ~code:"invalid_message"
                                                    ~message:
                                                      "unsubscribe requires a \
                                                       string channel"
                                                    ())))
                                    | Some (`String "ping") ->
                                        Bounded_queue.push queue
                                          (ws_text_frame
                                             (Yojson.Safe.to_string
                                                (`Assoc
                                                   [ ("type", `String "pong") ])))
                                    | _ ->
                                        Bounded_queue.push queue
                                          (ws_text_frame
                                             (ws_json_error ~code:"unknown_type"
                                                ~message:
                                                  "Unsupported message type"
                                                ())))
                                | _ ->
                                    Bounded_queue.push queue
                                      (ws_text_frame
                                         (ws_json_error ~code:"invalid_json"
                                            ~message:"Expected JSON object" ()))
                            in
                            let frag_opcode : Ws.opcode option ref = ref None in
                            let frag_buf = Buffer.create 256 in
                            let rec read_loop () =
                              match
                                Ws.read_frame
                                  ~max_payload_bytes:cfg.max_message_bytes input
                              with
                              | Error `Eof ->
                                  Bounded_queue.close queue Closed;
                                  fail_conn ()
                              | Error (`Protocol_error msg) ->
                                  send_close_once ~reason:msg 1002;
                                  Bounded_queue.close queue Closed;
                                  fail_conn ()
                              | Error (`Message_too_big _) ->
                                  send_close_once ~reason:"message_too_big" 1009;
                                  Bounded_queue.close queue Closed;
                                  fail_conn ()
                              | Ok f -> (
                                  if not f.masked then (
                                    send_close_once
                                      ~reason:"client_frame_must_be_masked" 1002;
                                    Bounded_queue.close queue Closed;
                                    fail_conn ())
                                  else
                                    match f.opcode with
                                    | Ws.Ping ->
                                        (try
                                           send_raw (ws_pong_frame f.payload)
                                         with
                                        | Eio.Cancel.Cancelled _ as exn ->
                                            raise exn
                                        | _ -> fail_conn ());
                                        read_loop ()
                                    | Ws.Pong ->
                                        Atomic.set last_pong_s
                                          (Eio.Time.now clock);
                                        read_loop ()
                                    | Ws.Close ->
                                        send_close_once ~reason:"normal" 1000;
                                        Bounded_queue.close queue Closed;
                                        fail_conn ()
                                    | Ws.Text | Ws.Binary ->
                                        if Option.is_some !frag_opcode then (
                                          send_close_once
                                            ~reason:"interleaved_data_frame"
                                            1002;
                                          Bounded_queue.close queue Closed;
                                          fail_conn ())
                                        else if f.fin then (
                                          (match f.opcode with
                                          | Ws.Text ->
                                              handle_client_text f.payload
                                          | _ ->
                                              Bounded_queue.push queue
                                                (ws_text_frame
                                                   (ws_json_error
                                                      ~code:"unsupported_binary"
                                                      ~message:
                                                        "Binary frames are not \
                                                         supported"
                                                      ())));
                                          read_loop ())
                                        else (
                                          frag_opcode := Some f.opcode;
                                          Buffer.clear frag_buf;
                                          Buffer.add_string frag_buf f.payload;
                                          read_loop ())
                                    | Ws.Continuation -> (
                                        match !frag_opcode with
                                        | None ->
                                            send_close_once
                                              ~reason:"unexpected_continuation"
                                              1002;
                                            Bounded_queue.close queue Closed;
                                            fail_conn ()
                                        | Some orig_op ->
                                            if
                                              Buffer.length frag_buf
                                              + String.length f.payload
                                              > cfg.max_message_bytes
                                            then (
                                              send_close_once
                                                ~reason:"message_too_big" 1009;
                                              Bounded_queue.close queue Closed;
                                              fail_conn ())
                                            else (
                                              Buffer.add_string frag_buf
                                                f.payload;
                                              if f.fin then (
                                                let assembled =
                                                  Buffer.contents frag_buf
                                                in
                                                Buffer.clear frag_buf;
                                                frag_opcode := None;
                                                (match orig_op with
                                                | Ws.Text ->
                                                    handle_client_text assembled
                                                | _ ->
                                                    Bounded_queue.push queue
                                                      (ws_text_frame
                                                         (ws_json_error
                                                            ~code:
                                                              "unsupported_binary"
                                                            ~message:
                                                              "Binary frames \
                                                               are not \
                                                               supported"
                                                            ())));
                                                read_loop ())
                                              else read_loop ())))
                            in
                            read_loop ())
                      with Ws_conn_done -> ())))
