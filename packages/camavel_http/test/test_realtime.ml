(* MIT License. Tests for Camavel_http.Realtime (SSE, RFC 6455 WebSocket, Hub, CSWSH, Backpressure). *)

open Camavel_http

let test_principal ?verified_at id_str email : Session.Principal.t =
  let user_id =
    match Camavel_shared.Ids.User_id.of_string id_str with
    | Ok u -> u
    | Error _ -> failwith "invalid test user_id"
  in
  { user_id; email; email_verified_at = verified_at }

let alice =
  test_principal ~verified_at:"2026-12-07T00:00:00Z"
    "11111111-1111-4111-8111-111111111111" "alice@camavel.test"

let with_test_server ?(idle_keepalive_timeout_s = 2.0) ~sw ~net ~clock handler f
    =
  let listen_sock =
    Eio.Net.listen net ~sw ~backlog:32 ~reuse_addr:true
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listen_sock with
    | `Tcp (_, p) -> p
    | _ -> failwith "expected tcp listening socket"
  in
  let stop_p, stop_u = Eio.Promise.create () in
  let stop_once = Atomic.make false in
  let trigger_stop () =
    if Atomic.compare_and_set stop_once false true then
      Eio.Promise.resolve stop_u ()
  in
  let ready_p, ready_u = Eio.Promise.create () in
  let config =
    {
      Server.Config.default with
      shutdown_drain_s = 1.0;
      idle_keepalive_timeout_s;
    }
  in
  Eio.Switch.run (fun srv_sw ->
      Eio.Fiber.fork ~sw:srv_sw (fun () ->
          Server.serve_socket ~sw:srv_sw ~clock ~config ~socket:listen_sock
            ~stop:stop_p
            ~on_ready:(fun () -> Eio.Promise.resolve ready_u ())
            handler);
      Eio.Promise.await ready_p;
      Fun.protect ~finally:trigger_stop (fun () -> f ~port ~trigger_stop))

let read_http_response_head reader =
  let status_line = Eio.Buf_read.line reader in
  let rec read_headers acc =
    let line = Eio.Buf_read.line reader in
    if String.length line = 0 then List.rev acc
    else
      match String.index_opt line ':' with
      | Some idx ->
          let k =
            String.lowercase_ascii (String.trim (String.sub line 0 idx))
          in
          let v =
            String.trim
              (String.sub line (idx + 1) (String.length line - idx - 1))
          in
          read_headers ((k, v) :: acc)
      | None -> read_headers acc
  in
  (status_line, read_headers [])

let read_chunked_piece reader =
  let rec read_size () =
    let line = String.trim (Eio.Buf_read.line reader) in
    if String.length line = 0 then read_size ()
    else
      let hex =
        match String.index_opt line ';' with
        | Some i -> String.sub line 0 i
        | None -> line
      in
      int_of_string ("0x" ^ String.trim hex)
  in
  let size = read_size () in
  if size = 0 then None
  else
    let data = Eio.Buf_read.take size reader in
    ignore (Eio.Buf_read.line reader);
    Some data

let wait_until ~clock ~timeout_s pred =
  let deadline = Eio.Time.now clock +. timeout_s in
  let rec loop () =
    if pred () then true
    else if Eio.Time.now clock >= deadline then false
    else (
      Eio.Time.sleep clock 0.01;
      loop ())
  in
  loop ()

let masked_client_frame ?(fin = true) ~opcode payload =
  Realtime.Ws.encode_frame
    { fin; opcode; masked = true; mask_key = Some "\x37\xfa\x21\x3d"; payload }

(* ------------------------------------------------------------------ *)
(* Suite 1: Sse_streaming_and_replay                                   *)
(* ------------------------------------------------------------------ *)

let test_sse_frame_encoding () =
  let encoded =
    Realtime.Sse.encode_frame
      {
        id = Some "evt-1";
        event = Some "post.updated";
        data = "line1\r\nline2\nline3\rline4";
        retry_ms = Some 3000;
      }
  in
  Alcotest.(check string)
    "multi-line split"
    "id: evt-1\n\
     event: post.updated\n\
     retry: 3000\n\
     data: line1\n\
     data: line2\n\
     data: line3\n\
     data: line4\n\n"
    encoded;
  Alcotest.(check string)
    "heartbeat comment" ": keep-alive\n\n" Realtime.Sse.heartbeat_comment;
  let raises_invalid f =
    try
      ignore (f ());
      false
    with Invalid_argument _ -> true
  in
  Alcotest.(check bool)
    "reject CR/LF in id" true
    (raises_invalid (fun () ->
         Realtime.Sse.encode_frame
           { id = Some "a\nb"; event = None; data = "ok"; retry_ms = None }));
  Alcotest.(check bool)
    "reject CR/LF in event" true
    (raises_invalid (fun () ->
         Realtime.Sse.encode_frame
           { id = None; event = Some "a\rb"; data = "ok"; retry_ms = None }))

let test_sse_live_streaming_replay_auth_and_drain () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let broker = Realtime.Broker.in_memory ~replay_buffer_size:32 () in
  let hub =
    Realtime.Hub.create ~broker
      ~config:
        {
          Realtime.Hub.default_config with
          heartbeat_interval_s = 0.05;
          pong_timeout_s = 0.2;
        }
      ~authorizer:(fun ~principal:_ ~channel ~request:_ ->
        if String.starts_with ~prefix:"posts:" channel then `Allow
        else `Deny "channel forbidden")
      ()
  in
  let handler req =
    let channel =
      Option.value ~default:"posts:42" (Request.query_param req "channel")
    in
    Realtime.sse ~hub ~channel ~principal:alice req
  in
  with_test_server ~sw ~net ~clock handler (fun ~port ~trigger_stop ->
      (* 1. Denied channel returns 403 before opening stream *)
      Eio.Switch.run (fun c_sw ->
          let sock =
            Eio.Net.connect ~sw:c_sw net
              (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
          in
          Eio.Flow.copy_string
            "GET /sse?channel=admin:secret HTTP/1.1\r\n\
             Host: 127.0.0.1\r\n\
             Connection: close\r\n\
             \r\n"
            sock;
          let r = Eio.Buf_read.of_flow ~max_size:65536 sock in
          let status_line, _ = read_http_response_head r in
          Alcotest.(check bool)
            "403 status on denied channel" true
            (String.starts_with ~prefix:"HTTP/1.1 403" status_line));

      (* 2. Streaming flush + heartbeat + disconnect cleanup *)
      Eio.Switch.run (fun c_sw ->
          let sock =
            Eio.Net.connect ~sw:c_sw net
              (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
          in
          Eio.Flow.copy_string
            "GET /sse?channel=posts:42 HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n" sock;
          let r = Eio.Buf_read.of_flow ~max_size:65536 sock in
          let status_line, hdrs = read_http_response_head r in
          Alcotest.(check bool)
            "200 status" true
            (String.starts_with ~prefix:"HTTP/1.1 200" status_line);
          Alcotest.(check (option string))
            "content-type" (Some "text/event-stream; charset=utf-8")
            (List.assoc_opt "content-type" hdrs);
          Alcotest.(check bool)
            "subscription active" true
            (wait_until ~clock ~timeout_s:1.0 (fun () ->
                 (Realtime.Hub.stats hub).active_sse_connections = 1
                 && (Realtime.Hub.stats hub).active_subscriptions = 1));
          (* Publish event while stream is open and assert immediate chunk arrival *)
          (match
             Realtime.Hub.publish_raw hub ~clock ~channel:"posts:42"
               ~event_name:"post.updated" ~id:"evt_1"
               (`Assoc [ ("title", `String "Hello") ])
           with
          | Ok _ -> ()
          | Error msg -> Alcotest.fail msg);
          let saw_event = ref false in
          let saw_hb = ref false in
          let rec read_loop attempts =
            if (!saw_event && !saw_hb) || attempts <= 0 then ()
            else
              match read_chunked_piece r with
              | None -> ()
              | Some chunk ->
                  if
                    String.starts_with ~prefix:"id: evt_1\n" chunk
                    && String.contains chunk 'H'
                  then saw_event := true;
                  if String.equal chunk Realtime.Sse.heartbeat_comment then
                    saw_hb := true;
                  read_loop (attempts - 1)
          in
          read_loop 10;
          Alcotest.(check bool) "immediate event arrived" true !saw_event;
          Alcotest.(check bool) "heartbeat arrived" true !saw_hb;
          Eio.Flow.close sock);
      Alcotest.(check bool)
        "sse disconnected cleanly" true
        (wait_until ~clock ~timeout_s:1.5 (fun () ->
             let st = Realtime.Hub.stats hub in
             st.active_sse_connections = 0 && st.active_subscriptions = 0));

      (* 3. Last-Event-ID replay + SIGTERM graceful drain *)
      ignore
        (Realtime.Hub.publish_raw hub ~clock ~channel:"posts:42"
           ~event_name:"post.updated" ~id:"evt_2"
           (`Assoc [ ("n", `Int 2) ]));
      ignore
        (Realtime.Hub.publish_raw hub ~clock ~channel:"posts:42"
           ~event_name:"post.updated" ~id:"evt_3"
           (`Assoc [ ("n", `Int 3) ]));
      Eio.Switch.run (fun c_sw ->
          let sock =
            Eio.Net.connect ~sw:c_sw net
              (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
          in
          Eio.Flow.copy_string
            "GET /sse?channel=posts:42 HTTP/1.1\r\n\
             Host: 127.0.0.1\r\n\
             Last-Event-ID: evt_1\r\n\
             \r\n"
            sock;
          let r = Eio.Buf_read.of_flow ~max_size:65536 sock in
          let _status, _hdrs = read_http_response_head r in
          let c1 = Option.value ~default:"" (read_chunked_piece r) in
          let c2 = Option.value ~default:"" (read_chunked_piece r) in
          Alcotest.(check bool)
            "replayed evt_2" true
            (String.starts_with ~prefix:"id: evt_2\n" c1);
          Alcotest.(check bool)
            "replayed evt_3" true
            (String.starts_with ~prefix:"id: evt_3\n" c2);
          trigger_stop ();
          (* Drain terminates stream cleanly *)
          let rec drain_eof n =
            if n <= 0 then false
            else
              match read_chunked_piece r with
              | None -> true
              | Some _ -> drain_eof (n - 1)
              | exception End_of_file -> true
              | exception Eio.Io (Eio.Net.E (Connection_reset _), _) -> true
          in
          Alcotest.(check bool) "stream closed on stop" true (drain_eof 10));
      Alcotest.(check bool)
        "zero sse connections after drain" true
        (wait_until ~clock ~timeout_s:1.5 (fun () ->
             (Realtime.Hub.stats hub).active_sse_connections = 0)))

(* ------------------------------------------------------------------ *)
(* Suite 2: Websocket_rfc6455_and_cswsh                                *)
(* ------------------------------------------------------------------ *)

let test_ws_accept_key_and_qcheck () =
  (* RFC 6455 Section 4.2.2 vector *)
  Alcotest.(check string)
    "RFC 6455 accept vector" "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="
    (Realtime.Ws.compute_accept_key "dGhlIHNhbXBsZSBub25jZQ==");

  let gen_opcode =
    QCheck2.Gen.oneof_list
      [
        Realtime.Ws.Continuation;
        Realtime.Ws.Text;
        Realtime.Ws.Binary;
        Realtime.Ws.Close;
        Realtime.Ws.Ping;
        Realtime.Ws.Pong;
      ]
  in
  let gen_frame =
    let open QCheck2.Gen in
    let* opcode = gen_opcode in
    let is_ctrl =
      match opcode with Realtime.Ws.Close | Ping | Pong -> true | _ -> false
    in
    let* fin = if is_ctrl then return true else bool in
    let* masked = bool in
    let* payload_len =
      if is_ctrl then int_range 0 125
      else oneof_weighted [ (4, int_range 0 125); (2, int_range 126 512) ]
    in
    let* payload = string_size ~gen:char (return payload_len) in
    let* mask_key =
      if masked then
        let+ mk = string_size ~gen:char (return 4) in
        Some mk
      else return None
    in
    return { Realtime.Ws.fin; opcode; masked; mask_key; payload }
  in
  let prop =
    QCheck2.Test.make ~count:500 ~name:"ws_frame_roundtrip" gen_frame (fun f ->
        let wire = Realtime.Ws.encode_frame f in
        let reader = Eio.Buf_read.of_string wire in
        match Realtime.Ws.read_frame ~max_payload_bytes:65_536 reader with
        | Ok decoded ->
            decoded.fin = f.fin && decoded.opcode = f.opcode
            && decoded.masked = f.masked
            && decoded.mask_key = f.mask_key
            && String.equal decoded.payload f.payload
            && Eio.Buf_read.at_end_of_input reader
        | Error _ -> false)
  in
  QCheck2.Test.check_exn prop;
  let payload = String.make 300_000 'x' in
  let wire =
    Realtime.Ws.encode_frame
      { fin = true; opcode = Text; masked = false; mask_key = None; payload }
  in
  let reader =
    Eio.Buf_read.of_flow ~max_size:262144 (Eio.Flow.string_source wire)
  in
  let frame =
    Result.get_ok (Realtime.Ws.read_frame ~max_payload_bytes:400_000 reader)
  in
  Alcotest.(check int)
    "large allowed frame" 300_000
    (String.length frame.payload)

let test_ws_origin_cswsh_unit () =
  let base_headers =
    [
      ("Host", "app.test");
      ("Connection", "Upgrade");
      ("Upgrade", "websocket");
      ("Sec-WebSocket-Version", "13");
      ("Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ==");
    ]
  in
  let req_missing =
    Request.make ~headers:base_headers ~meth:Method.GET ~target:"/ws" ()
  in
  (match
     Realtime.Ws.validate_handshake ~trusted_proxies:Trusted_proxy.none
       ~allowed_origins:[] req_missing
   with
  | Error Realtime.Ws.Missing_origin -> ()
  | _ -> Alcotest.fail "expected Missing_origin");

  let req_evil =
    Request.make
      ~headers:(("Origin", "https://evil.test") :: base_headers)
      ~meth:Method.GET ~target:"/ws" ()
  in
  (match
     Realtime.Ws.validate_handshake ~trusted_proxies:Trusted_proxy.none
       ~allowed_origins:[] req_evil
   with
  | Error (Realtime.Ws.Forbidden_origin _) -> ()
  | _ -> Alcotest.fail "expected Forbidden_origin for cross-site origin");

  let req_null =
    Request.make
      ~headers:(("Origin", "null") :: base_headers)
      ~meth:Method.GET ~target:"/ws" ()
  in
  (match
     Realtime.Ws.validate_handshake ~trusted_proxies:Trusted_proxy.none
       ~allowed_origins:[] req_null
   with
  | Error (Realtime.Ws.Forbidden_origin _) -> ()
  | _ -> Alcotest.fail "expected Forbidden_origin for null origin");

  let req_proxied =
    Request.make ~client_addr:"127.0.0.1:44444"
      ~headers:
        (("Origin", "https://app.test")
        :: ("X-Forwarded-Proto", "https")
        :: ("X-Forwarded-Host", "app.test")
        :: base_headers)
      ~meth:Method.GET ~target:"/ws" ()
  in
  match
    Realtime.Ws.validate_handshake ~trusted_proxies:Trusted_proxy.loopback_only
      ~allowed_origins:[] req_proxied
  with
  | Ok accept ->
      Alcotest.(check string)
        "proxied valid handshake" "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=" accept
  | Error _ -> Alcotest.fail "expected valid proxied handshake"

let ws_connect_handshake ~sw ~net ~port ?(origin = "http://127.0.0.1")
    ?(path = "/ws") () =
  let sock =
    Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  in
  let req =
    Printf.sprintf
      "GET %s HTTP/1.1\r\n\
       Host: 127.0.0.1:%d\r\n\
       Origin: %s:%d\r\n\
       Connection: Upgrade\r\n\
       Upgrade: websocket\r\n\
       Sec-WebSocket-Version: 13\r\n\
       Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\
       \r\n"
      path port origin port
  in
  Eio.Flow.copy_string req sock;
  let reader = Eio.Buf_read.of_flow ~max_size:262_144 sock in
  let status_line, hdrs = read_http_response_head reader in
  (sock, reader, status_line, hdrs)

let decode_close_code payload =
  if String.length payload < 2 then -1
  else (Char.code payload.[0] lsl 8) lor Char.code payload.[1]

let test_ws_live_protocol_and_backpressure () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let hub =
    Realtime.Hub.create
      ~config:
        {
          Realtime.Hub.default_config with
          max_queue_depth = 3;
          backpressure = Realtime.Hub.Disconnect_slow_consumer;
          max_message_bytes = 256;
          heartbeat_interval_s = 10.0;
          pong_timeout_s = 5.0;
        }
      ~authorizer:(fun ~principal:_ ~channel ~request:_ ->
        if String.starts_with ~prefix:"posts:" channel then `Allow
        else `Deny "nope")
      ()
  in
  let handler req = Realtime.websocket ~hub ~principal:alice req in
  with_test_server ~sw ~net ~clock handler (fun ~port ~trigger_stop ->
      (* 1. Cross-site Origin rejected with HTTP 403 *)
      Eio.Switch.run (fun c_sw ->
          let sock, _r, status_line, _hdrs =
            ws_connect_handshake ~sw:c_sw ~net ~port ~origin:"https://evil.test"
              ()
          in
          Alcotest.(check bool)
            "403 CSWSH" true
            (String.starts_with ~prefix:"HTTP/1.1 403" status_line);
          Eio.Flow.close sock);

      (* 2. Valid 101 + fragmented subscribe + Ping/Pong + clean close *)
      Eio.Switch.run (fun c_sw ->
          let sock, reader, status_line, hdrs =
            ws_connect_handshake ~sw:c_sw ~net ~port ()
          in
          Alcotest.(check bool)
            "101 Switching Protocols" true
            (String.starts_with ~prefix:"HTTP/1.1 101" status_line);
          Alcotest.(check (option string))
            "Sec-WebSocket-Accept" (Some "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=")
            (List.assoc_opt "sec-websocket-accept" hdrs);
          (* Fragmented subscribe message *)
          Eio.Flow.copy_string
            (masked_client_frame ~fin:false ~opcode:Realtime.Ws.Text
               "{\"type\":\"subscribe\",")
            sock;
          Eio.Flow.copy_string
            (masked_client_frame ~fin:true ~opcode:Realtime.Ws.Continuation
               "\"channel\":\"posts:42\"}")
            sock;
          (match Realtime.Ws.read_frame ~max_payload_bytes:4096 reader with
          | Ok f ->
              Alcotest.(check bool) "subscribed ack" true (f.opcode = Text);
              let json = Yojson.Safe.from_string f.payload in
              let open Yojson.Safe.Util in
              Alcotest.(check string)
                "type" "subscribed"
                (json |> member "type" |> to_string);
              Alcotest.(check string)
                "channel" "posts:42"
                (json |> member "channel" |> to_string)
          | Error _ -> Alcotest.fail "expected subscribed ack");
          (* Client Ping -> Server Pong *)
          Eio.Flow.copy_string
            (masked_client_frame ~fin:true ~opcode:Realtime.Ws.Ping "hi")
            sock;
          (match Realtime.Ws.read_frame ~max_payload_bytes:4096 reader with
          | Ok f ->
              Alcotest.(check bool) "pong opcode" true (f.opcode = Pong);
              Alcotest.(check string) "pong payload" "hi" f.payload
          | Error _ -> Alcotest.fail "expected pong");
          Eio.Flow.copy_string
            (masked_client_frame ~fin:true ~opcode:Realtime.Ws.Close "\x03\xe8")
            sock;
          Eio.Flow.close sock);

      (* 3. Unmasked client frame -> Close 1002 *)
      Eio.Switch.run (fun c_sw ->
          let sock, reader, _, _ =
            ws_connect_handshake ~sw:c_sw ~net ~port ()
          in
          Eio.Flow.copy_string
            (Realtime.Ws.encode_frame
               {
                 fin = true;
                 opcode = Text;
                 masked = false;
                 mask_key = None;
                 payload = "{}";
               })
            sock;
          (match Realtime.Ws.read_frame ~max_payload_bytes:4096 reader with
          | Ok f when f.opcode = Close ->
              Alcotest.(check int)
                "1002 unmasked" 1002
                (decode_close_code f.payload)
          | _ -> Alcotest.fail "expected Close 1002");
          Eio.Flow.close sock);

      (* 4. Invalid UTF-8 -> Close 1007 *)
      Eio.Switch.run (fun c_sw ->
          let sock, reader, _, _ =
            ws_connect_handshake ~sw:c_sw ~net ~port ()
          in
          Eio.Flow.copy_string
            (masked_client_frame ~fin:true ~opcode:Text "\xff\xfe\xfd")
            sock;
          (match Realtime.Ws.read_frame ~max_payload_bytes:4096 reader with
          | Ok f when f.opcode = Close ->
              Alcotest.(check int)
                "1007 invalid utf8" 1007
                (decode_close_code f.payload)
          | _ -> Alcotest.fail "expected Close 1007");
          Eio.Flow.close sock);

      (* 5. Oversized payload > max_message_bytes (256) -> Close 1009 *)
      Eio.Switch.run (fun c_sw ->
          let sock, reader, _, _ =
            ws_connect_handshake ~sw:c_sw ~net ~port ()
          in
          Eio.Flow.copy_string
            (masked_client_frame ~fin:true ~opcode:Text (String.make 400 'x'))
            sock;
          (match Realtime.Ws.read_frame ~max_payload_bytes:4096 reader with
          | Ok f when f.opcode = Close ->
              Alcotest.(check int)
                "1009 too big" 1009
                (decode_close_code f.payload)
          | _ -> Alcotest.fail "expected Close 1009");
          Eio.Flow.close sock);

      Eio.Switch.run (fun c_sw ->
          for i = 0 to 6 do
            ignore
              (Result.get_ok
                 (Realtime.Hub.publish_raw hub ~clock ~channel:"posts:replay"
                    ~event_name:"history" ~id:(string_of_int i) (`Int i)))
          done;
          let sock, reader, _, _ =
            ws_connect_handshake ~sw:c_sw ~net ~port ()
          in
          Eio.Flow.copy_string
            (masked_client_frame ~fin:true ~opcode:Text
               {|{"type":"subscribe","channel":"posts:replay","lastEventId":"0"}|})
            sock;
          for i = 0 to 6 do
            match Realtime.Ws.read_frame ~max_payload_bytes:4096 reader with
            | Ok { opcode = Text; payload; _ } ->
                Alcotest.(check string)
                  "ordered replay"
                  (if i = 0 then "subscribed" else string_of_int i)
                  Yojson.Safe.Util.(
                    Yojson.Safe.from_string payload
                    |> member (if i = 0 then "type" else "id")
                    |> to_string)
            | _ -> Alcotest.fail "lost replay"
          done;
          Eio.Flow.close sock);
      (* 6. Bounded send-queue slow-consumer disconnect -> Close 1013 *)
      Eio.Switch.run (fun c_sw ->
          let sock, reader, _, _ =
            ws_connect_handshake ~sw:c_sw ~net ~port ()
          in
          Eio.Flow.copy_string
            (masked_client_frame ~fin:true ~opcode:Text
               "{\"type\":\"subscribe\",\"channel\":\"posts:slow\"}")
            sock;
          ignore (Realtime.Ws.read_frame ~max_payload_bytes:4096 reader);
          (* Burst publish well beyond max_queue_depth = 3 without yielding *)
          for i = 1 to 20 do
            ignore
              (Realtime.Hub.publish_raw hub ~clock ~channel:"posts:slow"
                 ~event_name:"burst"
                 (`Assoc [ ("i", `Int i) ]))
          done;
          let rec find_close n =
            if n <= 0 then None
            else
              match Realtime.Ws.read_frame ~max_payload_bytes:4096 reader with
              | Ok f when f.opcode = Close -> Some (decode_close_code f.payload)
              | Ok _ -> find_close (n - 1)
              | Error _ -> None
          in
          Alcotest.(check (option int))
            "1013 slow consumer" (Some 1013) (find_close 25);
          Alcotest.(check bool)
            "slow_consumer_disconnects incremented" true
            ((Realtime.Hub.stats hub).slow_consumer_disconnects >= 1L);
          Eio.Flow.close sock);

      (* 7. Graceful SIGTERM drain -> Close 1001 Going Away *)
      Eio.Switch.run (fun c_sw ->
          let sock, reader, _, _ =
            ws_connect_handshake ~sw:c_sw ~net ~port ()
          in
          Alcotest.(check bool)
            "ws active" true
            (wait_until ~clock ~timeout_s:1.0 (fun () ->
                 (Realtime.Hub.stats hub).active_ws_connections = 1));
          trigger_stop ();
          (match Realtime.Ws.read_frame ~max_payload_bytes:4096 reader with
          | Ok f when f.opcode = Close ->
              Alcotest.(check int)
                "1001 going away" 1001
                (decode_close_code f.payload)
          | _ -> Alcotest.fail "expected Close 1001 on shutdown");
          Eio.Flow.close sock);
      Alcotest.(check bool)
        "zero ws connections after shutdown" true
        (wait_until ~clock ~timeout_s:1.5 (fun () ->
             (Realtime.Hub.stats hub).active_ws_connections = 0)))

(* ------------------------------------------------------------------ *)
(* Suite 3: Hub_auth_and_contracts                                     *)
(* ------------------------------------------------------------------ *)

type post_notice = { post_id : int64; title : string }

let post_notice_contract : post_notice Camavel_shared.Contract.t =
  let open Camavel_shared.Contract in
  let ctor post_id title = { post_id; title } in
  object_ ~name:"PostNotice"
    Obj.(
      make ctor
      |> field "postId" int64_bigint (fun x -> x.post_id)
      |> field "title" string (fun x -> x.title))

let test_hub_router_auth_and_typed_contracts () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let ch =
    match
      Realtime.Channel.make ~name:"posts:42" ~event_name:"post.updated"
        ~contract:post_notice_contract
    with
    | Ok c -> c
    | Error e -> Alcotest.fail e
  in
  let hub =
    Realtime.Hub.create
      ~authorizer:(fun ~principal ~channel ~request:_ ->
        if
          String.equal channel "posts:42"
          && String.equal principal.email "alice@camavel.test"
        then `Allow
        else `Deny "Only post collaborators may subscribe")
      ()
  in
  let ws_route =
    Camavel_shared.Route.make ~name:"api.ws"
      ~group:Camavel_shared.Route.Group.Api
      ~meth:Camavel_shared.Route.Method.GET
      ~access:Camavel_shared.Route.Auth.Authenticated
      Camavel_shared.Route.Path.(s "api" / "ws")
  in
  let entries =
    [
      Router.authenticated ws_route (fun () principal () req ->
          Realtime.websocket ~hub ~principal req);
    ]
  in
  let handler =
    Router.Api.dispatch ~env:()
      ~load_principal:(fun req ->
        match Request.header req "X-Test-User" with
        | Some "alice" -> Some alice
        | _ -> None)
      entries
  in
  with_test_server ~sw ~net ~clock handler (fun ~port ~trigger_stop:_ ->
      (* 1. Unauthenticated API WS request gets 401 *)
      Eio.Switch.run (fun c_sw ->
          let sock, _r, status_line, _hdrs =
            ws_connect_handshake ~sw:c_sw ~net ~port ~path:"/api/ws" ()
          in
          Alcotest.(check bool)
            "401 unauthenticated" true
            (String.starts_with ~prefix:"HTTP/1.1 401" status_line);
          Eio.Flow.close sock);

      (* 2. Authenticated user subscribes to posts:42, denied admin:secret without tearing down posts:42 *)
      Eio.Switch.run (fun c_sw ->
          let sock =
            Eio.Net.connect ~sw:c_sw net
              (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
          in
          let req =
            Printf.sprintf
              "GET /api/ws HTTP/1.1\r\n\
               Host: 127.0.0.1:%d\r\n\
               Origin: http://127.0.0.1:%d\r\n\
               X-Test-User: alice\r\n\
               Connection: Upgrade\r\n\
               Upgrade: websocket\r\n\
               Sec-WebSocket-Version: 13\r\n\
               Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\
               \r\n"
              port port
          in
          Eio.Flow.copy_string req sock;
          let reader = Eio.Buf_read.of_flow ~max_size:65536 sock in
          let status_line, _ = read_http_response_head reader in
          Alcotest.(check bool)
            "101 authenticated" true
            (String.starts_with ~prefix:"HTTP/1.1 101" status_line);
          Eio.Flow.copy_string
            (masked_client_frame ~opcode:Text
               "{\"type\":\"subscribe\",\"channel\":\"posts:42\"}")
            sock;
          let f1 =
            match Realtime.Ws.read_frame ~max_payload_bytes:4096 reader with
            | Ok f -> f
            | Error _ -> Alcotest.fail "missing subscribed ack"
          in
          Alcotest.(check string)
            "subscribed type" "subscribed"
            Yojson.Safe.Util.(
              Yojson.Safe.from_string f1.payload |> member "type" |> to_string);

          (* Denied dynamic subscribe produces structured error envelope and keeps connection open *)
          Eio.Flow.copy_string
            (masked_client_frame ~opcode:Text
               "{\"type\":\"subscribe\",\"channel\":\"admin:secret\"}")
            sock;
          let f2 =
            match Realtime.Ws.read_frame ~max_payload_bytes:4096 reader with
            | Ok f -> f
            | Error _ -> Alcotest.fail "missing forbidden envelope"
          in
          let err_json = Yojson.Safe.from_string f2.payload in
          Alcotest.(check string)
            "error type" "error"
            Yojson.Safe.Util.(err_json |> member "type" |> to_string);
          Alcotest.(check string)
            "forbidden code" "forbidden"
            Yojson.Safe.Util.(err_json |> member "code" |> to_string);

          (* Typed contract broadcast still arrives on healthy posts:42 subscription *)
          (match
             Realtime.Hub.publish hub ~clock ch
               { post_id = 42L; title = "Typed Live Update" }
           with
          | Ok _ -> ()
          | Error msg -> Alcotest.fail msg);
          let f3 =
            match Realtime.Ws.read_frame ~max_payload_bytes:4096 reader with
            | Ok f -> f
            | Error _ -> Alcotest.fail "missing typed broadcast"
          in
          let ev_json = Yojson.Safe.from_string f3.payload in
          Alcotest.(check string)
            "event envelope type" "event"
            Yojson.Safe.Util.(ev_json |> member "type" |> to_string);
          let decoded =
            Contract_yojson.decode post_notice_contract
              Yojson.Safe.Util.(ev_json |> member "data")
          in
          (match decoded with
          | Ok n ->
              Alcotest.(check int64) "post_id" 42L n.post_id;
              Alcotest.(check string) "title" "Typed Live Update" n.title
          | Error _ -> Alcotest.fail "failed to decode typed contract payload");
          Eio.Flow.close sock))

let test_publish_raw_rejects_invalid_event_name () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let hub =
    Realtime.Hub.create
      ~authorizer:(fun ~principal:_ ~channel:_ ~request:_ -> `Allow)
      ()
  in
  (match
     Realtime.Hub.publish_raw hub ~clock ~channel:"posts:42"
       ~event_name:"bad\nname" (`Assoc [])
   with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "publish_raw accepted a control character");
  match
    Realtime.Hub.publish_raw hub ~clock ~channel:"posts:42"
      ~event_name:"post.updated" (`Assoc [])
  with
  | Ok _ -> ()
  | Error msg -> Alcotest.fail ("publish_raw rejected a valid event: " ^ msg)

let test_channel_event_and_broker_units () =
  let open Realtime in
  List.iter
    (fun bad ->
      match Channel.validate_name bad with
      | Error _ -> ()
      | Ok _ -> Alcotest.fail ("channel name accepted: " ^ bad))
    [
      "";
      String.make 129 'a';
      "Upper";
      "_leading";
      "has space";
      "has*star";
      "has?mark";
      "nul\000byte";
      "ctl\001byte";
      "bad\\slash";
    ];
  List.iter
    (fun good ->
      match Channel.validate_name good with
      | Ok name ->
          Alcotest.(check string)
            ("channel roundtrip " ^ good)
            good
            (Channel.name_to_string name)
      | Error msg -> Alcotest.fail ("channel rejected: " ^ msg))
    [ "a"; "posts:42"; "users/42"; "app.events"; "0abc"; String.make 128 'z' ];
  (match
     Channel.make ~name:"posts:42" ~event_name:"created"
       ~contract:Camavel_shared.Contract.string
   with
  | Ok ch ->
      Alcotest.(check string)
        "channel name" "posts:42"
        (Channel.name_to_string ch.name);
      Alcotest.(check string) "channel event name" "created" ch.event_name
  | Error msg -> Alcotest.fail ("Channel.make failed: " ^ msg));
  (match
     Channel.make ~name:"posts:42" ~event_name:""
       ~contract:Camavel_shared.Contract.string
   with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "empty event name accepted");
  (match
     Channel.make ~name:"posts:42"
       ~event_name:("e" ^ String.make 129 'x')
       ~contract:Camavel_shared.Contract.string
   with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "over-long event name accepted");
  (match
     Channel.make ~name:"posts:42" ~event_name:"bad\001event"
       ~contract:Camavel_shared.Contract.string
   with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "control event name accepted");

  let event : event =
    {
      id = "ev-1";
      channel = "posts:42";
      event_name = "created";
      data_json = `Assoc [ ("id", `Int 42) ];
      published_at_s = 123.5;
    }
  in
  let json = event_to_yojson event in
  (match event_of_yojson json with
  | Ok decoded ->
      Alcotest.(check string) "event roundtrip id" event.id decoded.id;
      Alcotest.(check string)
        "event roundtrip channel" event.channel decoded.channel;
      Alcotest.(check string)
        "event roundtrip name" event.event_name decoded.event_name;
      Alcotest.(check (float 0.001))
        "event roundtrip publishedAt" event.published_at_s
        decoded.published_at_s
  | Error msg -> Alcotest.fail ("event decode failed: " ^ msg));
  (match
     event_of_yojson
       (`Assoc
          [
            ("id", `String "ev-int");
            ("channel", `String "c");
            ("eventName", `String "e");
            ("data", `Null);
            ("publishedAt", `Int 7);
          ])
   with
  | Ok decoded ->
      Alcotest.(check (float 0.001))
        "integer time accepted" 7.0 decoded.published_at_s
  | Error _ -> Alcotest.fail "integer publishedAt rejected");
  List.iter
    (fun bad ->
      match event_of_yojson bad with
      | Error _ -> ()
      | Ok _ -> Alcotest.fail "invalid event envelope accepted")
    [
      `String "nope";
      `Assoc [];
      `Assoc [ ("id", `String "x") ];
      `Assoc
        [
          ("id", `Int 1);
          ("channel", `String "c");
          ("eventName", `String "e");
          ("data", `Null);
          ("publishedAt", `Float 1.0);
        ];
      `Assoc
        [
          ("id", `String "x");
          ("channel", `String "c");
          ("eventName", `String "e");
          ("data", `Null);
          ("publishedAt", `String "soon");
        ];
    ];

  (try
     ignore (Broker.in_memory ~replay_buffer_size:(-1) ());
     Alcotest.fail "negative replay buffer accepted"
   with Invalid_argument _ -> ());
  let broker = Broker.in_memory ~replay_buffer_size:2 () in
  Alcotest.(check string) "broker driver" "in_memory" broker.driver_name;
  let received = ref [] in
  let received_count = ref 0 in
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let sub =
    Result.get_ok
      (broker.subscribe ~sw ~channel:"posts:42" ~on_event:(fun ev ->
           received := ev.id :: !received))
  in
  let publish id =
    Result.get_ok
      (broker.publish ~channel:"posts:42"
         ~event:
           {
             event with
             id;
             published_at_s = float_of_int (int_of_string id |> fun x -> x);
           })
  in
  publish "1";
  publish "2";
  publish "3";
  Alcotest.(check (list string))
    "subscriber saw all events" [ "3"; "2"; "1" ] !received;
  (match
     broker.replay_since ~channel:"posts:42" ~last_event_id:"" ~limit:10
   with
  | Ok [] -> ()
  | _ -> Alcotest.fail "empty last id should yield no replay");
  (match
     broker.replay_since ~channel:"posts:42" ~last_event_id:"1" ~limit:10
   with
  | Ok [] -> ()
  | _ -> Alcotest.fail "evicted id should yield no replay");
  (match
     broker.replay_since ~channel:"posts:42" ~last_event_id:"2" ~limit:10
   with
  | Ok [ ev ] -> Alcotest.(check string) "replay after id" "3" ev.id
  | _ -> Alcotest.fail "replay after id failed");
  (match
     broker.replay_since ~channel:"posts:42" ~last_event_id:"2" ~limit:0
   with
  | Ok [] -> ()
  | _ -> Alcotest.fail "zero replay limit should yield no replay");
  (match
     broker.replay_since ~channel:"missing" ~last_event_id:"2" ~limit:10
   with
  | Ok [] -> ()
  | _ -> Alcotest.fail "missing channel should yield no replay");
  broker.unsubscribe sub;
  publish "4";
  Alcotest.(check (list string))
    "unsubscribe stops delivery" [ "3"; "2"; "1" ] !received;
  let manual_sub =
    Broker.Driver.create_subscription (fun () -> incr received_count)
  in
  Broker.Driver.run_unsubscribe manual_sub;
  Alcotest.(check int) "manual subscription cancel runs" 1 !received_count;
  let custom =
    Broker.Driver.make ~driver_name:"custom"
      ~publish:(fun ~channel:_ ~event:_ -> Ok ())
      ~subscribe:(fun ~sw:_ ~channel:_ ~on_event:_ -> Error "no")
      ~unsubscribe:(fun _ -> ())
      ()
  in
  Alcotest.(check string) "custom broker driver" "custom" custom.driver_name;
  (try
     ignore
       (Broker.Driver.make ~driver_name:" "
          ~publish:(fun ~channel:_ ~event:_ -> Ok ())
          ~subscribe:(fun ~sw:_ ~channel:_ ~on_event:_ ->
            Ok (Broker.Driver.create_subscription (fun () -> ())))
          ~unsubscribe:(fun _ -> ())
          ());
     Alcotest.fail "empty broker driver name accepted"
   with Invalid_argument _ -> ());
  (match custom.replay_since ~channel:"c" ~last_event_id:"1" ~limit:1 with
  | Ok [] -> ()
  | _ -> Alcotest.fail "custom broker default replay should be empty");
  match custom.subscribe ~sw ~channel:"c" ~on_event:(fun _ -> ()) with
  | Error "no" -> ()
  | _ -> Alcotest.fail "custom broker subscribe error not propagated"

let test_broker_bounds_idle_history () =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let broker = Realtime.Broker.in_memory () in
  let publish channel id =
    Result.get_ok
      (broker.publish ~channel
         ~event:
           {
             Realtime.id;
             channel;
             event_name = "e";
             data_json = `Null;
             published_at_s = 0.0;
           })
  in
  let history channel =
    List.length
      (Result.get_ok (broker.replay_since ~channel ~last_event_id:"1" ~limit:9))
  in
  let fill channel =
    publish channel "1";
    publish channel "2"
  in
  ignore
    (Result.get_ok
       (broker.subscribe ~sw ~channel:"live" ~on_event:(fun _ -> ())));
  fill "live";
  fill "oldest";
  fill "refreshed";
  for i = 1 to 1_022 do
    fill (Printf.sprintf "c%d" i)
  done;
  Alcotest.(check int) "1,024 idle channels keep history" 1 (history "oldest");
  (* That read used "oldest", so "refreshed" is now the least recent. *)
  fill "one-more";
  Alcotest.(check int)
    "least recently used is discarded" 0 (history "refreshed");
  Alcotest.(check int) "recently read is kept" 1 (history "oldest");
  Alcotest.(check int) "channel with a subscriber is kept" 1 (history "live")

(* A peer that stops reading must not hold its connection. *)
let test_stalled_writes_release_connections () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let hub =
    Realtime.Hub.create
      ~config:{ Realtime.Hub.default_config with max_queue_depth = 1_000 }
      ~authorizer:(fun ~principal:_ ~channel:_ ~request:_ -> `Allow)
      ()
  in
  let big_active = ref 0 in
  let handler req =
    match Request.path req with
    | "/big" ->
        Response.stream Status.ok (fun sink ->
            incr big_active;
            Fun.protect
              ~finally:(fun () -> decr big_active)
              (fun () ->
                let chunk = String.make 65_536 'x' in
                while true do
                  Eio.Flow.copy_string chunk sink
                done))
    | "/sse" -> Realtime.sse ~hub ~channel:"posts:1" ~principal:alice req
    | _ ->
        Realtime.websocket ~hub ~initial_channels:[ "posts:1" ] ~principal:alice
          req
  in
  with_test_server ~idle_keepalive_timeout_s:0.3 ~sw ~net ~clock handler
    (fun ~port ~trigger_stop:_ ->
      Eio.Switch.run @@ fun c_sw ->
      let get path =
        let sock =
          Eio.Net.connect ~sw:c_sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
        in
        Eio.Flow.copy_string
          (Printf.sprintf "GET %s HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n" path)
          sock
      in
      let expect what pred =
        Alcotest.(check bool) what true (wait_until ~clock ~timeout_s:5.0 pred)
      in
      get "/big";
      expect "large response started" (fun () -> !big_active = 1);
      expect "stalled large response ends" (fun () -> !big_active = 0);
      get "/sse";
      let _ = ws_connect_handshake ~sw:c_sw ~net ~port () in
      let stats () = Realtime.Hub.stats hub in
      expect "both subscribed" (fun () -> (stats ()).active_subscriptions = 2);
      let payload = `String (String.make 100_000 'x') in
      for _ = 1 to 200 do
        ignore
          (Realtime.Hub.publish_raw hub ~clock ~channel:"posts:1"
             ~event_name:"e" payload)
      done;
      expect "stalled streams are released" (fun () ->
          let s = stats () in
          s.active_sse_connections = 0
          && s.active_ws_connections = 0
          && s.active_subscriptions = 0))

let test_realtime_handshake_and_sse_errors () =
  let hub =
    Realtime.Hub.create
      ~authorizer:(fun ~principal:_ ~channel ~request:_ ->
        if String.starts_with ~prefix:"admin:" channel then
          `Deny "admin channel"
        else `Allow)
      ()
  in
  let base =
    [
      ("Host", "127.0.0.1:8000");
      ("Origin", "http://127.0.0.1:8000");
      ("Connection", "Upgrade");
      ("Upgrade", "websocket");
      ("Sec-WebSocket-Version", "13");
      ("Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ==");
    ]
  in
  let req ?(headers = base) ?(meth = Method.GET) target =
    Request.make ~headers ~meth ~target ()
  in
  let ws ?(initial_channels = []) req =
    Realtime.websocket ~hub ~initial_channels ~principal:alice req
  in
  let check_status label expected resp =
    Alcotest.(check int) label expected (Response.status resp)
  in
  check_status "websocket non-GET" 405 (ws (req ~meth:Method.POST "/ws"));
  check_status "websocket missing upgrade" 426
    (ws (req ~headers:[ ("Host", "127.0.0.1:8000") ] "/ws"));
  let version_resp =
    ws
      (req
         ~headers:
           [
             ("Host", "127.0.0.1:8000");
             ("Connection", "Upgrade");
             ("Upgrade", "websocket");
             ("Sec-WebSocket-Version", "12");
             ("Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ==");
           ]
         "/ws")
  in
  check_status "websocket unsupported version" 426 version_resp;
  Alcotest.(check (option string))
    "websocket version hint" (Some "13")
    (Response.header version_resp "Sec-WebSocket-Version");
  check_status "websocket invalid key" 400
    (ws
       (req
          ~headers:
            [
              ("Host", "127.0.0.1:8000");
              ("Connection", "Upgrade");
              ("Upgrade", "websocket");
              ("Sec-WebSocket-Version", "13");
              ("Sec-WebSocket-Key", "bad");
            ]
          "/ws"));
  check_status "websocket missing origin" 403
    (ws
       (req
          ~headers:
            [
              ("Host", "127.0.0.1:8000");
              ("Connection", "Upgrade");
              ("Upgrade", "websocket");
              ("Sec-WebSocket-Version", "13");
              ("Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ==");
            ]
          "/ws"));
  let evil_origin =
    List.map
      (fun (k, v) ->
        if String.lowercase_ascii k = "origin" then (k, "http://evil.test")
        else (k, v))
      base
  in
  check_status "websocket forbidden origin" 403
    (ws (req ~headers:evil_origin "/ws"));
  check_status "websocket invalid channel" 400
    (ws ~initial_channels:[ "Bad Name" ] (req "/ws"));
  check_status "websocket channel limit" 400
    (ws
       ~initial_channels:(List.init 33 (fun i -> Printf.sprintf "ch:%d" i))
       (req "/ws"));
  check_status "websocket denied channel" 403
    (ws ~initial_channels:[ "admin:secret" ] (req "/ws"));
  let ok = ws ~initial_channels:[ "posts:42" ] (req "/ws") in
  check_status "websocket valid upgrade" 101 ok;
  Alcotest.(check bool)
    "websocket accept header present" true
    (Response.header ok "Sec-WebSocket-Accept" <> None);

  check_status "sse invalid channel" 400
    (Realtime.sse ~hub ~channel:"Bad Name" ~principal:alice (req "/sse"));
  check_status "sse denied channel" 403
    (Realtime.sse ~hub ~channel:"admin:secret" ~principal:alice (req "/sse"));
  let sse_ok =
    Realtime.sse ~hub ~channel:"posts:42" ~principal:alice (req "/sse")
  in
  check_status "sse allowed channel" 200 sse_ok;
  Alcotest.(check bool)
    "sse content type" true
    (match Response.header sse_ok "Content-Type" with
    | Some ct -> String.starts_with ~prefix:"text/event-stream" ct
    | None -> false)

let test_ws_frame_validation_errors () =
  let module Ws = Realtime.Ws in
  let raises_invalid f =
    try
      ignore (f ());
      false
    with Invalid_argument _ -> true
  in
  let frame ?(fin = true) ?(masked = false) ?mask_key opcode payload =
    { Ws.fin; opcode; masked; mask_key; payload }
  in
  Alcotest.(check bool)
    "control frame must be final" true
    (raises_invalid (fun () -> Ws.encode_frame (frame ~fin:false Ws.Ping "x")));
  Alcotest.(check bool)
    "control payload max 125" true
    (raises_invalid (fun () ->
         Ws.encode_frame (frame Ws.Ping (String.make 126 'x'))));
  Alcotest.(check bool)
    "masked needs mask key" true
    (raises_invalid (fun () -> Ws.encode_frame (frame ~masked:true Ws.Text "x")));
  Alcotest.(check bool)
    "mask key must be 4 bytes" true
    (raises_invalid (fun () ->
         Ws.encode_frame (frame ~masked:true ~mask_key:"abc" Ws.Text "x")));
  let read raw =
    Ws.read_frame ~max_payload_bytes:1024 (Eio.Buf_read.of_string raw)
  in
  (match read "" with
  | Error `Eof -> ()
  | _ -> Alcotest.fail "empty ws frame should be Eof");
  (match read "\xc1\x80\x00\x00\x00\x00" with
  | Error (`Protocol_error _) -> ()
  | _ -> Alcotest.fail "reserved bits should be rejected");
  (match read "\x09\x80\x00\x00\x00\x00" with
  | Error (`Protocol_error _) -> ()
  | _ -> Alcotest.fail "fragmented control frame should be rejected");
  (match read "\x83\x80\x00\x00\x00\x00" with
  | Error (`Protocol_error _) -> ()
  | _ -> Alcotest.fail "unknown opcode should be rejected");
  (match read "\x89\xfe\x00\x7e" with
  | Error (`Protocol_error _) -> ()
  | _ -> Alcotest.fail "oversized control frame should be rejected");
  (match read "\x81\xff\x00\x00\x00\x00\x00\x01\x00\x00" with
  | Error (`Message_too_big _) -> ()
  | _ -> Alcotest.fail "oversized ws frame should be too big");
  let close = Ws.encode_close ~reason:"bye" 1000 in
  Alcotest.(check bool) "close frame nonempty" true (String.length close > 0);
  Alcotest.(check bool) "valid utf8" true (Ws.is_valid_utf8 "hello");
  Alcotest.(check bool) "invalid utf8" false (Ws.is_valid_utf8 "\xff")

let test_ws_abrupt_close_during_write_no_poison () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let hub =
    Realtime.Hub.create
      ~config:
        {
          Realtime.Hub.default_config with
          heartbeat_interval_s = 0.02;
          pong_timeout_s = 0.05;
        }
      ~authorizer:(fun ~principal:_ ~channel:_ ~request:_ -> `Allow)
      ()
  in
  let handler req =
    Realtime.websocket ~hub ~initial_channels:[ "posts:abrupt" ]
      ~principal:alice req
  in
  with_test_server ~sw ~net ~clock handler (fun ~port ~trigger_stop ->
      Fun.protect ~finally:trigger_stop (fun () ->
          Eio.Switch.run (fun c_sw ->
              let sock, _reader, status_line, _ =
                ws_connect_handshake ~sw:c_sw ~net ~port ()
              in
              Alcotest.(check bool)
                "101 upgraded" true
                (String.starts_with ~prefix:"HTTP/1.1 101" status_line);
              Alcotest.(check bool)
                "ws active" true
                (wait_until ~clock ~timeout_s:1.0 (fun () ->
                     (Realtime.Hub.stats hub).active_ws_connections = 1));
              (* Abruptly close client socket while publishing and heartbeats run *)
              Eio.Flow.close sock;
              for i = 1 to 5 do
                ignore
                  (Realtime.Hub.publish_raw hub ~clock ~channel:"posts:abrupt"
                     ~event_name:"ping"
                     (`Assoc [ ("i", `Int i) ]))
              done;
              Alcotest.(check bool)
                "abruptly closed ws cleans up cleanly" true
                (wait_until ~clock ~timeout_s:1.5 (fun () ->
                     (Realtime.Hub.stats hub).active_ws_connections = 0)))))

let test_ws_subscribe_replay_deduplicates_overlapping_live_events () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let on_event_ref : (Realtime.event -> unit) option ref = ref None in
  let mk_event id title =
    {
      Realtime.id;
      channel = "posts:replay";
      event_name = "post.updated";
      data_json = `Assoc [ ("title", `String title) ];
      published_at_s = 100.0;
    }
  in
  let ev_replay_only = mk_event "ev-2" "replayed-only" in
  let ev_overlap = mk_event "ev-3" "overlap-live-and-replay" in
  let ev_live_only = mk_event "ev-4" "live-during-replay" in
  let broker : Realtime.Broker.t =
    Realtime.Broker.Driver.make ~driver_name:"overlap_test"
      ~publish:(fun ~channel:_ ~event:_ -> Ok ())
      ~subscribe:(fun ~sw:_ ~channel:_ ~on_event ->
        on_event_ref := Some on_event;
        (* Fire an overlapping live event before subscribed ack / replay *)
        on_event ev_overlap;
        Ok
          (Realtime.Broker.Driver.create_subscription (fun () ->
               on_event_ref := None)))
      ~unsubscribe:Realtime.Broker.Driver.run_unsubscribe
      ~replay_since:(fun ~channel:_ ~last_event_id:_ ~limit:_ ->
        (* Emit a live-only event while replay is in flight *)
        Option.iter (fun cb -> cb ev_live_only) !on_event_ref;
        Ok [ ev_replay_only; ev_overlap ])
      ()
  in
  let hub =
    Realtime.Hub.create ~broker
      ~authorizer:(fun ~principal:_ ~channel:_ ~request:_ -> `Allow)
      ()
  in
  let handler req = Realtime.websocket ~hub ~principal:alice req in
  with_test_server ~sw ~net ~clock handler (fun ~port ~trigger_stop ->
      Fun.protect ~finally:trigger_stop (fun () ->
          Eio.Switch.run (fun c_sw ->
              let sock, reader, status_line, _ =
                ws_connect_handshake ~sw:c_sw ~net ~port ()
              in
              Alcotest.(check bool)
                "101 upgraded" true
                (String.starts_with ~prefix:"HTTP/1.1 101" status_line);
              let sub_msg =
                {|{"type":"subscribe","channel":"posts:replay","lastEventId":"ev-1"}|}
              in
              Eio.Flow.copy_string
                (masked_client_frame ~opcode:Realtime.Ws.Text sub_msg)
                sock;
              let read_json label =
                match Realtime.Ws.read_frame ~max_payload_bytes:4096 reader with
                | Ok f -> Yojson.Safe.from_string f.payload
                | Error _ -> Alcotest.fail ("missing ws frame: " ^ label)
              in
              let ack = read_json "subscribed ack" in
              Alcotest.(check string)
                "first frame is subscribed ack" "subscribed"
                Yojson.Safe.Util.(ack |> member "type" |> to_string);
              let f1 = read_json "replayed ev-2" in
              let f2 = read_json "replayed ev-3" in
              let f3 = read_json "buffered live ev-4" in
              let ids =
                List.map
                  (fun j -> Yojson.Safe.Util.(j |> member "id" |> to_string))
                  [ f1; f2; f3 ]
              in
              Alcotest.(check (list string))
                "ordered replay then deduplicated live events"
                [ "ev-2"; "ev-3"; "ev-4" ] ids;
              Eio.Flow.close sock)))

let test_ws_subscribe_replay_buffered_live_backpressure () =
  let mk_event id title =
    {
      Realtime.id;
      channel = "posts:bp";
      event_name = "post.updated";
      data_json = `Assoc [ ("title", `String title) ];
      published_at_s = 100.0;
    }
  in
  (* 1. Drop_oldest caps buffered_live at max_queue_depth during replay_since *)
  Eio_main.run (fun env ->
      Eio.Switch.run (fun sw ->
          let net = Eio.Stdenv.net env in
          let clock = Eio.Stdenv.clock env in
          let on_event_ref : (Realtime.event -> unit) option ref = ref None in
          let broker =
            Realtime.Broker.Driver.make ~driver_name:"bp_drop_test"
              ~publish:(fun ~channel:_ ~event:_ -> Ok ())
              ~subscribe:(fun ~sw:_ ~channel:_ ~on_event ->
                on_event_ref := Some on_event;
                Ok
                  (Realtime.Broker.Driver.create_subscription (fun () ->
                       on_event_ref := None)))
              ~unsubscribe:Realtime.Broker.Driver.run_unsubscribe
              ~replay_since:(fun ~channel:_ ~last_event_id:_ ~limit:_ ->
                (* Yield once so the writer fiber drains the subscribed ack;
                   then burst 4 live events during replay so Drop_oldest
                   enforces max_queue_depth=2 inside buffered_live itself. *)
                Eio.Fiber.yield ();
                Option.iter
                  (fun cb ->
                    cb (mk_event "live-1" "drop-me");
                    cb (mk_event "live-2" "drop-me-2");
                    cb (mk_event "live-3" "keep-1");
                    cb (mk_event "live-4" "keep-2"))
                  !on_event_ref;
                Ok [])
              ()
          in
          let hub =
            Realtime.Hub.create ~broker
              ~config:
                {
                  Realtime.Hub.default_config with
                  max_queue_depth = 2;
                  backpressure = Realtime.Hub.Drop_oldest;
                }
              ~authorizer:(fun ~principal:_ ~channel:_ ~request:_ -> `Allow)
              ()
          in
          let handler req = Realtime.websocket ~hub ~principal:alice req in
          with_test_server ~sw ~net ~clock handler (fun ~port ~trigger_stop ->
              Fun.protect ~finally:trigger_stop (fun () ->
                  Eio.Switch.run (fun c_sw ->
                      let sock, reader, _, _ =
                        ws_connect_handshake ~sw:c_sw ~net ~port ()
                      in
                      let sub_msg =
                        {|{"type":"subscribe","channel":"posts:bp","lastEventId":"ev-0"}|}
                      in
                      Eio.Flow.copy_string
                        (masked_client_frame ~opcode:Realtime.Ws.Text sub_msg)
                        sock;
                      let read_json label =
                        match
                          Realtime.Ws.read_frame ~max_payload_bytes:4096 reader
                        with
                        | Ok f -> Yojson.Safe.from_string f.payload
                        | Error _ -> Alcotest.fail ("missing ws frame: " ^ label)
                      in
                      let ack = read_json "subscribed ack" in
                      Alcotest.(check string)
                        "ack type" "subscribed"
                        Yojson.Safe.Util.(ack |> member "type" |> to_string);
                      let f1 = read_json "kept live-3" in
                      let f2 = read_json "kept live-4" in
                      Alcotest.(check (list string))
                        "Drop_oldest retained newest 2 buffered events"
                        [ "live-3"; "live-4" ]
                        [
                          Yojson.Safe.Util.(f1 |> member "id" |> to_string);
                          Yojson.Safe.Util.(f2 |> member "id" |> to_string);
                        ];
                      Alcotest.(check bool)
                        "dropped_events incremented" true
                        ((Realtime.Hub.stats hub).dropped_events >= 2L);
                      Eio.Flow.close sock)))));

  (* 2. Disconnect_slow_consumer closes WS with 1013 when buffered_live overflows *)
  Eio_main.run (fun env ->
      Eio.Switch.run (fun sw ->
          let net = Eio.Stdenv.net env in
          let clock = Eio.Stdenv.clock env in
          let on_event_ref : (Realtime.event -> unit) option ref = ref None in
          let broker =
            Realtime.Broker.Driver.make ~driver_name:"bp_disc_test"
              ~publish:(fun ~channel:_ ~event:_ -> Ok ())
              ~subscribe:(fun ~sw:_ ~channel:_ ~on_event ->
                on_event_ref := Some on_event;
                Ok
                  (Realtime.Broker.Driver.create_subscription (fun () ->
                       on_event_ref := None)))
              ~unsubscribe:Realtime.Broker.Driver.run_unsubscribe
              ~replay_since:(fun ~channel:_ ~last_event_id:_ ~limit:_ ->
                Eio.Fiber.yield ();
                Option.iter
                  (fun cb ->
                    cb (mk_event "live-1" "one");
                    cb (mk_event "live-2" "two");
                    cb (mk_event "live-3" "overflow"))
                  !on_event_ref;
                Ok [])
              ()
          in
          let hub =
            Realtime.Hub.create ~broker
              ~config:
                {
                  Realtime.Hub.default_config with
                  max_queue_depth = 2;
                  backpressure = Realtime.Hub.Disconnect_slow_consumer;
                }
              ~authorizer:(fun ~principal:_ ~channel:_ ~request:_ -> `Allow)
              ()
          in
          let handler req = Realtime.websocket ~hub ~principal:alice req in
          with_test_server ~sw ~net ~clock handler (fun ~port ~trigger_stop ->
              Fun.protect ~finally:trigger_stop (fun () ->
                  Eio.Switch.run (fun c_sw ->
                      let sock, reader, _, _ =
                        ws_connect_handshake ~sw:c_sw ~net ~port ()
                      in
                      let sub_msg =
                        {|{"type":"subscribe","channel":"posts:bp","lastEventId":"ev-0"}|}
                      in
                      Eio.Flow.copy_string
                        (masked_client_frame ~opcode:Realtime.Ws.Text sub_msg)
                        sock;
                      let rec await_close n =
                        if n <= 0 then Alcotest.fail "expected Close 1013 frame"
                        else
                          match
                            Realtime.Ws.read_frame ~max_payload_bytes:4096
                              reader
                          with
                          | Ok f when f.opcode = Realtime.Ws.Close ->
                              let code =
                                (Char.code f.payload.[0] lsl 8)
                                lor Char.code f.payload.[1]
                              in
                              Alcotest.(check int)
                                "slow consumer close code 1013" 1013 code
                          | Ok _ -> await_close (n - 1)
                          | Error _ ->
                              Alcotest.fail
                                "stream closed without 1013 Close frame"
                      in
                      await_close 5;
                      Alcotest.(check bool)
                        "slow_consumer_disconnects incremented" true
                        ((Realtime.Hub.stats hub).slow_consumer_disconnects
                       >= 1L);
                      Eio.Flow.close sock)))))

let () =
  Alcotest.run "realtime"
    [
      ( "Sse_streaming_and_replay",
        [
          Alcotest.test_case "sse frame encoding" `Quick test_sse_frame_encoding;
          Loopback_case.test_case "sse live streaming replay auth and drain"
            `Quick test_sse_live_streaming_replay_auth_and_drain;
        ] );
      ( "Websocket_rfc6455_and_cswsh",
        [
          Alcotest.test_case "ws accept vector and 500 qcheck frame roundtrips"
            `Quick test_ws_accept_key_and_qcheck;
          Alcotest.test_case "ws cswsh origin validation" `Quick
            test_ws_origin_cswsh_unit;
          Loopback_case.test_case
            "ws live protocol framing backpressure and drain" `Quick
            test_ws_live_protocol_and_backpressure;
          Loopback_case.test_case
            "ws abrupt close during write/heartbeat does not poison mutex"
            `Quick test_ws_abrupt_close_during_write_no_poison;
          Loopback_case.test_case
            "ws subscribe replay deduplicates and orders overlapping live \
             events"
            `Quick test_ws_subscribe_replay_deduplicates_overlapping_live_events;
          Loopback_case.test_case
            "ws subscribe replay enforces max_queue_depth backpressure on \
             buffered live events"
            `Quick test_ws_subscribe_replay_buffered_live_backpressure;
        ] );
      ( "Hub_auth_and_contracts",
        [
          Loopback_case.test_case
            "hub router auth isolation and typed contracts" `Quick
            test_hub_router_auth_and_typed_contracts;
          Alcotest.test_case "publish_raw rejects invalid event names" `Quick
            test_publish_raw_rejects_invalid_event_name;
          Alcotest.test_case "channel, event, and broker units" `Quick
            test_channel_event_and_broker_units;
          Alcotest.test_case "broker bounds idle history" `Quick
            test_broker_bounds_idle_history;
          Loopback_case.test_case "stalled writes release connections" `Quick
            test_stalled_writes_release_connections;
          Alcotest.test_case "handshake and SSE error responses" `Quick
            test_realtime_handshake_and_sse_errors;
          Alcotest.test_case "WebSocket frame validation errors" `Quick
            test_ws_frame_validation_errors;
        ] );
    ]
