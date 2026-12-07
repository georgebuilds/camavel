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

let with_test_server ~sw ~net ~clock handler f =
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
      idle_keepalive_timeout_s = 2.0;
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
  QCheck2.Test.check_exn prop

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

let () =
  Alcotest.run "realtime"
    [
      ( "Sse_streaming_and_replay",
        [
          Alcotest.test_case "sse frame encoding" `Quick test_sse_frame_encoding;
          Alcotest.test_case "sse live streaming replay auth and drain" `Quick
            test_sse_live_streaming_replay_auth_and_drain;
        ] );
      ( "Websocket_rfc6455_and_cswsh",
        [
          Alcotest.test_case "ws accept vector and 500 qcheck frame roundtrips"
            `Quick test_ws_accept_key_and_qcheck;
          Alcotest.test_case "ws cswsh origin validation" `Quick
            test_ws_origin_cswsh_unit;
          Alcotest.test_case "ws live protocol framing backpressure and drain"
            `Quick test_ws_live_protocol_and_backpressure;
        ] );
      ( "Hub_auth_and_contracts",
        [
          Alcotest.test_case "hub router auth isolation and typed contracts"
            `Quick test_hub_router_auth_and_typed_contracts;
        ] );
    ]
