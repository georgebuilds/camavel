(* MIT License. Verification of two-phase graceful shutdown (readiness_grace_s +
   shutdown_drain_s), keep-alive Connection: close transition, pipelining, and
   mid-request client disconnect cancellation in Camavel_http.Server. *)

module Http = Camavel_http

let pick_ephemeral_port () =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close sock)
    (fun () ->
      Unix.setsockopt sock Unix.SO_REUSEADDR true;
      Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname sock with
      | Unix.ADDR_INET (_, port) -> port
      | _ -> failwith "unexpected sockaddr")

let trim_cr s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

let read_http_response br =
  let status_line = trim_cr (Eio.Buf_read.line br) in
  let parts =
    String.split_on_char ' ' (String.trim status_line)
    |> List.filter (fun s -> String.length s > 0)
  in
  let status =
    match parts with
    | _ :: code_s :: _ -> int_of_string code_s
    | _ -> failwith ("malformed status line: " ^ status_line)
  in
  let headers = ref [] in
  let content_length = ref 0 in
  let rec read_hdrs () =
    let line = trim_cr (Eio.Buf_read.line br) in
    if String.length line = 0 then ()
    else (
      (match String.index_opt line ':' with
      | Some i ->
          let k = String.lowercase_ascii (String.trim (String.sub line 0 i)) in
          let v =
            String.trim (String.sub line (i + 1) (String.length line - i - 1))
          in
          headers := (k, v) :: !headers;
          if String.equal k "content-length" then
            content_length := int_of_string v
      | None -> ());
      read_hdrs ())
  in
  read_hdrs ();
  let body =
    if !content_length > 0 then Eio.Buf_read.take !content_length br else ""
  in
  (status, List.rev !headers, body)

let send_get_and_read flow br ~target ~keep_alive =
  let conn = if keep_alive then "keep-alive" else "close" in
  let raw =
    Printf.sprintf
      "GET %s HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: %s\r\n\r\n" target conn
  in
  Eio.Flow.copy_string raw flow;
  read_http_response br

let test_two_phase_graceful_drain () =
  Eio_main.run @@ fun stdenv ->
  let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let net = (stdenv#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t) in
  let port = pick_ephemeral_port () in
  let draining = Atomic.make false in
  let stop_p, stop_u = Eio.Promise.create () in
  let ready_p, ready_u = Eio.Promise.create () in
  let slow_finished = Atomic.make false in
  let handler req =
    match Http.Request.path req with
    | "/readyz" ->
        if Atomic.get draining then
          Http.Response.json Http.Status.service_unavailable
            (`Assoc [ ("status", `String "draining"); ("draining", `Bool true) ])
        else
          Http.Response.json Http.Status.ok
            (`Assoc [ ("status", `String "ok"); ("draining", `Bool false) ])
    | "/slow" ->
        Eio.Time.sleep clock 0.12;
        Atomic.set slow_finished true;
        Http.Response.text Http.Status.ok "slow-done"
    | _ -> Http.Response.text Http.Status.ok "ok"
  in
  let server_cfg =
    {
      Http.Server.Config.default with
      readiness_grace_s = 0.35;
      shutdown_drain_s = 2.0;
    }
  in
  let total_ok = Atomic.make 0 in
  let failed = Atomic.make 0 in
  let saw_close_during_grace = Atomic.make false in
  let readyz_503_ms = ref 9999.0 in
  let slow_status = ref 0 in
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.fork ~sw (fun () ->
      let eio_env =
        object
          method net = net
          method clock = clock
        end
      in
      Http.Server.serve ~sw ~env:eio_env ~config:server_cfg
        ~bind:(`Tcp ("127.0.0.1", port))
        ~stop:stop_p
        ~is_draining:(fun () -> Atomic.get draining)
        ~on_ready:(fun () -> Eio.Promise.resolve ready_u ())
        handler);
  Eio.Promise.await ready_p;
  (* HEAD responses preserve headers but never write a body. *)
  let head_status, head_body =
    Eio.Switch.run @@ fun csw ->
    let flow =
      Eio.Net.connect ~sw:csw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
    in
    let br =
      Eio.Buf_read.of_flow ~initial_size:4096 ~max_size:(64 * 1024) flow
    in
    Eio.Flow.copy_string
      "HEAD /ping HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n" flow;
    let status_line = Eio.Buf_read.line br in
    let rec skip_headers () =
      if String.length (trim_cr (Eio.Buf_read.line br)) > 0 then skip_headers ()
    in
    skip_headers ();
    (status_line, Eio.Buf_read.take_all br)
  in
  Alcotest.(check bool)
    "HEAD status 200" true
    (String.length head_status >= 12
    && String.equal (String.sub head_status 9 3) "200");
  Alcotest.(check string) "HEAD response has no body" "" head_body;
  (* Run 6 keep-alive clients continuously across the drain transition *)
  let keep_running = Atomic.make true in
  let client_fibers () =
    Eio.Fiber.all
      (List.init 6 (fun _idx () ->
           let conn_loop () =
             if not (Atomic.get keep_running) then ()
             else
               try
                 Eio.Switch.run @@ fun csw ->
                 let flow =
                   Eio.Net.connect ~sw:csw net
                     (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
                 in
                 let br =
                   Eio.Buf_read.of_flow ~initial_size:4096 ~max_size:(64 * 1024)
                     flow
                 in
                 let rec req_loop () =
                   if not (Atomic.get keep_running) then ()
                   else
                     let st, hdrs, _ =
                       send_get_and_read flow br ~target:"/ping"
                         ~keep_alive:true
                     in
                     if st = 200 then (
                       ignore (Atomic.fetch_and_add total_ok 1);
                       match List.assoc_opt "connection" hdrs with
                       | Some v when String.lowercase_ascii v = "close" ->
                           Atomic.set saw_close_during_grace true
                       | _ -> req_loop ())
                     else ignore (Atomic.fetch_and_add failed 1)
                 in
                 req_loop ()
               with _ ->
                 if Atomic.get keep_running then
                   ignore (Atomic.fetch_and_add failed 1)
           in
           conn_loop ()))
  in
  let driver () =
    (* Let keep-alive traffic warm up *)
    Eio.Time.sleep clock 0.06;
    (* Verify /readyz is 200 before drain *)
    ( Eio.Switch.run @@ fun psw ->
      let flow =
        Eio.Net.connect ~sw:psw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
      in
      let br = Eio.Buf_read.of_flow ~max_size:16384 flow in
      let st, _, _ =
        send_get_and_read flow br ~target:"/readyz" ~keep_alive:false
      in
      Alcotest.(check int) "/readyz 200 before trigger" 200 st );
    (* Trigger drain *)
    let t_trig = Unix.gettimeofday () in
    Atomic.set draining true;
    Eio.Promise.resolve stop_u ();
    (* Measure /readyz 503 flip *)
    ( Eio.Switch.run @@ fun psw ->
      let flow =
        Eio.Net.connect ~sw:psw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
      in
      let br = Eio.Buf_read.of_flow ~max_size:16384 flow in
      let st, hdrs, _ =
        send_get_and_read flow br ~target:"/readyz" ~keep_alive:false
      in
      readyz_503_ms := (Unix.gettimeofday () -. t_trig) *. 1000.0;
      Alcotest.(check int) "/readyz 503 immediately after trigger" 503 st;
      Alcotest.(check (option string))
        "/readyz Connection: close" (Some "close")
        (List.assoc_opt "connection" hdrs) );
    (* Launch an in-flight slow request during readiness_grace_s *)
    Eio.Fiber.fork ~sw (fun () ->
        Eio.Switch.run @@ fun ssw ->
        let flow =
          Eio.Net.connect ~sw:ssw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
        in
        let br = Eio.Buf_read.of_flow ~max_size:16384 flow in
        let st, hdrs, body =
          send_get_and_read flow br ~target:"/slow" ~keep_alive:true
        in
        slow_status := st;
        Alcotest.(check string) "slow body" "slow-done" body;
        Alcotest.(check (option string))
          "slow response carries Connection: close" (Some "close")
          (List.assoc_opt "connection" hdrs));
    (* Stop clients right before readiness_grace_s expires (just like Caddy stopping routing) *)
    Eio.Time.sleep clock 0.20;
    Atomic.set keep_running false
  in
  Eio.Fiber.both client_fibers driver;
  Alcotest.(check int) "zero failed keep-alive requests" 0 (Atomic.get failed);
  Alcotest.(check bool)
    "served >= 50 keep-alive requests" true
    (Atomic.get total_ok >= 50);
  Alcotest.(check bool)
    "observed Connection: close during readiness_grace_s" true
    (Atomic.get saw_close_during_grace);
  Alcotest.(check bool)
    (Printf.sprintf "/readyz flipped to 503 in < 50 ms (got %.2f ms)"
       !readyz_503_ms)
    true (!readyz_503_ms < 50.0);
  Alcotest.(check bool)
    "in-flight slow handler completed" true (Atomic.get slow_finished);
  Alcotest.(check int) "slow request returned 200" 200 !slow_status

let test_client_disconnect_cancellation_and_pipelining () =
  Eio_main.run @@ fun stdenv ->
  let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let net = (stdenv#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t) in
  let port = pick_ephemeral_port () in
  let stop_p, stop_u = Eio.Promise.create () in
  let ready_p, ready_u = Eio.Promise.create () in
  let cancelled_at = ref None in
  let handler req =
    match Http.Request.path req with
    | "/hang" ->
        Fun.protect
          ~finally:(fun () -> cancelled_at := Some (Unix.gettimeofday ()))
          (fun () ->
            Eio.Time.sleep clock 5.0;
            Http.Response.text Http.Status.ok "never")
    | "/p1" -> Http.Response.text Http.Status.ok "one"
    | "/p2" -> Http.Response.text Http.Status.ok "two"
    | _ -> Http.Response.empty Http.Status.not_found
  in
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.fork ~sw (fun () ->
      let eio_env =
        object
          method net = net
          method clock = clock
        end
      in
      Http.Server.serve ~sw ~env:eio_env ~config:Http.Server.Config.default
        ~bind:(`Tcp ("127.0.0.1", port))
        ~stop:stop_p
        ~on_ready:(fun () -> Eio.Promise.resolve ready_u ())
        handler);
  Eio.Promise.await ready_p;
  (* 1. Pipelined requests both succeed *)
  ( Eio.Switch.run @@ fun psw ->
    let flow =
      Eio.Net.connect ~sw:psw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
    in
    let br = Eio.Buf_read.of_flow ~max_size:16384 flow in
    Eio.Flow.copy_string
      "GET /p1 HTTP/1.1\r\n\
       Host: 127.0.0.1\r\n\
       Connection: keep-alive\r\n\
       \r\n\
       GET /p2 HTTP/1.1\r\n\
       Host: 127.0.0.1\r\n\
       Connection: close\r\n\
       \r\n"
      flow;
    let st1, _, b1 = read_http_response br in
    let st2, _, b2 = read_http_response br in
    Alcotest.(check int) "pipelined #1 status" 200 st1;
    Alcotest.(check string) "pipelined #1 body" "one" b1;
    Alcotest.(check int) "pipelined #2 status" 200 st2;
    Alcotest.(check string) "pipelined #2 body" "two" b2 );
  (* 2. Client disconnect cancels active handler promptly *)
  let closed_at = ref 0.0 in
  ( Eio.Switch.run @@ fun csw ->
    let flow =
      Eio.Net.connect ~sw:csw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
    in
    Eio.Flow.copy_string
      "GET /hang HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n" flow;
    Eio.Time.sleep clock 0.04;
    closed_at := Unix.gettimeofday ();
    Eio.Flow.close flow );
  let deadline = Unix.gettimeofday () +. 1.0 in
  while Option.is_none !cancelled_at && Unix.gettimeofday () < deadline do
    Eio.Time.sleep clock 0.01
  done;
  Eio.Promise.resolve stop_u ();
  match !cancelled_at with
  | None -> Alcotest.fail "Handler was not cancelled after client disconnect"
  | Some t_cancel ->
      let elapsed_ms = (t_cancel -. !closed_at) *. 1000.0 in
      Alcotest.(check bool)
        (Printf.sprintf
           "client disconnect cancelled handler in %.1f ms (< 300 ms)"
           elapsed_ms)
        true (elapsed_ms < 300.0)

let () =
  Alcotest.run "test_graceful_drain"
    [
      ( "Two_phase_graceful_drain",
        [
          Loopback_case.test_case
            "readiness_grace_s + Connection: close + zero dropped keep-alive \
             requests"
            `Quick test_two_phase_graceful_drain;
          Loopback_case.test_case
            "mid-request client disconnect cancellation and HTTP/1.1 pipelining"
            `Quick test_client_disconnect_cancellation_and_pipelining;
        ] );
    ]
