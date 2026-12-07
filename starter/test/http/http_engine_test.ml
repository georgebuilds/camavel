module Http = Camavel_http

let int_of_raw_fd (fd : Unix.file_descr) : int = (Obj.magic fd : int)

let count_open_fds () : int =
  try Array.length (Sys.readdir "/dev/fd") with _ -> 0

let write_all_fd fd s =
  let len = String.length s in
  let rec loop off =
    if off < len then
      let n = Unix.write_substring fd s off (len - off) in
      loop (off + n)
  in
  loop 0

let read_http_response_fd fd =
  let buf = Buffer.create 4096 in
  let tmp = Bytes.create 8192 in
  let rec find_sep s i =
    if i + 3 >= String.length s then None
    else if
      s.[i] = '\r' && s.[i + 1] = '\n' && s.[i + 2] = '\r' && s.[i + 3] = '\n'
    then Some (i + 4)
    else find_sep s (i + 1)
  in
  let rec read_headers () =
    let s = Buffer.contents buf in
    match find_sep s 0 with
    | Some body_start -> (s, body_start)
    | None ->
        let n = Unix.read fd tmp 0 (Bytes.length tmp) in
        if n = 0 then (s, String.length s)
        else (
          Buffer.add_subbytes buf tmp 0 n;
          read_headers ())
  in
  let raw_hdr_and_more, body_start = read_headers () in
  let header_block = String.sub raw_hdr_and_more 0 body_start in
  let lines = String.split_on_char '\n' header_block |> List.map String.trim in
  let status =
    match lines with
    | status_line :: _ -> (
        match String.split_on_char ' ' status_line with
        | _ :: code :: _ -> int_of_string code
        | _ -> 0)
    | [] -> 0
  in
  let headers =
    match lines with
    | [] -> []
    | _ :: rest ->
        List.filter_map
          (fun line ->
            match String.index_opt line ':' with
            | None -> None
            | Some idx ->
                let k =
                  String.lowercase_ascii (String.trim (String.sub line 0 idx))
                in
                let v =
                  String.trim
                    (String.sub line (idx + 1) (String.length line - idx - 1))
                in
                Some (k, v))
          rest
  in
  let body_buf = Buffer.create 4096 in
  Buffer.add_substring body_buf raw_hdr_and_more body_start
    (String.length raw_hdr_and_more - body_start);
  let is_chunked =
    match List.assoc_opt "transfer-encoding" headers with
    | Some te ->
        String.equal (String.lowercase_ascii (String.trim te)) "chunked"
    | None -> false
  in
  let content_length =
    List.assoc_opt "content-length" headers |> Option.map int_of_string
  in
  if is_chunked then (
    let rec drain () =
      match Unix.read fd tmp 0 (Bytes.length tmp) with
      | 0 -> ()
      | n ->
          Buffer.add_subbytes body_buf tmp 0 n;
          drain ()
      | exception Unix.Unix_error (Unix.ECONNRESET, _, _) -> ()
    in
    drain ();
    let raw = Buffer.contents body_buf in
    let decoded = Buffer.create (String.length raw) in
    let rec decode_chunks pos =
      match String.index_from_opt raw pos '\r' with
      | None -> ()
      | Some cr ->
          let size_hex = String.trim (String.sub raw pos (cr - pos)) in
          let sz = int_of_string ("0x" ^ size_hex) in
          if sz = 0 then ()
          else
            let data_start = cr + 2 in
            Buffer.add_substring decoded raw data_start sz;
            decode_chunks (data_start + sz + 2)
    in
    decode_chunks 0;
    (status, headers, Buffer.contents decoded))
  else (
    (match content_length with
    | Some cl ->
        while Buffer.length body_buf < cl do
          let n =
            Unix.read fd tmp 0
              (min (Bytes.length tmp) (cl - Buffer.length body_buf))
          in
          if n = 0 then failwith "unexpected EOF reading body"
          else Buffer.add_subbytes body_buf tmp 0 n
        done
    | None ->
        let rec drain () =
          match Unix.read fd tmp 0 (Bytes.length tmp) with
          | 0 -> ()
          | n ->
              Buffer.add_subbytes body_buf tmp 0 n;
              drain ()
          | exception Unix.Unix_error (Unix.ECONNRESET, _, _) -> ()
        in
        drain ());
    (status, headers, Buffer.contents body_buf))

let connect_tcp port =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  fd

let connect_unix path =
  let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_UNIX path);
  fd

let bind_ephemeral_tcp_fd () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt fd Unix.SO_REUSEADDR true;
  Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen fd 64;
  let port =
    match Unix.getsockname fd with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> failwith "expected inet sockaddr"
  in
  (fd, port)

let bind_unix_fd path =
  (try Unix.unlink path with Unix.Unix_error _ -> ());
  let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.bind fd (Unix.ADDR_UNIX path);
  Unix.listen fd 64;
  fd

(* ---------------- Subprocess worker mode ---------------- *)

let run_worker_mode () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = (env#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let bind =
    match
      Http.Server.bind_from_env ~default_host:"127.0.0.1" ~default_port:0 ()
    with
    | Ok b -> b
    | Error err -> failwith (Format.asprintf "%a" Http.Fd_import.pp_error err)
  in
  let ready_fd_opt =
    match Http.Fd_import.ready_pipe_from_env () with
    | Ok opt -> opt
    | Error err -> failwith (Format.asprintf "%a" Http.Fd_import.pp_error err)
  in
  let stop = Http.Server.install_signal_stop ~sw ~clock () in
  let handler (req : Http.Request.t) : Http.Response.t =
    match (Http.Request.meth req, Http.Request.path req) with
    | GET, "/healthz" -> Http.Response.text Http.Status.ok "worker-ok"
    | GET, "/slow-drain" ->
        Eio.Time.sleep clock 0.45;
        Http.Response.text Http.Status.ok "drained-ok"
    | _ -> Http.Response.empty Http.Status.not_found
  in
  let on_ready () =
    Option.iter Http.Fd_import.signal_ready_and_close ready_fd_opt
  in
  let config = { Http.Server.Config.default with shutdown_drain_s = 3.0 } in
  Http.Server.serve ~sw ~env ~config ~bind ~stop ~on_ready handler

let spawn_worker ~listen_fd =
  let ready_r, ready_w = Unix.pipe () in
  Unix.clear_close_on_exec listen_fd;
  Unix.clear_close_on_exec ready_w;
  Unix.set_close_on_exec ready_r;
  let base_env =
    Array.to_list (Unix.environment ())
    |> List.filter (fun kv ->
        not
          (String.starts_with ~prefix:"CAMAVEL_LISTEN_FD=" kv
          || String.starts_with ~prefix:"CAMAVEL_READY_FD=" kv))
  in
  let extra =
    [
      Printf.sprintf "CAMAVEL_LISTEN_FD=%d" (int_of_raw_fd listen_fd);
      Printf.sprintf "CAMAVEL_READY_FD=%d" (int_of_raw_fd ready_w);
    ]
  in
  let exe = Sys.executable_name in
  let pid =
    Unix.create_process_env exe [| exe; "--worker" |]
      (Array.of_list (base_env @ extra))
      Unix.stdin Unix.stdout Unix.stderr
  in
  Unix.close ready_w;
  let buf = Bytes.create 32 in
  let n = Unix.read ready_r buf 0 32 in
  Unix.close ready_r;
  (pid, Bytes.sub_string buf 0 n)

(* ---------------- In-process server helper ---------------- *)

let with_test_server ?(config = Http.Server.Config.default) handler fn =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let listen_fd, port = bind_ephemeral_tcp_fd () in
  let stop_p, stop_u = Eio.Promise.create () in
  let ready_p, ready_u = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Http.Server.serve ~sw ~env ~config ~bind:(`Inherited_fd listen_fd)
        ~stop:stop_p
        ~on_ready:(fun () -> Eio.Promise.resolve ready_u ())
        handler);
  Eio.Promise.await ready_p;
  Fun.protect
    ~finally:(fun () ->
      if not (Eio.Promise.is_resolved stop_p) then Eio.Promise.resolve stop_u ();
      try Unix.close listen_fd with Unix.Unix_error _ -> ())
    (fun () -> fn ~env ~port)

(* ---------------- Streaming, timeout, and RST tests ---------------- *)

let test_8mib_streaming_roundtrip () =
  let payload_size = 8 * 1024 * 1024 in
  let chunk_unit =
    String.init 65536 (fun i -> Char.chr (((i * 31) + 17) land 0xff))
  in
  let expected_sha =
    let ctx = ref (Digestif.SHA256.init ()) in
    for _ = 1 to payload_size / String.length chunk_unit do
      ctx := Digestif.SHA256.feed_string !ctx chunk_unit
    done;
    Digestif.SHA256.(get !ctx |> to_hex)
  in
  let handler (req : Http.Request.t) : Http.Response.t =
    match (Http.Request.meth req, Http.Request.path req) with
    | POST, "/stream-echo" ->
        let src = Http.Request.body_stream ~max_bytes:(16 * 1024 * 1024) req in
        let ctx = ref (Digestif.SHA256.init ()) in
        let total = ref 0 in
        let buf = Cstruct.create 32768 in
        let rec drain () =
          match Eio.Flow.single_read src buf with
          | n ->
              let s = Cstruct.to_string (Cstruct.sub buf 0 n) in
              ctx := Digestif.SHA256.feed_string !ctx s;
              total := !total + n;
              drain ()
          | exception End_of_file -> ()
        in
        drain ();
        let digest = Digestif.SHA256.(get !ctx |> to_hex) in
        let headers =
          Http.Headers.of_list
            [
              ("X-Upload-Sha256", digest);
              ("X-Upload-Bytes", string_of_int !total);
            ]
        in
        Http.Response.stream ~headers ~length:(Int64.of_int payload_size)
          Http.Status.ok (fun sink ->
            for _ = 1 to payload_size / String.length chunk_unit do
              Eio.Flow.copy_string chunk_unit sink
            done)
    | _ -> Http.Response.empty Http.Status.not_found
  in
  with_test_server handler @@ fun ~env:_ ~port ->
  let status, upload_sha, upload_bytes, resp_len, resp_sha =
    Eio_unix.run_in_systhread (fun () ->
        let fd = connect_tcp port in
        Fun.protect
          ~finally:(fun () -> try Unix.close fd with _ -> ())
          (fun () ->
            let req_hdr =
              Printf.sprintf
                "POST /stream-echo HTTP/1.1\r\n\
                 Host: 127.0.0.1:%d\r\n\
                 Content-Length: %d\r\n\
                 Connection: close\r\n\
                 \r\n"
                port payload_size
            in
            write_all_fd fd req_hdr;
            for _ = 1 to payload_size / String.length chunk_unit do
              write_all_fd fd chunk_unit
            done;
            let status, headers, body = read_http_response_fd fd in
            let resp_sha = Digestif.SHA256.(digest_string body |> to_hex) in
            ( status,
              List.assoc_opt "x-upload-sha256" headers,
              List.assoc_opt "x-upload-bytes" headers,
              String.length body,
              resp_sha )))
  in
  Alcotest.(check int) "200 status" 200 status;
  Alcotest.(check (option string))
    "upload sha256 matches" (Some expected_sha) upload_sha;
  Alcotest.(check (option string))
    "upload bytes matches"
    (Some (string_of_int payload_size))
    upload_bytes;
  Alcotest.(check int) "streamed response bytes" payload_size resp_len;
  Alcotest.(check string) "response sha256 matches" expected_sha resp_sha

let test_timeouts_and_rst_cancellation () =
  let rst_released = Atomic.make false in
  let rst_release_ts = ref 0.0 in
  let handler_started = Atomic.make false in
  let config =
    {
      Http.Server.Config.default with
      header_read_timeout_s = 0.12;
      request_deadline_s = 0.12;
      idle_keepalive_timeout_s = 0.5;
    }
  in
  let handler ~clock (req : Http.Request.t) : Http.Response.t =
    match (Http.Request.meth req, Http.Request.path req) with
    | GET, "/slow" ->
        Eio.Time.sleep clock 2.0;
        Http.Response.text Http.Status.ok "never"
    | POST, "/rst" ->
        let req_sw = Http.Request.sw req in
        Eio.Switch.on_release req_sw (fun () ->
            rst_release_ts := Unix.gettimeofday ();
            Atomic.set rst_released true);
        Atomic.set handler_started true;
        let src = Http.Request.body_stream ~max_bytes:(10 * 1024 * 1024) req in
        let buf = Cstruct.create 4096 in
        let rec loop () =
          match Eio.Flow.single_read src buf with
          | _ -> loop ()
          | exception End_of_file -> Http.Response.text Http.Status.ok "done"
        in
        loop ()
    | _ -> Http.Response.text Http.Status.ok "ok"
  in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = (env#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let listen_fd, port = bind_ephemeral_tcp_fd () in
  let stop_p, stop_u = Eio.Promise.create () in
  let ready_p, ready_u = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Http.Server.serve ~sw ~env ~config ~bind:(`Inherited_fd listen_fd)
        ~stop:stop_p
        ~on_ready:(fun () -> Eio.Promise.resolve ready_u ())
        (handler ~clock));
  Eio.Promise.await ready_p;
  let baseline_fds = count_open_fds () in
  Fun.protect
    ~finally:(fun () ->
      if not (Eio.Promise.is_resolved stop_p) then Eio.Promise.resolve stop_u ();
      try Unix.close listen_fd with Unix.Unix_error _ -> ())
    (fun () ->
      (* 1. Header read timeout -> 408 + Connection: close *)
      let st, hdrs, _ =
        Eio_unix.run_in_systhread (fun () ->
            let fd = connect_tcp port in
            Fun.protect
              ~finally:(fun () -> try Unix.close fd with _ -> ())
              (fun () ->
                write_all_fd fd "GET /healthz HTTP/1.1\r\nHost: 127.0.0.1";
                read_http_response_fd fd))
      in
      Alcotest.(check int) "header timeout 408" 408 st;
      Alcotest.(check (option string))
        "header timeout Connection: close" (Some "close")
        (List.assoc_opt "connection" hdrs);
      (* 2. Request deadline -> 408 + Connection: close *)
      let st, hdrs, body =
        Eio_unix.run_in_systhread (fun () ->
            let fd = connect_tcp port in
            Fun.protect
              ~finally:(fun () -> try Unix.close fd with _ -> ())
              (fun () ->
                write_all_fd fd
                  "GET /slow HTTP/1.1\r\n\
                   Host: 127.0.0.1\r\n\
                   Accept: application/json\r\n\
                   \r\n";
                read_http_response_fd fd))
      in
      Alcotest.(check int) "request deadline 408" 408 st;
      Alcotest.(check (option string))
        "request deadline Connection: close" (Some "close")
        (List.assoc_opt "connection" hdrs);
      Alcotest.(check string)
        "request deadline JSON error" "request_timeout"
        Yojson.Safe.Util.(
          Yojson.Safe.from_string body |> member "error" |> to_string);
      (* 3. Client TCP RST -> req_sw released within 250ms *)
      let rst_sent_ts =
        Eio_unix.run_in_systhread (fun () ->
            let fd = connect_tcp port in
            write_all_fd fd
              "POST /rst HTTP/1.1\r\n\
               Host: 127.0.0.1\r\n\
               Content-Length: 10485760\r\n\
               \r\n\
               hello";
            while not (Atomic.get handler_started) do
              Unix.sleepf 0.005
            done;
            Unix.setsockopt_optint fd Unix.SO_LINGER (Some 0);
            let ts = Unix.gettimeofday () in
            Unix.close fd;
            ts)
      in
      let deadline = Unix.gettimeofday () +. 0.5 in
      while
        (not (Atomic.get rst_released)) && Unix.gettimeofday () < deadline
      do
        Eio.Time.sleep clock 0.005
      done;
      Alcotest.(check bool)
        "RST released request switch" true (Atomic.get rst_released);
      let elapsed_ms = (!rst_release_ts -. rst_sent_ts) *. 1000.0 in
      Alcotest.(check bool)
        (Printf.sprintf "RST release within 250ms (got %.2f ms)" elapsed_ms)
        true (elapsed_ms <= 250.0);
      Eio.Time.sleep clock 0.02;
      let after_fds = count_open_fds () in
      Alcotest.(check bool)
        (Printf.sprintf "no fd leak (before=%d after=%d)" baseline_fds after_fds)
        true
        (after_fds <= baseline_fds + 2))

(* ---------------- Early 413 body-cap tests ---------------- *)

let test_early_413_fixed_and_chunked () =
  let cap = 65_536 in
  let total_16mib = 16 * 1024 * 1024 in
  let server_bytes_read = Atomic.make 0 in
  let raw_handler (req : Http.Request.t) : Http.Response.t =
    let src = Http.Request.body_stream ~max_bytes:cap req in
    let buf = Cstruct.create 8192 in
    let rec loop () =
      match Eio.Flow.single_read src buf with
      | n ->
          ignore (Atomic.fetch_and_add server_bytes_read n);
          loop ()
      | exception End_of_file -> Http.Response.text Http.Status.ok "ok"
    in
    loop ()
  in
  let capped_handler =
    Http.Middleware.with_body_cap ~max_bytes:cap raw_handler
  in
  with_test_server capped_handler @@ fun ~env:_ ~port ->
  (* 1. Fixed-length 16 MiB Content-Length rejected BEFORE reading any body bytes *)
  Atomic.set server_bytes_read 0;
  let st, hdrs, _ =
    Eio_unix.run_in_systhread (fun () ->
        let fd = connect_tcp port in
        Fun.protect
          ~finally:(fun () -> try Unix.close fd with _ -> ())
          (fun () ->
            let req_hdr =
              Printf.sprintf
                "POST /upload HTTP/1.1\r\n\
                 Host: 127.0.0.1:%d\r\n\
                 Content-Length: %d\r\n\
                 \r\n"
                port total_16mib
            in
            write_all_fd fd req_hdr;
            read_http_response_fd fd))
  in
  Alcotest.(check int) "fixed-length 413" 413 st;
  Alcotest.(check (option string))
    "fixed-length Connection: close" (Some "close")
    (List.assoc_opt "connection" hdrs);
  Alcotest.(check int)
    "fixed-length 0 body bytes read" 0
    (Atomic.get server_bytes_read);
  (* 2. Chunked 16 MiB body aborted early after <= 131_072 bytes *)
  Atomic.set server_bytes_read 0;
  let st, hdrs, _ =
    Eio_unix.run_in_systhread (fun () ->
        let fd = connect_tcp port in
        Fun.protect
          ~finally:(fun () -> try Unix.close fd with _ -> ())
          (fun () ->
            let req_hdr =
              Printf.sprintf
                "POST /upload HTTP/1.1\r\n\
                 Host: 127.0.0.1:%d\r\n\
                 Transfer-Encoding: chunked\r\n\
                 \r\n"
                port
            in
            write_all_fd fd req_hdr;
            let chunk_data = String.make 8192 'a' in
            let chunk_wire = Printf.sprintf "2000\r\n%s\r\n" chunk_data in
            let sent = ref 0 in
            (try
               while !sent < total_16mib do
                 write_all_fd fd chunk_wire;
                 sent := !sent + 8192;
                 let r, _, _ = Unix.select [ fd ] [] [] 0.0 in
                 if r <> [] then raise Exit
               done;
               write_all_fd fd "0\r\n\r\n"
             with Exit | Unix.Unix_error _ -> ());
            read_http_response_fd fd))
  in
  let read_bytes = Atomic.get server_bytes_read in
  Alcotest.(check int) "chunked 413" 413 st;
  Alcotest.(check (option string))
    "chunked Connection: close" (Some "close")
    (List.assoc_opt "connection" hdrs);
  Alcotest.(check bool)
    (Printf.sprintf "chunked bytes read %d <= 131072" read_bytes)
    true (read_bytes <= 131_072)

(* ---------------- Inherited FD handoff and drain tests ---------------- *)

let rec waitpid_eintr pid =
  match Unix.waitpid [] pid with
  | res -> res
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_eintr pid

let verify_two_worker_handoff ~listen_fd ~connect_client =
  (* Worker 1 *)
  let pid1, ready1 = spawn_worker ~listen_fd in
  Alcotest.(check string) "worker 1 READY\\n" "READY\n" ready1;
  let inflight_res = ref None in
  let request_sent = Atomic.make false in
  let inflight_thread =
    Thread.create
      (fun () ->
        let fd = connect_client () in
        Fun.protect
          ~finally:(fun () -> try Unix.close fd with _ -> ())
          (fun () ->
            write_all_fd fd
              "GET /slow-drain HTTP/1.1\r\n\
               Host: localhost\r\n\
               Connection: keep-alive\r\n\
               \r\n";
            Atomic.set request_sent true;
            inflight_res := Some (read_http_response_fd fd)))
      ()
  in
  while not (Atomic.get request_sent) do
    Unix.sleepf 0.005
  done;
  Unix.sleepf 0.05;
  Unix.kill pid1 Sys.sigterm;
  Thread.join inflight_thread;
  let _, status1 = waitpid_eintr pid1 in
  Alcotest.(check bool) "worker 1 exited 0" true (status1 = Unix.WEXITED 0);
  (match !inflight_res with
  | Some (st, hdrs, body) ->
      Alcotest.(check int) "worker 1 drained in-flight 200" 200 st;
      Alcotest.(check string) "worker 1 drained body" "drained-ok" body;
      Alcotest.(check (option string))
        "worker 1 forced Connection: close on drain" (Some "close")
        (List.assoc_opt "connection" hdrs)
  | None -> Alcotest.fail "in-flight request did not finish");
  (* Worker 2 inherits the EXACT same parent listening fd *)
  let pid2, ready2 = spawn_worker ~listen_fd in
  Alcotest.(check string) "worker 2 READY\\n" "READY\n" ready2;
  let fd2 = connect_client () in
  let st2, _, body2 =
    Fun.protect
      ~finally:(fun () -> try Unix.close fd2 with _ -> ())
      (fun () ->
        write_all_fd fd2
          "GET /healthz HTTP/1.1\r\n\
           Host: localhost\r\n\
           Connection: close\r\n\
           \r\n";
        read_http_response_fd fd2)
  in
  Alcotest.(check int) "worker 2 healthz 200" 200 st2;
  Alcotest.(check string) "worker 2 body" "worker-ok" body2;
  Unix.kill pid2 Sys.sigterm;
  let _, status2 = waitpid_eintr pid2 in
  Alcotest.(check bool) "worker 2 exited 0" true (status2 = Unix.WEXITED 0)

let test_inherited_fd_tcp_and_unix_handoff () =
  (* 1. Parent-owned TCP socket handed across 2 worker lifetimes *)
  let tcp_fd, port = bind_ephemeral_tcp_fd () in
  Fun.protect
    ~finally:(fun () -> try Unix.close tcp_fd with _ -> ())
    (fun () ->
      verify_two_worker_handoff ~listen_fd:tcp_fd ~connect_client:(fun () ->
          connect_tcp port));
  (* 2. Parent-owned Unix domain socket handed across 2 worker lifetimes *)
  let sock_path =
    Printf.sprintf "./camavel_http_handoff_%d.sock" (Unix.getpid ())
  in
  let unix_fd = bind_unix_fd sock_path in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.close unix_fd with _ -> ());
      try Unix.unlink sock_path with _ -> ())
    (fun () ->
      verify_two_worker_handoff ~listen_fd:unix_fd ~connect_client:(fun () ->
          connect_unix sock_path));
  (* 3. Direct Unix_domain bind in Server.serve *)
  let direct_sock =
    Printf.sprintf "./camavel_http_direct_%d.sock" (Unix.getpid ())
  in
  Fun.protect
    ~finally:(fun () -> try Unix.unlink direct_sock with _ -> ())
    (fun () ->
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let stop_p, stop_u = Eio.Promise.create () in
      let ready_p, ready_u = Eio.Promise.create () in
      Eio.Fiber.fork ~sw (fun () ->
          Http.Server.serve ~sw ~env ~config:Http.Server.Config.default
            ~bind:(`Unix_domain direct_sock) ~stop:stop_p
            ~on_ready:(fun () -> Eio.Promise.resolve ready_u ())
            (fun _ -> Http.Response.text Http.Status.ok "unix-direct"));
      Eio.Promise.await ready_p;
      let st, _, body =
        Eio_unix.run_in_systhread (fun () ->
            let fd = connect_unix direct_sock in
            Fun.protect
              ~finally:(fun () -> try Unix.close fd with _ -> ())
              (fun () ->
                write_all_fd fd
                  "GET / HTTP/1.1\r\n\
                   Host: localhost\r\n\
                   Connection: close\r\n\
                   \r\n";
                read_http_response_fd fd))
      in
      Eio.Promise.resolve stop_u ();
      Alcotest.(check int) "unix direct 200" 200 st;
      Alcotest.(check string) "unix direct body" "unix-direct" body)

let test_fd_import_errors () =
  let var = "CAMAVEL_TEST_BAD_FD" in
  Unix.putenv var "not_an_int";
  (match Http.Fd_import.listening_socket_from_env ~var () with
  | Error (Http.Fd_import.Invalid_env_value _) -> ()
  | _ -> Alcotest.fail "expected Invalid_env_value");
  let pr, pw = Unix.pipe () in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.close pr with _ -> ());
      try Unix.close pw with _ -> ())
    (fun () ->
      Unix.putenv var (string_of_int (int_of_raw_fd pr));
      match Http.Fd_import.listening_socket_from_env ~var () with
      | Error (Http.Fd_import.Not_a_socket _) -> ()
      | _ -> Alcotest.fail "expected Not_a_socket");
  Unix.putenv var "99999";
  (match Http.Fd_import.listening_socket_from_env ~var () with
  | Error (Http.Fd_import.Not_a_valid_fd _) -> ()
  | _ -> Alcotest.fail "expected Not_a_valid_fd");
  Unix.putenv var ""

let () =
  if Array.length Sys.argv >= 2 && String.equal Sys.argv.(1) "--worker" then
    run_worker_mode ()
  else
    Alcotest.run "http_engine_test"
      [
        ( "streaming_and_timeouts",
          [
            Alcotest.test_case "8 MiB streaming SHA-256 round-trip" `Quick
              test_8mib_streaming_roundtrip;
            Alcotest.test_case "408 header/request deadlines and TCP RST cancel"
              `Quick test_timeouts_and_rst_cancellation;
          ] );
        ( "body_cap_413",
          [
            Alcotest.test_case "early 413 on 16 MiB fixed-length and chunked"
              `Quick test_early_413_fixed_and_chunked;
          ] );
        ( "fd_import_and_drain",
          [
            Alcotest.test_case
              "inherited TCP & Unix fd handoff across 2 workers with SIGTERM \
               drain"
              `Quick test_inherited_fd_tcp_and_unix_handoff;
            Alcotest.test_case "Fd_import error diagnostics" `Quick
              test_fd_import_errors;
          ] );
      ]
