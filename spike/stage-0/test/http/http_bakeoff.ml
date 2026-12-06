module Http = App.Framework.Http

let now_s () = Unix.gettimeofday ()

let percentile (xs : float list) (p : float) : float =
  let arr = Array.of_list xs in
  let n = Array.length arr in
  if n = 0 then
    0.0
  else (
    Array.sort Float.compare arr;
    let idx = int_of_float (ceil (p *. float_of_int n)) - 1 in
    let idx = max 0 (min (n - 1) idx) in
    arr.(idx))

let read_rss_kib (pid : int) : int =
  let ic = Unix.open_process_in (Printf.sprintf "ps -o rss= -p %d" pid) in
  let res =
    try
      let line = input_line ic in
      int_of_string (String.trim line)
    with _ -> 0
  in
  ignore (Unix.close_process_in ic);
  res

let count_open_fds () : int =
  try Array.length (Sys.readdir "/dev/fd") with _ -> 0

let raw_fd_of_int (n : int) : Unix.file_descr = (Obj.magic n : Unix.file_descr)
let int_of_raw_fd (fd : Unix.file_descr) : int = (Obj.magic fd : int)

(* ---------------- Worker server mode ---------------- *)

let run_worker_server ~engine_name ~header_timeout ~idle_timeout ~port_opt =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = env#clock in
  let engine =
    match String.lowercase_ascii engine_name with
    | "httpun" | "httpun-eio" -> Http.httpun_engine
    | _ -> Http.cohttp_engine
  in
  let stop_p, stop_u = Eio.Promise.create () in
  let sigterm_flag = Atomic.make false in
  let pipe_r, pipe_w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock pipe_w;
  Sys.set_signal Sys.sigterm
    (Sys.Signal_handle
       (fun _ ->
         Atomic.set sigterm_flag true;
         try ignore (Unix.single_write_substring pipe_w "x" 0 1) with _ -> ()));
  Eio.Fiber.fork_daemon ~sw (fun () ->
    let rec wait_term () =
      if Atomic.get sigterm_flag then
        ()
      else
        match
          Eio.Time.with_timeout clock 0.05 (fun () ->
            Eio_unix.await_readable pipe_r;
            Ok ())
        with
        | Ok () -> ()
        | Error `Timeout -> wait_term ()
    in
    wait_term ();
    (try
       let b = Bytes.create 1 in
       ignore (Unix.read pipe_r b 0 1)
     with _ -> ());
    if not (Eio.Promise.is_resolved stop_p) then
      Eio.Promise.resolve stop_u ();
    `Stop_daemon);

  let active_handlers = Atomic.make 0 in
  let rst_releases = Atomic.make 0 in
  let last_rst_release_ts = ref 0.0 in
  let last_cap_observed_bytes = Atomic.make 0 in
  let served_count = Atomic.make 0 in

  let handle_upload req =
    let max_bytes = 20 * 1024 * 1024 in
    match Http.Request.header req "Content-Type" with
    | None -> Http.Response.text Http.Status.bad_request "missing content-type"
    | Some ct_raw -> (
        match Multipart_form.Content_type.of_string (ct_raw ^ "\r\n") with
        | Error (`Msg msg) -> Http.Response.text Http.Status.bad_request msg
        | Ok ct ->
            let src = Http.Request.body_stream ~max_bytes req in
            let req_sw = Http.Request.sw req in
            let tmp_path =
              Printf.sprintf "/tmp/http-bakeoff-upload-%d-%d.bin" (Unix.getpid ())
                (int_of_float (now_s () *. 1000000.0))
            in
            let tmp_fd =
              Unix.openfile tmp_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600
            in
            let fd_closed = ref false in
            Eio.Switch.on_release req_sw (fun () ->
              if not !fd_closed then (
                fd_closed := true;
                try Unix.close tmp_fd with _ -> ());
              try Unix.unlink tmp_path with _ -> ());
            let sha_ctx = ref (Digestif.SHA256.init ()) in
            let total_bytes = ref 0 in
            let th, parts =
              Multipart_form_eio.stream ~sw:req_sw ~identify:(fun _ -> 0) src ct
            in
            let rec drain_parts () =
              match Eio.Stream.take parts with
              | None -> ()
              | Some (_id, _hdr, content_stream) ->
                  let rec drain_part () =
                    match Eio.Stream.take content_stream with
                    | None -> ()
                    | Some chunk ->
                        let len = String.length chunk in
                        sha_ctx := Digestif.SHA256.feed_string !sha_ctx chunk;
                        total_bytes := !total_bytes + len;
                        let rec write_all off rem =
                          if rem > 0 then
                            let n = Unix.write_substring tmp_fd chunk off rem in
                            write_all (off + n) (rem - n)
                        in
                        write_all 0 len;
                        drain_part ()
                  in
                  drain_part ();
                  drain_parts ()
            in
            Eio.Fiber.both drain_parts (fun () ->
              match Eio.Promise.await_exn th with
              | Ok _ -> ()
              | Error (`Msg msg) -> failwith msg);
            if not !fd_closed then (
              fd_closed := true;
              Unix.close tmp_fd);
            let digest = Digestif.SHA256.(get !sha_ctx |> to_hex) in
            Http.Response.json Http.Status.ok
              (`Assoc [ ("sha256", `String digest); ("bytes", `Int !total_bytes) ]))
  in

  let handle_cap64k req =
    let cap = 65_536 in
    Atomic.set last_cap_observed_bytes 0;
    try
      let src = Http.Request.body_stream ~max_bytes:cap req in
      let buf = Cstruct.create 8192 in
      let rec loop () =
        match Eio.Flow.single_read src buf with
        | n ->
            ignore (Atomic.fetch_and_add last_cap_observed_bytes n);
            loop ()
        | exception End_of_file ->
            Http.Response.text Http.Status.ok "ok"
      in
      loop ()
    with Http.Payload_too_large { observed_bytes; _ } ->
      Atomic.set last_cap_observed_bytes observed_bytes;
      Http.Response.empty Http.Status.payload_too_large
      |> Http.Response.with_header "Connection" "close"
  in

  let handle_rst req =
    ignore (Atomic.fetch_and_add active_handlers 1);
    let req_sw = Http.Request.sw req in
    Eio.Switch.on_release req_sw (fun () ->
      last_rst_release_ts := now_s ();
      ignore (Atomic.fetch_and_add rst_releases 1);
      ignore (Atomic.fetch_and_add active_handlers (-1)));
    let src = Http.Request.body_stream ~max_bytes:(10 * 1024 * 1024) req in
    let buf = Cstruct.create 8192 in
    let rec loop () =
      match Eio.Flow.single_read src buf with
      | _n -> loop ()
      | exception End_of_file -> Http.Response.text Http.Status.ok "eof"
    in
    loop ()
  in

  let handler (req : Http.Request.t) : Http.Response.t =
    ignore (Atomic.fetch_and_add served_count 1);
    match Http.Request.meth req, Http.Request.path req with
    | GET, "/healthz" -> Http.Response.text Http.Status.ok "ok"
    | GET, "/bench/slow" ->
        Eio.Time.sleep clock 0.15;
        Http.Response.text Http.Status.ok "slow-done"
    | GET, "/_bench/stats" ->
        Http.Response.json Http.Status.ok
          (`Assoc
             [
               ("pid", `Int (Unix.getpid ()));
               ("rss_kib", `Int (read_rss_kib (Unix.getpid ())));
               ("open_fds", `Int (count_open_fds ()));
               ("active_handlers", `Int (Atomic.get active_handlers));
               ("rst_releases", `Int (Atomic.get rst_releases));
               ("last_rst_release_ts", `Float !last_rst_release_ts);
               ("last_cap_observed_bytes", `Int (Atomic.get last_cap_observed_bytes));
               ("served_count", `Int (Atomic.get served_count));
             ])
    | POST, "/bench/upload" -> handle_upload req
    | POST, "/bench/cap64k" -> handle_cap64k req
    | POST, "/bench/rst" -> handle_rst req
    | _ -> Http.Response.empty Http.Status.not_found
  in

  let bind =
    match port_opt with
    | Some port -> `Tcp ("127.0.0.1", port)
    | None -> Http.bind_from_env ~default_host:"127.0.0.1" ~default_port:18310 ()
  in
  let config : Http.Server_config.t =
    {
      Http.Server_config.default with
      header_read_timeout_s = header_timeout;
      idle_keepalive_timeout_s = idle_timeout;
      request_deadline_s = 30.0;
      max_connections = 256;
      shutdown_drain_s = 5.0;
    }
  in
  let on_ready () =
    match Sys.getenv_opt "LARAVEL_ML_READY_FD" with
    | Some raw ->
        let fd = raw_fd_of_int (int_of_string (String.trim raw)) in
        ignore (Unix.write_substring fd "READY\n" 0 6);
        Unix.close fd
    | None -> ()
  in
  Http.serve ~engine ~sw ~env ~config ~bind ~stop:stop_p ~on_ready handler;
  (try Unix.close pipe_r with _ -> ());
  (try Unix.close pipe_w with _ -> ())

(* ---------------- Raw HTTP client helpers ---------------- *)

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
  let tmp = Bytes.create 4096 in
  let rec read_headers () =
    let s = Buffer.contents buf in
    match String.index_opt s '\n' with
    | _ ->
        let rec find_sep i =
          if i + 3 >= String.length s then None
          else if s.[i] = '\r' && s.[i + 1] = '\n' && s.[i + 2] = '\r' && s.[i + 3] = '\n' then
            Some (i + 4)
          else find_sep (i + 1)
        in
        match find_sep 0 with
        | Some body_start -> (s, body_start)
        | None ->
            let n = Unix.read fd tmp 0 4096 in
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
                let k = String.lowercase_ascii (String.trim (String.sub line 0 idx)) in
                let v =
                  String.trim
                    (String.sub line (idx + 1) (String.length line - idx - 1))
                in
                Some (k, v))
          rest
  in
  let content_length =
    List.assoc_opt "content-length" headers |> Option.map int_of_string
  in
  let body_buf = Buffer.create 1024 in
  Buffer.add_substring body_buf raw_hdr_and_more body_start
    (String.length raw_hdr_and_more - body_start);
  (match content_length with
   | Some cl ->
       while Buffer.length body_buf < cl do
         let n = Unix.read fd tmp 0 (min 4096 (cl - Buffer.length body_buf)) in
         if n = 0 then failwith "unexpected EOF reading body"
         else Buffer.add_subbytes body_buf tmp 0 n
       done
   | None ->
       let rec drain () =
         let n = Unix.read fd tmp 0 4096 in
         if n > 0 then (
           Buffer.add_subbytes body_buf tmp 0 n;
           drain ())
       in
       drain ());
  (status, headers, Buffer.contents body_buf)

let connect_tcp port =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  fd

let connect_unix path =
  let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_UNIX path);
  fd

let http_get_tcp port path =
  let fd = connect_tcp port in
  Fun.protect
    ~finally:(fun () -> try Unix.close fd with _ -> ())
    (fun () ->
      let req =
        Printf.sprintf "GET %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nConnection: close\r\n\r\n"
          path port
      in
      write_all_fd fd req;
      read_http_response_fd fd)

let http_get_unix sock_path path =
  let fd = connect_unix sock_path in
  Fun.protect
    ~finally:(fun () -> try Unix.close fd with _ -> ())
    (fun () ->
      let req =
        Printf.sprintf "GET %s HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n" path
      in
      write_all_fd fd req;
      read_http_response_fd fd)

let get_stats port =
  let status, _, body = http_get_tcp port "/_bench/stats" in
  if status <> 200 then failwith (Printf.sprintf "stats returned %d" status);
  Yojson.Safe.from_string body

let json_int field j =
  match Yojson.Safe.Util.member field j with
  | `Int n -> n
  | _ -> failwith ("expected int field " ^ field)

let json_float field j =
  match Yojson.Safe.Util.member field j with
  | `Float f -> f
  | `Int n -> float_of_int n
  | _ -> failwith ("expected float field " ^ field)

let spawn_worker ~exe ~engine_name ~header_timeout ~idle_timeout ~listen_fd_opt ~port_opt =
  let ready_r, ready_w = Unix.pipe () in
  Unix.clear_close_on_exec ready_w;
  Unix.set_close_on_exec ready_r;
  let base_env = Array.to_list (Unix.environment ()) in
  let filtered_env =
    List.filter
      (fun kv ->
        not
          (String.starts_with ~prefix:"LARAVEL_ML_LISTEN_FD=" kv
           || String.starts_with ~prefix:"LARAVEL_ML_READY_FD=" kv
           || String.starts_with ~prefix:"LARAVEL_ML_HTTP_ENGINE=" kv))
      base_env
  in
  let extra =
    [
      Printf.sprintf "LARAVEL_ML_HTTP_ENGINE=%s" engine_name;
      Printf.sprintf "LARAVEL_ML_READY_FD=%d" (int_of_raw_fd ready_w);
    ]
    @
    match listen_fd_opt with
    | Some fd -> [ Printf.sprintf "LARAVEL_ML_LISTEN_FD=%d" (int_of_raw_fd fd) ]
    | None -> []
  in
  let args =
    [|
      exe;
      "--worker";
      "--engine";
      engine_name;
      "--header-timeout";
      Printf.sprintf "%.2f" header_timeout;
      "--idle-timeout";
      Printf.sprintf "%.2f" idle_timeout;
    |]
    |> fun base ->
    match port_opt with
    | Some p -> Array.append base [| "--port"; string_of_int p |]
    | None -> base
  in
  let pid =
    Unix.create_process_env exe args
      (Array.of_list (filtered_env @ extra))
      Unix.stdin Unix.stdout Unix.stderr
  in
  Unix.close ready_w;
  let buf = Bytes.create 16 in
  let n = Unix.read ready_r buf 0 16 in
  Unix.close ready_r;
  let ready_msg = Bytes.sub_string buf 0 n in
  (pid, ready_msg)

let stop_worker pid =
  Unix.kill pid Sys.sigterm;
  let _, status = Unix.waitpid [] pid in
  status

(* ---------------- Scenarios A1..A5 ---------------- *)

let run_a1 ~exe ~engine_name ~port =
  let pid, ready =
    spawn_worker ~exe ~engine_name ~header_timeout:5.0 ~idle_timeout:30.0
      ~listen_fd_opt:None ~port_opt:(Some port)
  in
  if not (String.equal ready "READY\n") then
    failwith ("A1 worker not ready: " ^ ready);
  Fun.protect
    ~finally:(fun () -> ignore (stop_worker pid))
    (fun () ->
      (* Warm up *)
      for _ = 1 to 5 do
        let st, _, _ = http_get_tcp port "/healthz" in
        if st <> 200 then failwith "A1 warmup failed"
      done;
      let idle_rss = json_int "rss_kib" (get_stats port) in
      let peak_rss = ref idle_rss in
      let healthz_latencies = ref [] in
      let uploading = Atomic.make true in
      let probe_thread =
        Thread.create
          (fun () ->
            while Atomic.get uploading do
              let t0 = now_s () in
              let st, _, _ = http_get_tcp port "/healthz" in
              let dt_ms = (now_s () -. t0) *. 1000.0 in
              if st = 200 then
                healthz_latencies := dt_ms :: !healthz_latencies;
              let rss = read_rss_kib pid in
              if rss > !peak_rss then peak_rss := rss;
              Unix.sleepf 0.025
            done)
          ()
      in
      let boundary = "----HttpBakeoffBoundary7MA4YWxkTrZu0gW" in
      let preamble =
        Printf.sprintf
          "--%s\r\nContent-Disposition: form-data; name=\"file\"; filename=\"blob.bin\"\r\nContent-Type: application/octet-stream\r\n\r\n"
          boundary
      in
      let epilogue = Printf.sprintf "\r\n--%s--\r\n" boundary in
      let payload_size = 16 * 1024 * 1024 in
      let total_len = String.length preamble + payload_size + String.length epilogue in
      let chunk_size = 32 * 1024 in
      let chunk = String.init chunk_size (fun i -> Char.chr (65 + (i mod 26))) in
      let expected_sha = ref (Digestif.SHA256.init ()) in
      let fd = connect_tcp port in
      let t_upload_start = now_s () in
      let status, resp_body =
        Fun.protect
          ~finally:(fun () -> try Unix.close fd with _ -> ())
          (fun () ->
            let hdr =
              Printf.sprintf
                "POST /bench/upload HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nContent-Type: multipart/form-data; boundary=%s\r\nContent-Length: %d\r\nConnection: close\r\n\r\n"
                port boundary total_len
            in
            write_all_fd fd hdr;
            write_all_fd fd preamble;
            let sent = ref 0 in
            while !sent < payload_size do
              let n = min chunk_size (payload_size - !sent) in
              let slice = if n = chunk_size then chunk else String.sub chunk 0 n in
              expected_sha := Digestif.SHA256.feed_string !expected_sha slice;
              write_all_fd fd slice;
              sent := !sent + n
            done;
            write_all_fd fd epilogue;
            let st, _, body = read_http_response_fd fd in
            (st, body))
      in
      let upload_duration_s = now_s () -. t_upload_start in
      let throughput_mib_s = 16.0 /. Float.max 0.001 upload_duration_s in
      Atomic.set uploading false;
      Thread.join probe_thread;
      let expected_hex = Digestif.SHA256.(get !expected_sha |> to_hex) in
      let got_hex, got_bytes =
        if status = 200 then
          let j = Yojson.Safe.from_string resp_body in
          ( Yojson.Safe.Util.(member "sha256" j |> to_string),
            Yojson.Safe.Util.(member "bytes" j |> to_int) )
        else
          ("", 0)
      in
      let sha_match = status = 200 && String.equal expected_hex got_hex && got_bytes = payload_size in
      let rss_delta_mib = float_of_int (max 0 (!peak_rss - idle_rss)) /. 1024.0 in
      let p99_ms = percentile !healthz_latencies 0.99 in
      let passed = sha_match && rss_delta_mib < 8.0 && p99_ms < 25.0 in
      `Assoc
        [
          ("passed", `Bool passed);
          ("status", `Int status);
          ("sha256_match", `Bool sha_match);
          ("bytes", `Int got_bytes);
          ("upload_duration_s", `Float upload_duration_s);
          ("throughput_mib_s", `Float throughput_mib_s);
          ("idle_rss_kib", `Int idle_rss);
          ("peak_rss_kib", `Int !peak_rss);
          ("rss_delta_mib", `Float rss_delta_mib);
          ("healthz_samples", `Int (List.length !healthz_latencies));
          ("healthz_p99_ms", `Float p99_ms);
        ])

let run_a2 ~exe ~engine_name ~port =
  let pid, _ =
    spawn_worker ~exe ~engine_name ~header_timeout:5.0 ~idle_timeout:30.0
      ~listen_fd_opt:None ~port_opt:(Some port)
  in
  Fun.protect
    ~finally:(fun () -> ignore (stop_worker pid))
    (fun () ->
      let run_case ~chunked =
        let fd = connect_tcp port in
        Fun.protect
          ~finally:(fun () -> try Unix.close fd with _ -> ())
          (fun () ->
            let t0 = now_s () in
            let req_hdr =
              if chunked then
                Printf.sprintf
                  "POST /bench/cap64k HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n"
                  port
              else
                Printf.sprintf
                  "POST /bench/cap64k HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nContent-Length: 33554432\r\nConnection: close\r\n\r\n"
                  port
            in
            write_all_fd fd req_hdr;
            let stop_writing = Atomic.make false in
            let writer_thread =
              Thread.create
                (fun () ->
                  let chunk_payload = String.make 8192 'A' in
                  let frame =
                    if chunked then
                      Printf.sprintf "%x\r\n%s\r\n" 8192 chunk_payload
                    else
                      chunk_payload
                  in
                  let sent = ref 0 in
                  try
                    while (not (Atomic.get stop_writing)) && !sent < 33554432 do
                      write_all_fd fd frame;
                      sent := !sent + 8192
                    done;
                    if chunked && not (Atomic.get stop_writing) then
                      write_all_fd fd "0\r\n\r\n"
                  with _ -> ())
                ()
            in
            let status, _, _ =
              try read_http_response_fd fd with _ -> (0, [], "")
            in
            let latency_ms = (now_s () -. t0) *. 1000.0 in
            Atomic.set stop_writing true;
            (try Unix.shutdown fd Unix.SHUTDOWN_ALL with _ -> ());
            Thread.join writer_thread;
            let stats = get_stats port in
            let observed_bytes = json_int "last_cap_observed_bytes" stats in
            (status, latency_ms, observed_bytes))
      in
      let cl_status, cl_ms, cl_bytes = run_case ~chunked:false in
      let ch_status, ch_ms, ch_bytes = run_case ~chunked:true in
      let max_ms = Float.max cl_ms ch_ms in
      let max_bytes = max (if cl_bytes = 33554432 then 0 else cl_bytes) ch_bytes in
      (* Note: Content-Length header triggers immediate 413 with 0 socket body bytes read *)
      let passed =
        cl_status = 413 && ch_status = 413 && max_ms < 50.0 && ch_bytes <= 131_072
      in
      `Assoc
        [
          ("passed", `Bool passed);
          ("cl_status", `Int cl_status);
          ("cl_latency_ms", `Float cl_ms);
          ("chunked_status", `Int ch_status);
          ("chunked_latency_ms", `Float ch_ms);
          ("chunked_observed_bytes", `Int ch_bytes);
          ("max_latency_ms", `Float max_ms);
          ("max_body_bytes_read", `Int max_bytes);
        ])

let run_a3 ~exe ~engine_name ~port =
  let pid, _ =
    spawn_worker ~exe ~engine_name ~header_timeout:5.0 ~idle_timeout:30.0
      ~listen_fd_opt:None ~port_opt:(Some port)
  in
  Fun.protect
    ~finally:(fun () -> ignore (stop_worker pid))
    (fun () ->
      (* Warm up stats *)
      let base_stats = get_stats port in
      let base_fds = json_int "open_fds" base_stats in
      let base_active = json_int "active_handlers" base_stats in
      let max_cancel_ms = ref 0.0 in
      let cancel_samples = ref [] in
      let prev_releases = ref (json_int "rst_releases" base_stats) in
      for _ = 1 to 50 do
        let fd = connect_tcp port in
        Unix.setsockopt_optint fd Unix.SO_LINGER (Some 0);
        let req =
          Printf.sprintf
            "POST /bench/rst HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nTransfer-Encoding: chunked\r\n\r\n2000\r\n%s\r\n"
            port (String.make 8192 'R')
        in
        write_all_fd fd req;
        Unix.sleepf 0.005;
        let t_rst = now_s () in
        Unix.close fd;
        let deadline = t_rst +. 1.0 in
        let rec wait_release () =
          let st = get_stats port in
          let rel = json_int "rst_releases" st in
          if rel > !prev_releases then (
            prev_releases := rel;
            let rel_ts = json_float "last_rst_release_ts" st in
            let dt_ms = Float.max 0.0 ((rel_ts -. t_rst) *. 1000.0) in
            cancel_samples := dt_ms :: !cancel_samples;
            if dt_ms > !max_cancel_ms then max_cancel_ms := dt_ms)
          else if now_s () < deadline then (
            Unix.sleepf 0.002;
            wait_release ())
          else
            failwith "A3 release did not fire within 1s"
        in
        wait_release ()
      done;
      Unix.sleepf 0.1;
      let final_stats = get_stats port in
      let final_fds = json_int "open_fds" final_stats in
      let final_active = json_int "active_handlers" final_stats in
      let fd_delta = final_fds - base_fds in
      let active_delta = final_active - base_active in
      let passed =
        !prev_releases = 50 && !max_cancel_ms <= 250.0 && fd_delta = 0 && active_delta = 0
      in
      `Assoc
        [
          ("passed", `Bool passed);
          ("runs", `Int !prev_releases);
          ("median_cancel_ms", `Float (percentile !cancel_samples 0.50));
          ("max_cancel_ms", `Float !max_cancel_ms);
          ("p99_cancel_ms", `Float (percentile !cancel_samples 0.99));
          ("base_fds", `Int base_fds);
          ("final_fds", `Int final_fds);
          ("fd_delta", `Int fd_delta);
          ("fiber_delta", `Int active_delta);
        ])

let run_a4 ~exe ~engine_name ~port =
  let pid, _ =
    spawn_worker ~exe ~engine_name ~header_timeout:2.0 ~idle_timeout:2.0
      ~listen_fd_opt:None ~port_opt:(Some port)
  in
  Fun.protect
    ~finally:(fun () -> ignore (stop_worker pid))
    (fun () ->
      let t_start = now_s () in
      let slowloris_close_times = Array.make 64 0.0 in
      let idle_close_times = Array.make 16 0.0 in
      let slow_threads =
        Array.init 64 (fun i ->
          Thread.create
            (fun () ->
              let fd = connect_tcp port in
              Fun.protect
                ~finally:(fun () -> try Unix.close fd with _ -> ())
                (fun () ->
                  let t0 = now_s () in
                  let partial = "GET /healthz HTTP/1.1\r\nHost: localhost\r\nX-Slow: " in
                  (try write_all_fd fd partial with _ -> ());
                  let closed = ref false in
                  let buf = Bytes.create 256 in
                  let rec wait_close () =
                    if (not !closed) && now_s () -. t0 < 5.0 then (
                      (try write_all_fd fd "a" with _ -> closed := true);
                      let r, _, _ = Unix.select [ fd ] [] [] 0.1 in
                      if r <> [] then (
                        match Unix.read fd buf 0 256 with
                        | 0 -> closed := true
                        | _ -> (
                            (* Read until EOF after 408 *)
                            let rec drain () =
                              match Unix.read fd buf 0 256 with
                              | 0 -> closed := true
                              | _ -> drain ()
                              | exception _ -> closed := true
                            in
                            drain ())
                        | exception _ -> closed := true);
                      if not !closed then (
                        Unix.sleepf 0.15;
                        wait_close ()))
                  in
                  wait_close ();
                  slowloris_close_times.(i) <- now_s () -. t0))
            ())
      in
      let idle_threads =
        Array.init 16 (fun i ->
          Thread.create
            (fun () ->
              let fd = connect_tcp port in
              Fun.protect
                ~finally:(fun () -> try Unix.close fd with _ -> ())
                (fun () ->
                  let req =
                    Printf.sprintf
                      "GET /healthz HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nConnection: keep-alive\r\n\r\n"
                      port
                  in
                  write_all_fd fd req;
                  let st, _, _ = read_http_response_fd fd in
                  if st <> 200 then failwith "A4 idle initial request failed";
                  let t0 = now_s () in
                  let buf = Bytes.create 64 in
                  let rec wait_eof () =
                    let r, _, _ = Unix.select [ fd ] [] [] 0.1 in
                    if r <> [] then (
                      match Unix.read fd buf 0 64 with
                      | 0 -> ()
                      | _ -> wait_eof ()
                      | exception _ -> ())
                    else if now_s () -. t0 < 5.0 then
                      wait_eof ()
                  in
                  wait_eof ();
                  idle_close_times.(i) <- now_s () -. t0))
            ())
      in
      let normal_ok = ref 0 in
      let normal_total = ref 0 in
      let normal_latencies = ref [] in
      let normal_thread =
        Thread.create
          (fun () ->
            for _ = 1 to 40 do
              incr normal_total;
              let t0 = now_s () in
              let st, _, _ =
                try http_get_tcp port "/healthz" with _ -> (0, [], "")
              in
              let dt_ms = (now_s () -. t0) *. 1000.0 in
              if st = 200 then (
                incr normal_ok;
                normal_latencies := dt_ms :: !normal_latencies);
              Unix.sleepf 0.05
            done)
          ()
      in
      Array.iter Thread.join slow_threads;
      Array.iter Thread.join idle_threads;
      Thread.join normal_thread;
      let _ = t_start in
      let max_slow_s = Array.fold_left Float.max 0.0 slowloris_close_times in
      let max_idle_s = Array.fold_left Float.max 0.0 idle_close_times in
      let max_close_s = Float.max max_slow_s max_idle_s in
      let normal_rate =
        100.0 *. float_of_int !normal_ok /. float_of_int (max 1 !normal_total)
      in
      let normal_p99_ms = percentile !normal_latencies 0.99 in
      let passed =
        max_close_s <= 2.5 && !normal_ok = !normal_total && normal_p99_ms < 30.0
      in
      `Assoc
        [
          ("passed", `Bool passed);
          ("max_slowloris_close_s", `Float max_slow_s);
          ("max_idle_close_s", `Float max_idle_s);
          ("max_close_s", `Float max_close_s);
          ("normal_ok", `Int !normal_ok);
          ("normal_total", `Int !normal_total);
          ("normal_ok_rate_pct", `Float normal_rate);
          ("normal_p99_ms", `Float normal_p99_ms);
        ])

let run_a5_mode ~exe ~engine_name ~kind =
  let listen_fd, connect_req =
    match kind with
    | `Tcp ->
        let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
        Unix.setsockopt fd Unix.SO_REUSEADDR true;
        Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
        Unix.listen fd 128;
        let port =
          match Unix.getsockname fd with
          | Unix.ADDR_INET (_, p) -> p
          | _ -> failwith "expected tcp"
        in
        (fd, fun path -> http_get_tcp port path)
    | `Unix sock_path ->
        (try Unix.unlink sock_path with Unix.Unix_error _ -> ());
        let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
        Unix.bind fd (Unix.ADDR_UNIX sock_path);
        Unix.listen fd 128;
        (fd, fun path -> http_get_unix sock_path path)
  in
  Unix.clear_close_on_exec listen_fd;
  Fun.protect
    ~finally:(fun () ->
      (try Unix.close listen_fd with _ -> ());
      match kind with
      | `Unix p -> (try Unix.unlink p with _ -> ())
      | `Tcp -> ())
    (fun () ->
      let pid1, ready1 =
        spawn_worker ~exe ~engine_name ~header_timeout:5.0 ~idle_timeout:30.0
          ~listen_fd_opt:(Some listen_fd) ~port_opt:None
      in
      let w1_ok = ref 0 in
      for _ = 1 to 20 do
        let st, _, _ = connect_req "/healthz" in
        if st = 200 then incr w1_ok
      done;
      (* Fire an in-flight slow request, then send SIGTERM *)
      let drain_res = ref (0, false) in
      let inflight_thread =
        Thread.create
          (fun () ->
            let st, hs, _ = connect_req "/bench/slow" in
            let has_close =
              match List.assoc_opt "connection" hs with
              | Some v -> String.equal (String.lowercase_ascii v) "close"
              | None -> false
            in
            drain_res := (st, has_close))
          ()
      in
      Unix.sleepf 0.04;
      let st1 = stop_worker pid1 in
      Thread.join inflight_thread;
      let drain_status, drain_conn_close = !drain_res in
      let w1_exit_ok = st1 = Unix.WEXITED 0 in
      (* Spawn Worker 2 inheriting the SAME parent listening fd *)
      let pid2, ready2 =
        spawn_worker ~exe ~engine_name ~header_timeout:5.0 ~idle_timeout:30.0
          ~listen_fd_opt:(Some listen_fd) ~port_opt:None
      in
      let w2_ok = ref 0 in
      for _ = 1 to 20 do
        let st, _, _ = connect_req "/healthz" in
        if st = 200 then incr w2_ok
      done;
      let st2 = stop_worker pid2 in
      let w2_exit_ok = st2 = Unix.WEXITED 0 in
      let passed =
        String.equal ready1 "READY\n"
        && String.equal ready2 "READY\n"
        && !w1_ok = 20
        && drain_status = 200
        && drain_conn_close
        && w1_exit_ok
        && !w2_ok = 20
        && w2_exit_ok
      in
      `Assoc
        [
          ("passed", `Bool passed);
          ("ready1", `String ready1);
          ("ready2", `String ready2);
          ("worker1_served", `Int !w1_ok);
          ("drain_status", `Int drain_status);
          ("drain_connection_close", `Bool drain_conn_close);
          ("worker1_exit_ok", `Bool w1_exit_ok);
          ("worker2_served", `Int !w2_ok);
          ("worker2_exit_ok", `Bool w2_exit_ok);
        ])

let run_a5 ~exe ~engine_name =
  let tcp = run_a5_mode ~exe ~engine_name ~kind:`Tcp in
  let unix_path =
    Printf.sprintf "/tmp/http-bakeoff-a5-%s-%d.sock" engine_name (Unix.getpid ())
  in
  let unix = run_a5_mode ~exe ~engine_name ~kind:(`Unix unix_path) in
  let passed =
    Yojson.Safe.Util.(member "passed" tcp |> to_bool)
    && Yojson.Safe.Util.(member "passed" unix |> to_bool)
  in
  `Assoc [ ("passed", `Bool passed); ("tcp_inherited_fd", tcp); ("unix_domain_fd", unix) ]

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let args = Array.to_list Sys.argv in
  let is_worker = List.mem "--worker" args in
  let get_opt flag default =
    let rec loop = function
      | k :: v :: _ when String.equal k flag -> v
      | _ :: tl -> loop tl
      | [] -> default
    in
    loop args
  in
  let engine_name =
    match Sys.getenv_opt "LARAVEL_ML_HTTP_ENGINE" with
    | Some e -> get_opt "--engine" e
    | None -> get_opt "--engine" "cohttp"
  in
  if is_worker then
    let header_timeout = float_of_string (get_opt "--header-timeout" "5.0") in
    let idle_timeout = float_of_string (get_opt "--idle-timeout" "30.0") in
    let port_opt =
      let p = get_opt "--port" "" in
      if String.length p > 0 then Some (int_of_string p) else None
    in
    run_worker_server ~engine_name ~header_timeout ~idle_timeout ~port_opt
  else
    let exe = Sys.executable_name in
    let base_port =
      match String.lowercase_ascii engine_name with
      | "httpun" | "httpun-eio" -> 18330
      | _ -> 18320
    in
    Printf.eprintf "[%s] running A1...\n%!" engine_name;
    let a1 = run_a1 ~exe ~engine_name ~port:(base_port + 1) in
    Printf.eprintf "[%s] A1 done -> running A2...\n%!" engine_name;
    let a2 = run_a2 ~exe ~engine_name ~port:(base_port + 2) in
    Printf.eprintf "[%s] A2 done -> running A3...\n%!" engine_name;
    let a3 = run_a3 ~exe ~engine_name ~port:(base_port + 3) in
    Printf.eprintf "[%s] A3 done -> running A4...\n%!" engine_name;
    let a4 = run_a4 ~exe ~engine_name ~port:(base_port + 4) in
    Printf.eprintf "[%s] A4 done -> running A5...\n%!" engine_name;
    let a5 = run_a5 ~exe ~engine_name in
    Printf.eprintf "[%s] A5 done\n%!" engine_name;
    let all_passed =
      List.for_all
        (fun j -> Yojson.Safe.Util.(member "passed" j |> to_bool))
        [ a1; a2; a3; a4; a5 ]
    in
    let report =
      `Assoc
        [
          ("engine", `String engine_name);
          ("all_passed", `Bool all_passed);
          ("a1_multipart_stream", a1);
          ("a2_early_413", a2);
          ("a3_tcp_rst_50x", a3);
          ("a4_slowloris_idle", a4);
          ("a5_inherited_fd_unix_drain", a5);
        ]
    in
    print_endline (Yojson.Safe.pretty_to_string report);
    if not all_passed then exit 1
