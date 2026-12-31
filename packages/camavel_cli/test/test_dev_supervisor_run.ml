(* End-to-end development-supervisor tests driven by a fake Dune RPC socket and a
   tiny ready-signalling worker. These cover startup, proxy hot-reload, build
   failure overlays, direct-fd overlays, and graceful SIGTERM shutdown. *)

module Dev = Camavel_cli.Dev_supervisor
module Http = Camavel_http
module T = Dev.For_tests

let contains_sub haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let strip_cr s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun n -> rm_rf (Filename.concat path n)) (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

(* Unix socket paths are limited to about 100 bytes, and the macOS temporary
   directory uses most of them. Dune's Linux sandbox allows only its own
   temporary directory, which is short. *)
let short_temp_dir () =
  let dir = Filename.get_temp_dir_name () in
  if String.length dir > 40 then "/tmp" else dir

let with_temp_dir prefix fn =
  let dir =
    Filename.concat (short_temp_dir ())
      (Printf.sprintf "%s_%d_%06x" prefix (Unix.getpid ())
         (Random.bits () land 0xFFFFFF))
  in
  rm_rf dir;
  Unix.mkdir dir 0o755;
  Fun.protect
    ~finally:(fun () -> try rm_rf dir with _ -> ())
    (fun () -> fn dir)

let rec mkdir_p path =
  if path = "" || path = "." || path = "/" || Sys.file_exists path then ()
  else (
    mkdir_p (Filename.dirname path);
    try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let write_file ?(perm = 0o644) path content =
  mkdir_p (Filename.dirname path);
  Out_channel.with_open_bin path (fun oc ->
      Out_channel.output_string oc content);
  Unix.chmod path perm

let with_env key value fn =
  let previous = Sys.getenv_opt key in
  (match value with
  | Some v -> Unix.putenv key v
  | None -> ( try Unix.unsetenv key with _ -> ()));
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some v -> Unix.putenv key v
      | None -> ( try Unix.unsetenv key with _ -> ()))
    fn

(* Runs [fn log] with stderr redirected; [log ()] returns what was printed. *)
let with_captured_stderr path fn =
  flush stderr;
  let saved = Unix.dup ~cloexec:true Unix.stderr in
  let fd =
    Unix.openfile path
      [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND; Unix.O_CLOEXEC ]
      0o600
  in
  Unix.dup2 ~cloexec:false fd Unix.stderr;
  Unix.close fd;
  Fun.protect
    ~finally:(fun () ->
      flush stderr;
      Unix.dup2 ~cloexec:false saved Unix.stderr;
      Unix.close saved)
    (fun () ->
      fn (fun () ->
          flush stderr;
          In_channel.with_open_bin path In_channel.input_all))

let free_port () =
  let sock = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close sock)
    (fun () ->
      Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname sock with
      | Unix.ADDR_INET (_, port) -> port
      | _ -> failwith "expected an inet socket")

let worker_script =
  "#!/bin/sh\n\
   echo \"${CAMAVEL_VITE_ORIGIN:-unset}\" > \"$(dirname \"$0\")/vite_origin\"\n\
   printf 'READY\\n' >&4\n\
   exec python3 -c '\n\
   import socket\n\
   s = socket.socket(fileno=3)\n\
   s.setblocking(True)\n\
   while True:\n\
   \x20   try:\n\
   \x20       conn, _ = s.accept()\n\
   \x20       try:\n\
   \x20           conn.recv(65536)\n\
   \x20           conn.sendall(b\"HTTP/1.1 200 OK\\r\\nContent-Type: \
   text/plain\\r\\nContent-Length: 7\\r\\n\\r\\nproxied\")\n\
   \x20       finally:\n\
   \x20           conn.close()\n\
   \x20   except OSError:\n\
   \x20       break\n\
   '\n"

(* A fake Dune RPC endpoint: consumes the two reachability probes, then speaks
   just enough of the direct-csexp protocol to drive progress callbacks. *)
let serve_fake_dune_rpc ~success_once ~sw ~net ~socket_path ~fail_ref
    ~rebuild_ref =
  let server = Eio.Net.listen ~sw ~backlog:8 net (`Unix socket_path) in
  Eio.Fiber.fork ~sw (fun () ->
      let close_probe () =
        let flow, _ = Eio.Net.accept ~sw server in
        Eio.Flow.close flow
      in
      close_probe ();
      close_probe ();
      let flow, _ = Eio.Net.accept ~sw server in
      let chan =
        T.eio_chan_create
          (flow :> [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t)
      in
      let read_request () = T.eio_chan_read chan () in
      ignore (read_request ());
      T.eio_chan_write chan [ Csexp.Atom "ok" ] ();
      ignore (read_request ());
      T.eio_chan_write chan [ Csexp.Atom "ok" ] ();
      let sent_success = ref false in
      let rec loop () =
        match read_request () with
        | None -> ()
        | Some _ ->
            let reply =
              if !fail_ref then Csexp.Atom "6:Failed"
              else if !rebuild_ref then (
                rebuild_ref := false;
                Csexp.Atom "7:Success")
              else if success_once && !sent_success then Csexp.Atom "ok"
              else (
                sent_success := true;
                Csexp.Atom "7:Success")
            in
            T.eio_chan_write chan [ reply ] ();
            loop ()
      in
      try loop () with _ -> ());
  server

let wait_until ~clock ~timeout_s ~label probe =
  let deadline = Eio.Time.now clock +. timeout_s in
  let rec loop () =
    match probe () with
    | Some v -> v
    | None ->
        if Eio.Time.now clock > deadline then
          Alcotest.fail ("timed out waiting for " ^ label)
        else (
          Eio.Time.sleep clock 0.05;
          loop ())
  in
  loop ()

let http_get ~client ?headers url =
  Http.Client.get ~timeout_s:2.0 ?headers client url

let test_supervisor_hot_reload_and_build_failure () =
  with_temp_dir "camavel_dev_run" (fun app_root ->
      with_env "CAMAVEL_VITE_ORIGIN" None @@ fun () ->
      with_captured_stderr (Filename.concat app_root "stderr.log")
      @@ fun stderr_log ->
      with_env "CAMAVEL_RPC_BACKEND" (Some "csexp-fallback") @@ fun () ->
      with_env "DUNE_RPC" None @@ fun () ->
      let dune_root = app_root in
      let rpc_socket = Filename.concat dune_root "_build/.rpc/dune" in
      mkdir_p (Filename.dirname rpc_socket);
      let worker_exe =
        Filename.concat dune_root "_build/default/bin/main.exe"
      in
      write_file ~perm:0o755 worker_exe worker_script;
      let port = free_port () in
      let socket_dir = Filename.concat app_root "storage/dev" in
      mkdir_p socket_dir;
      let stale_worker = Filename.concat socket_dir "worker-99.sock" in
      let stale_w = Filename.concat socket_dir "w-old.sock" in
      let keep_file = Filename.concat socket_dir "keep.txt" in
      write_file stale_worker "stale";
      write_file stale_w "stale";
      write_file keep_file "keep";
      let config : Dev.config =
        {
          dune_root;
          app_root;
          frontend = Camavel_cli.Project_context.Vue_ts;
          host = "127.0.0.1";
          port;
          mode = Dev.Proxy_unix_fd;
          worker_target = "bin/main.exe";
          extra_watch_targets = [ "@frontend/build" ];
          socket_dir = "storage/dev";
          drain_timeout_s = 2.0;
          ready_timeout_s = 5.0;
          swap_park_timeout_s = 2.0;
          vite_enabled = true;
          vite_port = free_port ();
          json_events = false;
        }
      in
      Eio_main.run @@ fun env ->
      let net = Eio.Stdenv.net env in
      let clock = Eio.Stdenv.clock env in
      Eio.Switch.run @@ fun sw ->
      let fail_ref = ref false in
      let rebuild_ref = ref false in
      let server =
        serve_fake_dune_rpc ~success_once:false ~sw ~net ~socket_path:rpc_socket
          ~fail_ref ~rebuild_ref
      in
      let done_p, done_u = Eio.Promise.create () in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          Dev.run ~sw ~env ~config;
          if not (Eio.Promise.is_resolved done_p) then
            Eio.Promise.resolve done_u ();
          `Stop_daemon);
      let stop_supervisor () =
        if not (Eio.Promise.is_resolved done_p) then (
          (try Unix.kill (Unix.getpid ()) Sys.sigterm with _ -> ());
          try
            Eio.Time.with_timeout_exn clock 5.0 (fun () ->
                Eio.Promise.await done_p)
          with _ -> ())
      in
      Fun.protect ~finally:stop_supervisor @@ fun () ->
      let client = Http.Client.make ~net ~clock () in
      let url = Printf.sprintf "http://127.0.0.1:%d/" port in

      (* Wait for worker READY and the proxied response. *)
      let resp =
        wait_until ~clock ~timeout_s:10.0 ~label:"proxied worker response"
          (fun () ->
            match http_get ~client url with
            | Ok r when r.status = 200 && r.body = "proxied" -> Some r
            | Ok _ -> None
            | Error _ -> None)
      in
      Alcotest.(check int) "proxied status" 200 resp.status;
      Alcotest.(check string) "proxied body" "proxied" resp.body;
      (* F-052: this project does not have Vite installed. *)
      Alcotest.(check bool)
        "missing Vite is reported" true
        (contains_sub (stderr_log ()) "Run npm install");
      Alcotest.(check string)
        "the worker is not pointed at a Vite server that is not running" "unset"
        (In_channel.with_open_bin
           (Filename.concat (Filename.dirname worker_exe) "vite_origin")
           In_channel.input_all
        |> String.trim);
      Alcotest.(check bool)
        "stale worker socket removed" false
        (Sys.file_exists stale_worker);
      Alcotest.(check bool)
        "stale short worker socket removed" false (Sys.file_exists stale_w);
      Alcotest.(check bool)
        "unrelated socket dir file kept" true
        (Sys.file_exists keep_file);

      (* SSE endpoint opens a stream, writes the connected comment, and
         unsubscribes when the client disconnects. *)
      let sse_flow =
        Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
      in
      Eio.Flow.copy_string
        (Printf.sprintf
           "GET /_dev/events HTTP/1.1\r\n\
            Host: 127.0.0.1:%d\r\n\
            Accept: text/event-stream\r\n\
            \r\n"
           port)
        sse_flow;
      let sse_reader = Eio.Buf_read.of_flow ~max_size:4096 sse_flow in
      let rec drain_sse_headers () =
        let line = strip_cr (Eio.Buf_read.line sse_reader) in
        if line <> "" then drain_sse_headers ()
      in
      drain_sse_headers ();
      let chunk_line = strip_cr (Eio.Buf_read.line sse_reader) in
      let sse_prefix =
        match int_of_string_opt ("0x" ^ String.trim chunk_line) with
        | Some n when n > 0 -> Eio.Buf_read.take n sse_reader
        | _ -> Eio.Buf_read.take 12 sse_reader
      in
      Alcotest.(check bool)
        "SSE stream starts with connected comment" true
        (contains_sub sse_prefix ": connected");
      Eio.Flow.close sse_flow;

      (* JSON-preferring requests still proxy to the worker while healthy. *)
      (match http_get ~client ~headers:[ ("X-Inertia", "true") ] url with
      | Ok r ->
          Alcotest.(check int) "inertia proxy status" 200 r.status;
          Alcotest.(check string) "inertia proxy body" "proxied" r.body
      | Error e ->
          Alcotest.fail
            ("inertia proxy request failed: " ^ Http.Client.error_to_string e));

      (* A redundant success with unchanged worker bytes is a Melange-only
         rebuild and must not respawn the worker. *)
      rebuild_ref := true;
      Eio.Time.sleep clock 0.2;
      (match http_get ~client url with
      | Ok r when r.status = 200 && r.body = "proxied" -> ()
      | _ -> Alcotest.fail "worker was disturbed by a Melange-only rebuild");

      (* Flip the fake build to failure and wait for the HTML overlay. *)
      fail_ref := true;
      let overlay =
        wait_until ~clock ~timeout_s:10.0 ~label:"build failure overlay"
          (fun () ->
            match http_get ~client ~headers:[ ("Accept", "text/html") ] url with
            | Ok r
              when r.status = 500 && contains_sub r.body "Compilation error" ->
                Some r
            | _ -> None)
      in
      Alcotest.(check int) "overlay status" 500 overlay.status;
      Alcotest.(check bool)
        "overlay explains build failure" true
        (contains_sub overlay.body "Build failed");

      (* JSON clients get the structured build_failed envelope. *)
      let json_overlay =
        wait_until ~clock ~timeout_s:10.0 ~label:"JSON build failure overlay"
          (fun () ->
            match http_get ~client ~headers:[ ("X-Inertia", "true") ] url with
            | Ok r when r.status = 500 && contains_sub r.body "build_failed" ->
                Some r
            | _ -> None)
      in
      let parsed = Yojson.Safe.from_string json_overlay.body in
      Alcotest.(check string)
        "JSON overlay state" "build_failed"
        Yojson.Safe.Util.(parsed |> member "state" |> to_string);
      (match Http.Headers.get json_overlay.headers "Content-Type" with
      | Some ct ->
          Alcotest.(check bool)
            "JSON overlay content type" true
            (contains_sub (String.lowercase_ascii ct) "application/json")
      | None -> Alcotest.fail "JSON overlay missing Content-Type");

      (* Graceful shutdown retires the worker and closes listeners. *)
      stop_supervisor ();
      ignore fail_ref;
      ignore server)

let run_worker_crash_case ~vite_script ~label ~script_opt ~expected_exit =
  with_temp_dir ("camavel_dev_crash_" ^ label) (fun app_root ->
      with_captured_stderr (Filename.concat app_root "stderr.log")
      @@ fun stderr_log ->
      Option.iter
        (write_file ~perm:0o755
           (Filename.concat app_root "node_modules/.bin/vite"))
        vite_script;
      with_env "CAMAVEL_RPC_BACKEND" (Some "csexp-fallback") @@ fun () ->
      with_env "DUNE_RPC" None @@ fun () ->
      let dune_root = app_root in
      let rpc_socket = Filename.concat dune_root "_build/.rpc/dune" in
      mkdir_p (Filename.dirname rpc_socket);
      (match script_opt with
      | Some script ->
          write_file ~perm:0o755
            (Filename.concat dune_root "_build/default/bin/main.exe")
            script
      | None -> ());
      let port = free_port () in
      let config : Dev.config =
        {
          dune_root;
          app_root;
          frontend = Camavel_cli.Project_context.Vue_ts;
          host = "127.0.0.1";
          port;
          mode = Dev.Proxy_unix_fd;
          worker_target = "bin/main.exe";
          extra_watch_targets = [];
          socket_dir = "storage/dev";
          drain_timeout_s = 0.3;
          ready_timeout_s = 1.0;
          swap_park_timeout_s = 1.0;
          vite_enabled = Option.is_some vite_script;
          vite_port = free_port ();
          json_events = false;
        }
      in
      Eio_main.run @@ fun env ->
      let net = Eio.Stdenv.net env in
      let clock = Eio.Stdenv.clock env in
      Eio.Switch.run @@ fun sw ->
      let fail_ref = ref false in
      let rebuild_ref = ref false in
      let server =
        serve_fake_dune_rpc ~success_once:true ~sw ~net ~socket_path:rpc_socket
          ~fail_ref ~rebuild_ref
      in
      let done_p, done_u = Eio.Promise.create () in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          Dev.run ~sw ~env ~config;
          if not (Eio.Promise.is_resolved done_p) then
            Eio.Promise.resolve done_u ();
          `Stop_daemon);
      let stop_supervisor () =
        if not (Eio.Promise.is_resolved done_p) then (
          (try Unix.kill (Unix.getpid ()) Sys.sigterm with _ -> ());
          try
            Eio.Time.with_timeout_exn clock 5.0 (fun () ->
                Eio.Promise.await done_p)
          with _ -> ())
      in
      Fun.protect ~finally:stop_supervisor @@ fun () ->
      let client = Http.Client.make ~net ~clock () in
      let url = Printf.sprintf "http://127.0.0.1:%d/" port in
      let overlay =
        wait_until ~clock ~timeout_s:20.0 ~label:(label ^ " worker overlay")
          (fun () ->
            match http_get ~client url with
            | Ok r
              when r.status = 500
                   && contains_sub r.body "Worker startup failure" ->
                Some r
            | _ -> None)
      in
      Alcotest.(check bool)
        "worker crash overlay badge" true
        (contains_sub overlay.body "Worker crashed");
      let json_overlay =
        wait_until ~clock ~timeout_s:10.0 ~label:(label ^ " crash JSON")
          (fun () ->
            match http_get ~client ~headers:[ ("X-Inertia", "true") ] url with
            | Ok r when r.status = 500 && contains_sub r.body "worker_crashed"
              ->
                Some r
            | _ -> None)
      in
      let parsed = Yojson.Safe.from_string json_overlay.body in
      Alcotest.(check string)
        "worker crash state" "worker_crashed"
        Yojson.Safe.Util.(parsed |> member "state" |> to_string);
      (match
         Yojson.Safe.Util.(parsed |> member "exitStatus" |> to_string_option)
       with
      | Some status ->
          Alcotest.(check string)
            "worker crash exit status" expected_exit status
      | None -> Alcotest.fail "worker crash JSON missing exitStatus");
      if Option.is_some vite_script then
        wait_until ~clock ~timeout_s:5.0 ~label:"Vite exit warning" (fun () ->
            if contains_sub (stderr_log ()) "Vite stopped" then Some ()
            else None);
      ignore fail_ref;
      ignore server)

let test_supervisor_spawn_error () =
  run_worker_crash_case ~vite_script:(Some "#!/bin/sh\nexit 1\n") ~label:"spawn"
    ~script_opt:None ~expected_exit:"spawn_error"

let test_supervisor_invalid_direct_host () =
  with_temp_dir "camavel_dev_bad_host" (fun app_root ->
      let config : Dev.config =
        {
          dune_root = app_root;
          app_root;
          frontend = Camavel_cli.Project_context.Vue_ts;
          host = "not-an-ip-host";
          port = free_port ();
          mode = Dev.Direct_fd;
          worker_target = "bin/main.exe";
          extra_watch_targets = [];
          socket_dir = "storage/dev";
          drain_timeout_s = 0.2;
          ready_timeout_s = 0.2;
          swap_park_timeout_s = 0.2;
          vite_enabled = false;
          vite_port = free_port ();
          json_events = false;
        }
      in
      Eio_main.run @@ fun env ->
      match Dev.run ~sw:(Eio.Switch.run (fun sw -> sw)) ~env ~config with
      | _ -> Alcotest.fail "invalid direct host was accepted"
      | exception Invalid_argument _ -> ())

let test_supervisor_direct_fd_overlay () =
  with_temp_dir "camavel_dev_direct" (fun app_root ->
      with_env "CAMAVEL_RPC_BACKEND" (Some "csexp-fallback") @@ fun () ->
      with_env "DUNE_RPC" None @@ fun () ->
      let dune_root = app_root in
      let rpc_socket = Filename.concat dune_root "_build/.rpc/dune" in
      mkdir_p (Filename.dirname rpc_socket);
      let port = free_port () in
      let config : Dev.config =
        {
          dune_root;
          app_root;
          frontend = Camavel_cli.Project_context.React_ts;
          host = "127.0.0.1";
          port;
          mode = Dev.Direct_fd;
          worker_target = "bin/main.exe";
          extra_watch_targets = [];
          socket_dir = "storage/dev";
          drain_timeout_s = 1.0;
          ready_timeout_s = 1.0;
          swap_park_timeout_s = 1.0;
          vite_enabled = false;
          vite_port = free_port ();
          json_events = false;
        }
      in
      Eio_main.run @@ fun env ->
      let net = Eio.Stdenv.net env in
      let clock = Eio.Stdenv.clock env in
      Eio.Switch.run @@ fun sw ->
      let fail_ref = ref true in
      let rebuild_ref = ref false in
      let server =
        serve_fake_dune_rpc ~success_once:false ~sw ~net ~socket_path:rpc_socket
          ~fail_ref ~rebuild_ref
      in
      let done_p, done_u = Eio.Promise.create () in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          Dev.run ~sw ~env ~config;
          if not (Eio.Promise.is_resolved done_p) then
            Eio.Promise.resolve done_u ();
          `Stop_daemon);
      let stop_supervisor () =
        if not (Eio.Promise.is_resolved done_p) then (
          (try Unix.kill (Unix.getpid ()) Sys.sigterm with _ -> ());
          try
            Eio.Time.with_timeout_exn clock 5.0 (fun () ->
                Eio.Promise.await done_p)
          with _ -> ())
      in
      Fun.protect ~finally:stop_supervisor @@ fun () ->
      let client = Http.Client.make ~net ~clock () in
      let url = Printf.sprintf "http://127.0.0.1:%d/" port in
      let overlay =
        wait_until ~clock ~timeout_s:10.0 ~label:"direct-fd build overlay"
          (fun () ->
            match http_get ~client url with
            | Ok r
              when r.status = 500 && contains_sub r.body "Compilation error" ->
                Some r
            | _ -> None)
      in
      Alcotest.(check bool)
        "direct overlay explains build failure" true
        (contains_sub overlay.body "Build failed");
      (match http_get ~client ~headers:[ ("X-Inertia", "true") ] url with
      | Ok r when r.status = 500 ->
          Alcotest.(check bool)
            "direct JSON overlay" true
            (contains_sub r.body "build_failed")
      | _ -> Alcotest.fail "direct JSON overlay missing");
      stop_supervisor ();
      ignore port;
      ignore server)

let real_dune_enabled =
  match Sys.getenv_opt "CAMAVEL_REAL_DUNE_TESTS" with
  | Some "1" -> true
  | _ -> false

let real_dune_worker_source =
  "let write_ready () =\n\
  \  let fd : Unix.file_descr = Obj.magic 4 in\n\
  \  ignore (Unix.write_substring fd \"READY\\n\" 0 6)\n\n\
   let () =\n\
  \  write_ready ();\n\
  \  let listen_fd : Unix.file_descr = Obj.magic 3 in\n\
  \  (try Unix.clear_nonblock listen_fd with _ -> ());\n\
  \  let rec loop () =\n\
  \    match Unix.accept listen_fd with\n\
  \    | conn, _ ->\n\
  \        let buf = Bytes.create 65536 in\n\
  \        (try ignore (Unix.read conn buf 0 65536) with _ -> ());\n\
  \        let resp =\n\
  \          \"HTTP/1.1 200 OK\\r\\nContent-Type: \
   text/plain\\r\\nContent-Length: 7\\r\\n\\r\\nproxied\"\n\
  \        in\n\
  \        (try ignore (Unix.write_substring conn resp 0 (String.length resp))\n\
  \         with _ -> ());\n\
  \        (try Unix.close conn with _ -> ());\n\
  \        loop ()\n\
  \    | exception _ -> ()\n\
  \  in\n\
  \  loop ()\n"

let run_real_dune_supervisor ~broken fn =
  with_temp_dir "camavel_real_dune" (fun app_root ->
      with_env "CAMAVEL_RPC_BACKEND" None @@ fun () ->
      with_env "DUNE_RPC" None @@ fun () ->
      with_env "OPAM_SWITCH_PREFIX" (Sys.getenv_opt "OPAM_SWITCH_PREFIX")
      @@ fun () ->
      let dune_root = app_root in
      write_file
        (Filename.concat dune_root "dune-project")
        "(lang dune 3.25)\n(name ctest)\n";
      write_file
        (Filename.concat dune_root "bin/dune")
        "(executable (name main) (libraries unix))\n";
      write_file
        (Filename.concat dune_root "bin/main.ml")
        (if broken then "let broken : int = \"not an int\"\n"
         else real_dune_worker_source);
      let port = free_port () in
      let config : Dev.config =
        {
          dune_root;
          app_root;
          frontend = Camavel_cli.Project_context.Vue_ts;
          host = "127.0.0.1";
          port;
          mode = Dev.Proxy_unix_fd;
          worker_target = "bin/main.exe";
          extra_watch_targets = [];
          socket_dir = "storage/dev";
          drain_timeout_s = 3.0;
          ready_timeout_s = 10.0;
          swap_park_timeout_s = 3.0;
          vite_enabled = false;
          vite_port = free_port ();
          json_events = false;
        }
      in
      Eio_main.run @@ fun env ->
      let net = Eio.Stdenv.net env in
      let clock = Eio.Stdenv.clock env in
      Eio.Switch.run @@ fun sw ->
      let done_p, done_u = Eio.Promise.create () in
      Eio.Fiber.fork_daemon ~sw (fun () ->
          Dev.run ~sw ~env ~config;
          if not (Eio.Promise.is_resolved done_p) then
            Eio.Promise.resolve done_u ();
          `Stop_daemon);
      let stop_supervisor () =
        if not (Eio.Promise.is_resolved done_p) then (
          (try Unix.kill (Unix.getpid ()) Sys.sigterm with _ -> ());
          try
            Eio.Time.with_timeout_exn clock 10.0 (fun () ->
                Eio.Promise.await done_p)
          with _ -> ())
      in
      Fun.protect ~finally:stop_supervisor @@ fun () ->
      let client = Http.Client.make ~net ~clock () in
      let url = Printf.sprintf "http://127.0.0.1:%d/" port in
      fn ~clock ~client ~url)

let test_real_dune_worker () =
  run_real_dune_supervisor ~broken:false @@ fun ~clock ~client ~url ->
  let resp =
    wait_until ~clock ~timeout_s:20.0 ~label:"real dune worker" (fun () ->
        match http_get ~client url with
        | Ok r when r.status = 200 && r.body = "proxied" -> Some r
        | _ -> None)
  in
  Alcotest.(check string) "real dune worker body" "proxied" resp.body

let test_real_dune_build_failure () =
  run_real_dune_supervisor ~broken:true @@ fun ~clock ~client ~url ->
  let overlay =
    wait_until ~clock ~timeout_s:20.0 ~label:"real dune failure" (fun () ->
        match http_get ~client url with
        | Ok r when r.status = 500 && contains_sub r.body "Compilation error" ->
            Some r
        | _ -> None)
  in
  Alcotest.(check bool)
    "real dune diagnostic rendered" true
    (contains_sub overlay.body "not an int")

let () =
  Random.self_init ();
  Alcotest.run "test_dev_supervisor_run"
    [
      ( "proxy",
        [
          Alcotest.test_case
            "fake Dune RPC, worker READY, proxy, Melange rebuild, failure, \
             SIGTERM"
            `Quick test_supervisor_hot_reload_and_build_failure;
          Alcotest.test_case "worker executable is missing" `Quick
            test_supervisor_spawn_error;
        ] );
      ( "direct",
        [
          Alcotest.test_case "direct-fd build failure overlay" `Quick
            test_supervisor_direct_fd_overlay;
          Alcotest.test_case "invalid direct bind host is rejected" `Quick
            test_supervisor_invalid_direct_host;
        ] );
      ( "real_dune",
        if real_dune_enabled then
          [
            Alcotest.test_case "real Dune RPC worker build and proxy" `Quick
              test_real_dune_worker;
            Alcotest.test_case "real Dune build failure overlay" `Quick
              test_real_dune_build_failure;
          ]
        else [] );
    ]
