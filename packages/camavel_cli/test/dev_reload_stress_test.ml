open Cmdliner

let now_ms () = Unix.gettimeofday () *. 1000.0

let strip_cr s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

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

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let write_file_atomic path content =
  let tmp = path ^ ".tmp." ^ string_of_int (Unix.getpid ()) in
  let oc = open_out_bin tmp in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content);
  Unix.rename tmp path

let rewrite_dev_revision ~(orig_source : string) ~(rev_expr : string) :
    string * int =
  let target = "let dev_revision = \"1\"" in
  let tlen = String.length target in
  let slen = String.length orig_source in
  let rec find i line_no =
    if i + tlen > slen then
      failwith "Could not locate `let dev_revision = \"1\"` in posts.ml"
    else if String.sub orig_source i tlen = target then
      ( String.sub orig_source 0 i ^ rev_expr
        ^ String.sub orig_source (i + tlen) (slen - i - tlen),
        line_no )
    else
      let next_line = if orig_source.[i] = '\n' then line_no + 1 else line_no in
      find (i + 1) next_line
  in
  find 0 1

let read_chunked_body (reader : Eio.Buf_read.t) : string =
  let buf = Buffer.create 4096 in
  let rec loop () =
    let size_line = strip_cr (Eio.Buf_read.line reader) in
    let hex_part =
      match String.index_opt size_line ';' with
      | Some idx -> String.trim (String.sub size_line 0 idx)
      | None -> String.trim size_line
    in
    let chunk_len =
      match int_of_string_opt ("0x" ^ hex_part) with
      | Some n when n >= 0 -> n
      | _ -> 0
    in
    if chunk_len = 0 then (
      let rec drain_trailers () =
        let tr = strip_cr (Eio.Buf_read.line reader) in
        if tr <> "" then drain_trailers ()
      in
      drain_trailers ();
      Buffer.contents buf)
    else
      let chunk = Eio.Buf_read.take chunk_len reader in
      Buffer.add_string buf chunk;
      let _crlf = Eio.Buf_read.line reader in
      loop ()
  in
  loop ()

type raw_http_resp = {
  status : int;
  headers : (string * string) list;
  body : string;
}

let get_header_ci headers name =
  let target = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) -> if String.lowercase_ascii k = target then Some v else None)
    headers

module Keepalive_conn = struct
  type t = {
    net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t;
    host : string;
    port : int;
    mutable cancel_fn : (unit -> unit) option;
    mutable flow :
      [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t option;
    mutable reader : Eio.Buf_read.t option;
  }

  let create ~net ~host ~port =
    { net; host; port; cancel_fn = None; flow = None; reader = None }

  let disconnect t =
    (match t.flow with
    | Some fl -> ( try Eio.Flow.close fl with _ -> ())
    | None -> ());
    t.flow <- None;
    t.reader <- None;
    match t.cancel_fn with
    | Some fn ->
        t.cancel_fn <- None;
        fn ()
    | None -> ()

  let ensure_connected ~parent_sw t =
    match (t.flow, t.reader) with
    | Some fl, Some rd -> (fl, rd, false)
    | _ -> (
        let done_p, done_u = Eio.Promise.create () in
        let ready_p, ready_u = Eio.Promise.create () in
        Eio.Fiber.fork ~sw:parent_sw (fun () ->
            try
              Eio.Switch.run @@ fun c_sw ->
              let ip =
                if t.host = "127.0.0.1" || t.host = "localhost" then
                  Eio.Net.Ipaddr.V4.loopback
                else
                  Unix.inet_addr_of_string t.host |> Eio_unix.Net.Ipaddr.of_unix
              in
              let fl = Eio.Net.connect ~sw:c_sw t.net (`Tcp (ip, t.port)) in
              let rd = Eio.Buf_read.of_flow ~max_size:(8 * 1024 * 1024) fl in
              t.flow <- Some fl;
              t.reader <- Some rd;
              t.cancel_fn <-
                Some
                  (fun () ->
                    if not (Eio.Promise.is_resolved done_p) then
                      Eio.Promise.resolve done_u ());
              Eio.Promise.resolve ready_u (Ok (fl, rd));
              Eio.Promise.await done_p
            with exn ->
              if not (Eio.Promise.is_resolved ready_p) then
                Eio.Promise.resolve ready_u (Error exn));
        match Eio.Promise.await ready_p with
        | Ok (fl, rd) -> (fl, rd, true)
        | Error exn -> raise exn)

  let request ~parent_sw t ~target ~headers =
    let rec send_once ~allow_reconnect =
      let fl, rd, fresh = ensure_connected ~parent_sw t in
      let buf = Buffer.create 256 in
      Buffer.add_string buf (Printf.sprintf "GET %s HTTP/1.1\r\n" target);
      Buffer.add_string buf (Printf.sprintf "Host: %s:%d\r\n" t.host t.port);
      Buffer.add_string buf "Connection: keep-alive\r\n";
      List.iter
        (fun (k, v) -> Buffer.add_string buf (Printf.sprintf "%s: %s\r\n" k v))
        headers;
      Buffer.add_string buf "\r\n";
      try
        Eio.Flow.copy_string (Buffer.contents buf) fl;
        let status_line =
          match Eio.Buf_read.line rd with
          | line -> strip_cr line
          | exception End_of_file when (not fresh) && allow_reconnect ->
              raise Exit
        in
        let status =
          match String.split_on_char ' ' status_line with
          | _ :: code_s :: _ ->
              Option.value (int_of_string_opt code_s) ~default:0
          | _ -> 0
        in
        let hdrs_rev = ref [] in
        let content_length = ref None in
        let is_chunked = ref false in
        let conn_close = ref false in
        let rec read_hdrs () =
          let line = strip_cr (Eio.Buf_read.line rd) in
          if line <> "" then (
            (match String.index_opt line ':' with
            | None -> ()
            | Some idx ->
                let k = String.trim (String.sub line 0 idx) in
                let v =
                  String.trim
                    (String.sub line (idx + 1) (String.length line - idx - 1))
                in
                let kl = String.lowercase_ascii k in
                let vl = String.lowercase_ascii v in
                if kl = "content-length" then
                  content_length := int_of_string_opt v;
                if kl = "transfer-encoding" && vl = "chunked" then
                  is_chunked := true;
                if kl = "connection" && vl = "close" then conn_close := true;
                hdrs_rev := (k, v) :: !hdrs_rev);
            read_hdrs ())
        in
        read_hdrs ();
        let body =
          if status = 204 || status = 304 then ""
          else if !is_chunked then read_chunked_body rd
          else
            match !content_length with
            | Some n when n >= 0 -> Eio.Buf_read.take n rd
            | _ ->
                conn_close := true;
                Eio.Buf_read.take_all rd
        in
        if !conn_close then disconnect t;
        Ok { status; headers = List.rev !hdrs_rev; body }
      with
      | Exit ->
          disconnect t;
          send_once ~allow_reconnect:false
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | exn ->
          disconnect t;
          Error exn
    in
    send_once ~allow_reconnect:true
end

let single_http_get ~net ~host ~port ~target ~headers =
  try
    Eio.Switch.run @@ fun sw ->
    let ip =
      if host = "127.0.0.1" || host = "localhost" then
        Eio.Net.Ipaddr.V4.loopback
      else Unix.inet_addr_of_string host |> Eio_unix.Net.Ipaddr.of_unix
    in
    let fl = Eio.Net.connect ~sw net (`Tcp (ip, port)) in
    let buf = Buffer.create 256 in
    Buffer.add_string buf (Printf.sprintf "GET %s HTTP/1.1\r\n" target);
    Buffer.add_string buf (Printf.sprintf "Host: %s:%d\r\n" host port);
    Buffer.add_string buf "Connection: close\r\n";
    List.iter
      (fun (k, v) -> Buffer.add_string buf (Printf.sprintf "%s: %s\r\n" k v))
      headers;
    Buffer.add_string buf "\r\n";
    Eio.Flow.copy_string (Buffer.contents buf) fl;
    let rd = Eio.Buf_read.of_flow ~max_size:(8 * 1024 * 1024) fl in
    let status_line = strip_cr (Eio.Buf_read.line rd) in
    let status =
      match String.split_on_char ' ' status_line with
      | _ :: code_s :: _ -> Option.value (int_of_string_opt code_s) ~default:0
      | _ -> 0
    in
    let hdrs_rev = ref [] in
    let content_length = ref None in
    let is_chunked = ref false in
    let rec read_hdrs () =
      let line = strip_cr (Eio.Buf_read.line rd) in
      if line <> "" then (
        (match String.index_opt line ':' with
        | None -> ()
        | Some idx ->
            let k = String.trim (String.sub line 0 idx) in
            let v =
              String.trim
                (String.sub line (idx + 1) (String.length line - idx - 1))
            in
            let kl = String.lowercase_ascii k in
            if kl = "content-length" then content_length := int_of_string_opt v;
            if kl = "transfer-encoding" && String.lowercase_ascii v = "chunked"
            then is_chunked := true;
            hdrs_rev := (k, v) :: !hdrs_rev);
        read_hdrs ())
    in
    read_hdrs ();
    let body =
      if !is_chunked then read_chunked_body rd
      else
        match !content_length with
        | Some n when n >= 0 -> Eio.Buf_read.take n rd
        | _ -> Eio.Buf_read.take_all rd
    in
    Ok { status; headers = List.rev !hdrs_rev; body }
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn -> Error exn

let capture_int_cmd cmd =
  try
    let ic = Unix.open_process_in cmd in
    let line = try String.trim (input_line ic) with End_of_file -> "" in
    let _ = Unix.close_process_in ic in
    int_of_string_opt line
  with _ -> None

let sample_lsof_count pid =
  if pid <= 0 then None
  else capture_int_cmd (Printf.sprintf "lsof -p %d 2>/dev/null | wc -l" pid)

let sample_rss_kb pid =
  if pid <= 0 then None
  else capture_int_cmd (Printf.sprintf "ps -o rss= -p %d 2>/dev/null" pid)

let parse_int_csv raw =
  String.split_on_char ',' raw
  |> List.filter_map (fun s ->
      let t = String.trim s in
      if t = "" then None else int_of_string_opt t)

let pick_free_port () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname fd with
      | Unix.ADDR_INET (_, port) -> port
      | _ -> failwith "Unexpected socket address")

let find_camavel_bin dune_root =
  let candidates =
    [
      Filename.concat dune_root
        "_build/default/packages/camavel_cli/bin/main.exe";
      "packages/camavel_cli/bin/main.exe";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> failwith "Could not find built camavel CLI executable"

let run_stress swaps fibers inject_errors_csv port_opt posts_file_opt
    database_url_opt verify_vite max_median_ms_opt json_out =
  let ctx =
    match Camavel_cli.Project_context.detect () with
    | Ok c -> c
    | Error msg -> failwith msg
  in
  let posts_file =
    match posts_file_opt with
    | Some p -> p
    | None -> Filename.concat ctx.app_root "app/http/controllers/posts.ml"
  in
  let rel_posts_file =
    let pfx = ctx.dune_root ^ "/" in
    if String.starts_with ~prefix:pfx posts_file then
      String.sub posts_file (String.length pfx)
        (String.length posts_file - String.length pfx)
    else posts_file
  in
  let inject_errors = parse_int_csv inject_errors_csv in
  let port = match port_opt with Some p -> p | None -> pick_free_port () in
  let host = "127.0.0.1" in
  let socket_dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "cmv-stress-%d" (Unix.getpid ()))
  in
  (try Unix.mkdir socket_dir 0o700 with Unix.Unix_error _ -> ());
  let app_key =
    "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  in
  let pg_app_name = Printf.sprintf "camavel_stress_%d" (Unix.getpid ()) in
  let database_url =
    match database_url_opt with
    | Some s when String.trim s <> "" -> String.trim s
    | _ -> (
        match Sys.getenv_opt "DATABASE_URL" with
        | Some s when String.trim s <> "" -> String.trim s
        | _ -> "postgresql://postgres:postgres@127.0.0.1:5432/postgres")
  in
  let is_pg =
    String.starts_with ~prefix:"postgres://" database_url
    || String.starts_with ~prefix:"postgresql://" database_url
  in
  let orig_posts_ml = read_file posts_file in
  let _, expected_err_line =
    rewrite_dev_revision ~orig_source:orig_posts_ml
      ~rev_expr:"let dev_revision = \"1\""
  in
  let camavel_bin = find_camavel_bin ctx.dune_root in

  Fun.protect
    ~finally:(fun () ->
      write_file_atomic posts_file orig_posts_ml;
      try
        Array.iter
          (fun n ->
            try Unix.unlink (Filename.concat socket_dir n) with _ -> ())
          (Sys.readdir socket_dir);
        Unix.rmdir socket_dir
      with _ -> ())
    (fun () ->
      Eio_main.run @@ fun stdenv ->
      Eio.Switch.run @@ fun sw ->
      let net =
        (stdenv#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t)
      in
      let clock = stdenv#clock in
      let proc_mgr = stdenv#process_mgr in

      let vite_port = pick_free_port () in
      let dev_env =
        Eio.Process.Env.override
          [
            ("APP_ENV", Some "development");
            ("APP_KEY", Some app_key);
            ("DB_CONNECTION", Some (if is_pg then "postgres" else "sqlite"));
            ("DATABASE_URL", Some database_url);
            ("DB_APPLICATION_NAME", Some pg_app_name);
          ]
          (Eio.Process.environment proc_mgr)
      in
      let sup_args =
        [
          camavel_bin;
          "dev";
          "--host";
          host;
          "--port";
          string_of_int port;
          "--mode";
          "proxy-unix-fd";
          "--socket-dir";
          socket_dir;
          "--json-events";
        ]
        @
        if verify_vite then [ "--vite-port"; string_of_int vite_port ]
        else [ "--no-vite" ]
      in
      let dev_null = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o600 in
      let null_fd = Eio_unix.Fd.of_unix ~sw ~close_unix:true dev_null in
      let sup_proc =
        Eio_unix.Process.spawn_unix ~sw proc_mgr ~env:dev_env
          ~fds:
            [
              (0, null_fd, `Preserve_blocking);
              (1, null_fd, `Preserve_blocking);
              (2, null_fd, `Preserve_blocking);
            ]
          ~executable:camavel_bin sup_args
      in
      Eio_unix.Fd.close null_fd;
      let sup_pid = Eio.Process.pid sup_proc in

      let stop_supervisor () =
        (try Eio.Process.signal sup_proc Sys.sigterm with _ -> ());
        (match
           Eio.Time.with_timeout clock 8.0 (fun () ->
               ignore (Eio.Process.await sup_proc);
               Ok ())
         with
        | Ok () -> ()
        | Error `Timeout ->
            (try Eio.Process.signal sup_proc Sys.sigkill with _ -> ());
            ignore (Eio.Process.await sup_proc));
        Eio.Time.sleep clock 0.2
      in

      let result_json, passed =
        Fun.protect ~finally:stop_supervisor (fun () ->
            (* Wait for initial /healthz 200 OK *)
            let rec wait_initial deadline =
              if Unix.gettimeofday () > deadline then
                failwith
                  "Timed out waiting for initial camavel dev /healthz 200 OK";
              match
                single_http_get ~net ~host ~port ~target:"/healthz" ~headers:[]
              with
              | Ok r when r.status = 200 -> ()
              | _ ->
                  Eio.Time.sleep clock 0.05;
                  wait_initial deadline
            in
            wait_initial (Unix.gettimeofday () +. 30.0);

            (* Optional Vite readiness probe *)
            let vite_ok =
              if not verify_vite then true
              else
                let rec wait_vite deadline =
                  if Unix.gettimeofday () > deadline then false
                  else
                    match
                      single_http_get ~net ~host ~port:vite_port
                        ~target:"/build/@vite/client" ~headers:[]
                    with
                    | Ok r when r.status = 200 -> true
                    | _ ->
                        Eio.Time.sleep clock 0.1;
                        wait_vite deadline
                in
                wait_vite (Unix.gettimeofday () +. 15.0)
            in

            let total_requests = Atomic.make 0 in
            let transport_errors = Atomic.make 0 in
            let unintended_502_503 = Atomic.make 0 in
            let unexpected_status = Atomic.make 0 in
            let expected_overlay_500s = Atomic.make 0 in
            let non_monotonic_gen = Atomic.make 0 in
            let confirmed_gen = Atomic.make 1 in
            let inject_window_active = Atomic.make false in
            let stop_load = Atomic.make false in

            let seen_gens_mu = Eio.Mutex.create () in
            let seen_gens : (int, int) Hashtbl.t = Hashtbl.create 64 in
            let record_gen g =
              Eio.Mutex.use_rw ~protect:true seen_gens_mu (fun () ->
                  let prev =
                    Option.value (Hashtbl.find_opt seen_gens g) ~default:0
                  in
                  Hashtbl.replace seen_gens g (prev + 1))
            in

            let fd_baseline = sample_lsof_count sup_pid in
            let rss_baseline = sample_rss_kb sup_pid in
            let fiber_handles =
              List.init fibers (fun fiber_idx ->
                  let done_p, done_u = Eio.Promise.create () in
                  Eio.Fiber.fork ~sw (fun () ->
                      let conn = Keepalive_conn.create ~net ~host ~port in
                      let iter_n = ref 0 in
                      let rec loop () =
                        if Atomic.get stop_load then (
                          Keepalive_conn.disconnect conn;
                          Eio.Promise.resolve done_u ())
                        else (
                          incr iter_n;
                          let use_slow = (!iter_n + fiber_idx) mod 4 = 0 in
                          let target =
                            if use_slow then "/healthz?work_ms=25"
                            else "/healthz"
                          in
                          let min_expected_gen = Atomic.get confirmed_gen in
                          let in_err_before = Atomic.get inject_window_active in
                          let res =
                            Keepalive_conn.request ~parent_sw:sw conn ~target
                              ~headers:[ ("Accept", "application/json") ]
                          in
                          let in_err_after = Atomic.get inject_window_active in
                          let in_err = in_err_before || in_err_after in
                          ignore (Atomic.fetch_and_add total_requests 1);
                          (match res with
                          | Error _ ->
                              ignore (Atomic.fetch_and_add transport_errors 1)
                          | Ok resp ->
                              if resp.status = 502 || resp.status = 503 then
                                ignore
                                  (Atomic.fetch_and_add unintended_502_503 1)
                              else if resp.status = 200 then
                                match
                                  get_header_ci resp.headers "X-Camavel-Gen"
                                with
                                | Some gs -> (
                                    match
                                      int_of_string_opt (String.trim gs)
                                    with
                                    | Some g ->
                                        record_gen g;
                                        if g < min_expected_gen then
                                          ignore
                                            (Atomic.fetch_and_add
                                               non_monotonic_gen 1)
                                    | None -> ())
                                | None -> ()
                              else if resp.status = 500 && in_err then
                                ignore
                                  (Atomic.fetch_and_add expected_overlay_500s 1)
                              else
                                ignore
                                  (Atomic.fetch_and_add unexpected_status 1));
                          Eio.Fiber.yield ();
                          loop ())
                      in
                      loop ());
                  done_p)
            in

            let overlay_checks_passed = ref 0 in
            let overlay_stale_200s = ref 0 in
            let overlay_recoveries = ref 0 in
            let fd_at_5 = ref None in
            let fd_at_final = ref None in
            let rss_at_5 = ref None in
            let rss_at_final = ref None in
            let swap_latencies_ms = ref [] in
            let clean_swap_latencies_ms = ref [] in

            let wait_for_gen target_gen =
              let t0 = now_ms () in
              let deadline = Unix.gettimeofday () +. 25.0 in
              let rec poll () =
                if Unix.gettimeofday () > deadline then
                  failwith
                    (Printf.sprintf "Timed out waiting for X-Camavel-Gen=%d"
                       target_gen);
                match
                  single_http_get ~net ~host ~port ~target:"/healthz"
                    ~headers:[]
                with
                | Ok r when r.status = 200 -> (
                    match get_header_ci r.headers "X-Camavel-Gen" with
                    | Some gs
                      when Option.value
                             (int_of_string_opt (String.trim gs))
                             ~default:(-1)
                           = target_gen ->
                        record_gen target_gen;
                        now_ms () -. t0
                    | _ ->
                        Eio.Time.sleep clock 0.015;
                        poll ())
                | _ ->
                    Eio.Time.sleep clock 0.015;
                    poll ()
              in
              poll ()
            in

            for swap_idx = 2 to swaps + 1 do
              let logical_swap = swap_idx - 1 in
              (if List.mem logical_swap inject_errors then (
                 Atomic.set inject_window_active true;
                 let broken_src, _ =
                   rewrite_dev_revision ~orig_source:orig_posts_ml
                     ~rev_expr:
                       (Printf.sprintf "let dev_revision : int = \"broken_%d\""
                          logical_swap)
                 in
                 write_file_atomic posts_file broken_src;

                 let err_deadline = Unix.gettimeofday () +. 20.0 in
                 let rec wait_500 () =
                   if Unix.gettimeofday () > err_deadline then
                     failwith
                       (Printf.sprintf
                          "Timed out waiting for compile-error overlay on swap \
                           %d"
                          logical_swap);
                   match
                     single_http_get ~net ~host ~port ~target:"/login"
                       ~headers:[ ("Accept", "text/html") ]
                   with
                   | Ok r when r.status = 500 -> r
                   | _ ->
                       Eio.Time.sleep clock 0.02;
                       wait_500 ()
                 in
                 let html_resp = wait_500 () in
                 let json_resp =
                   match
                     single_http_get ~net ~host ~port ~target:"/posts"
                       ~headers:[ ("X-Inertia", "true") ]
                   with
                   | Ok r -> r
                   | Error exn -> raise exn
                 in
                 for _ = 1 to 5 do
                   match
                     single_http_get ~net ~host ~port ~target:"/healthz"
                       ~headers:[ ("Accept", "text/html") ]
                   with
                   | Ok r when r.status = 200 -> incr overlay_stale_200s
                   | _ -> ()
                 done;
                 let expected_loc_fragment =
                   Printf.sprintf "%s:%d" rel_posts_file expected_err_line
                 in
                 let html_ok =
                   html_resp.status = 500
                   && contains_sub html_resp.body expected_loc_fragment
                   && contains_sub html_resp.body "/_dev/events"
                 in
                 let json_ok =
                   if json_resp.status <> 500 then false
                   else
                     try
                       let j = Yojson.Safe.from_string json_resp.body in
                       let open Yojson.Safe.Util in
                       let sv = j |> member "schemaVersion" |> to_int in
                       let st = j |> member "state" |> to_string in
                       let diags = j |> member "diagnostics" |> to_list in
                       sv = 1 && st = "build_failed"
                       && List.exists
                            (fun d ->
                              d |> member "path" |> to_string = rel_posts_file
                              && d |> member "startLine" |> to_int
                                 = expected_err_line)
                            diags
                     with _ -> false
                 in
                 if html_ok && json_ok then incr overlay_checks_passed;

                 let fixed_src, _ =
                   rewrite_dev_revision ~orig_source:orig_posts_ml
                     ~rev_expr:
                       (Printf.sprintf "let dev_revision = \"%d\"" swap_idx)
                 in
                 write_file_atomic posts_file fixed_src;
                 let dt = wait_for_gen swap_idx in
                 swap_latencies_ms := dt :: !swap_latencies_ms;
                 Atomic.set confirmed_gen swap_idx;
                 incr overlay_recoveries;
                 Eio.Time.sleep clock 0.04;
                 Atomic.set inject_window_active false)
               else
                 let next_src, _ =
                   rewrite_dev_revision ~orig_source:orig_posts_ml
                     ~rev_expr:
                       (Printf.sprintf "let dev_revision = \"%d\"" swap_idx)
                 in
                 write_file_atomic posts_file next_src;
                 let dt = wait_for_gen swap_idx in
                 swap_latencies_ms := dt :: !swap_latencies_ms;
                 clean_swap_latencies_ms := dt :: !clean_swap_latencies_ms;
                 Eio.Time.sleep clock 0.035;
                 Atomic.set confirmed_gen swap_idx);

              if logical_swap = 5 then (
                fd_at_5 := sample_lsof_count sup_pid;
                rss_at_5 := sample_rss_kb sup_pid);
              if logical_swap = swaps then (
                fd_at_final := sample_lsof_count sup_pid;
                rss_at_final := sample_rss_kb sup_pid)
            done;

            Eio.Time.sleep clock 0.15;
            Atomic.set stop_load true;
            List.iter Eio.Promise.await fiber_handles;
            Eio.Time.sleep clock 0.25;
            let fd_steady_final = sample_lsof_count sup_pid in
            let rss_steady_final = sample_rss_kb sup_pid in
            ignore (!fd_at_5, !fd_at_final, !rss_at_5, !rss_at_final);

            let observed_gens =
              Eio.Mutex.use_ro seen_gens_mu (fun () ->
                  Hashtbl.to_seq_keys seen_gens
                  |> List.of_seq |> List.sort Int.compare)
            in
            let median xs =
              let s = List.sort Float.compare xs in
              match s with [] -> 0.0 | _ -> List.nth s (List.length s / 2)
            in
            let median_clean_ms = median !clean_swap_latencies_ms in
            let median_all_ms = median !swap_latencies_ms in
            let fd_delta =
              match (fd_baseline, fd_steady_final) with
              | Some a, Some b -> Some (b - a)
              | _ -> None
            in
            let fd_ok = match fd_delta with Some d -> d <= 2 | None -> true in
            let latency_ok =
              match max_median_ms_opt with
              | Some limit -> median_clean_ms < limit
              | None -> true
            in
            let passed_pre_shutdown =
              vite_ok
              && Atomic.get transport_errors = 0
              && Atomic.get unintended_502_503 = 0
              && Atomic.get unexpected_status = 0
              && Atomic.get non_monotonic_gen = 0
              && !overlay_checks_passed = List.length inject_errors
              && !overlay_stale_200s = 0
              && !overlay_recoveries = List.length inject_errors
              && fd_ok && latency_ok
            in
            ( ( vite_ok,
                Atomic.get total_requests,
                Atomic.get transport_errors,
                Atomic.get unintended_502_503,
                Atomic.get unexpected_status,
                Atomic.get expected_overlay_500s,
                Atomic.get non_monotonic_gen,
                List.length observed_gens,
                !overlay_checks_passed,
                !overlay_stale_200s,
                !overlay_recoveries,
                median_clean_ms,
                median_all_ms,
                fd_baseline,
                fd_steady_final,
                fd_delta,
                rss_baseline,
                rss_steady_final ),
              passed_pre_shutdown ))
      in
      let ( vite_ok,
            total_requests,
            transport_errors,
            unintended_502_503,
            unexpected_status,
            expected_overlay_500s,
            non_monotonic_gen,
            observed_gen_count,
            overlay_checks_passed,
            overlay_stale_200s,
            overlay_recoveries,
            median_clean_ms,
            median_all_ms,
            fd_at_5,
            fd_at_final,
            fd_delta,
            rss_at_5,
            rss_at_final ) =
        result_json
      in
      let leftover_sockets =
        try
          Sys.readdir socket_dir |> Array.to_list
          |> List.filter (fun n -> Filename.check_suffix n ".sock")
          |> List.length
        with _ -> 0
      in
      let pg_leaked =
        if not is_pg then 0
        else
          match
            Camavel_db.Pool.Admin.pg_count_backends ~conninfo:database_url
              ~application_name:pg_app_name
          with
          | Ok n -> n
          | Error _ -> -1
      in
      let final_passed = passed && leftover_sockets = 0 && pg_leaked = 0 in
      let summary =
        `Assoc
          [
            ("passed", `Bool final_passed);
            ("swaps", `Int swaps);
            ("fibers", `Int fibers);
            ("viteVerified", `Bool verify_vite);
            ("viteOk", `Bool vite_ok);
            ("totalRequests", `Int total_requests);
            ("transportErrors", `Int transport_errors);
            ("unintended502or503", `Int unintended_502_503);
            ("unexpectedStatus", `Int unexpected_status);
            ("expectedOverlay500s", `Int expected_overlay_500s);
            ("nonMonotonicGenAfterCutover", `Int non_monotonic_gen);
            ("observedGenerationCount", `Int observed_gen_count);
            ("injectedErrorCount", `Int (List.length inject_errors));
            ("overlayChecksPassed", `Int overlay_checks_passed);
            ("overlayStale200s", `Int overlay_stale_200s);
            ("overlayRecoveries", `Int overlay_recoveries);
            ("medianCleanSwapMs", `Float median_clean_ms);
            ("medianAllSwapMs", `Float median_all_ms);
            ("fdAtSwap5", match fd_at_5 with Some n -> `Int n | None -> `Null);
            ( "fdAtFinalSwap",
              match fd_at_final with Some n -> `Int n | None -> `Null );
            ("fdDelta", match fd_delta with Some n -> `Int n | None -> `Null);
            ( "rssKbAtSwap5",
              match rss_at_5 with Some n -> `Int n | None -> `Null );
            ( "rssKbAtFinalSwap",
              match rss_at_final with Some n -> `Int n | None -> `Null );
            ("leftoverSocketsAfterSigterm", `Int leftover_sockets);
            ("leakedPgBackendsAfterSigterm", `Int pg_leaked);
          ]
      in
      if json_out then print_endline (Yojson.Safe.to_string summary)
      else print_endline (Yojson.Safe.pretty_to_string summary);
      if final_passed then 0 else 1)

let swaps_arg =
  Arg.(
    value & opt int 25
    & info [ "swaps" ] ~docv:"N"
        ~doc:"Number of consecutive source edits and worker swaps.")

let fibers_arg =
  Arg.(
    value & opt int 20
    & info [ "fibers" ] ~docv:"N" ~doc:"Concurrent HTTP/1.1 load fibers.")

let inject_errors_arg =
  Arg.(
    value & opt string "8,16,24"
    & info [ "inject-errors" ] ~docv:"CSV"
        ~doc:"Comma-separated swap numbers that inject a compile error first.")

let port_arg =
  Arg.(
    value
    & opt (some int) None
    & info [ "port" ] ~docv:"PORT" ~doc:"Supervisor TCP listen port.")

let posts_file_arg =
  Arg.(
    value
    & opt (some string) None
    & info [ "posts-file" ] ~docv:"PATH"
        ~doc:"Controller source file to edit during swaps.")

let database_url_arg =
  Arg.(
    value
    & opt (some string) None
    & info [ "database-url" ] ~docv:"URI" ~doc:"Database connection URI.")

let verify_vite_flag =
  Arg.(
    value & flag
    & info [ "verify-vite" ]
        ~doc:"Start and probe companion Vite HMR server alongside camavel dev.")

let max_median_ms_arg =
  Arg.(
    value
    & opt (some float) None
    & info [ "max-median-ms" ] ~docv:"MS"
        ~doc:
          "Optional upper bound on median clean swap latency in milliseconds.")

let json_flag =
  Arg.(value & flag & info [ "json" ] ~doc:"Emit compact single-line JSON.")

let cmd =
  let info =
    Cmd.info "dev_reload_stress_test"
      ~doc:"Zero-drop live-reload and compile-error overlay stress harness."
  in
  Cmd.v info
    Term.(
      const run_stress $ swaps_arg $ fibers_arg $ inject_errors_arg $ port_arg
      $ posts_file_arg $ database_url_arg $ verify_vite_flag $ max_median_ms_arg
      $ json_flag)

let () = exit (Cmd.eval' cmd)
