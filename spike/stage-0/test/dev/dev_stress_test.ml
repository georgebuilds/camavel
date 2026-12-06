open Cmdliner

let now_ms () = Unix.gettimeofday () *. 1000.0

let strip_cr s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

let contains_sub haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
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

let rewrite_spike_gen ~(orig_source : string) ~(gen_expr : string) : string =
  let target = "let spike_gen = \"1\"" in
  let tlen = String.length target in
  let slen = String.length orig_source in
  let rec find i =
    if i + tlen > slen then
      failwith "Could not locate `let spike_gen = \"1\"` in posts.ml"
    else if String.sub orig_source i tlen = target then
      String.sub orig_source 0 i
      ^ gen_expr
      ^ String.sub orig_source (i + tlen) (slen - i - tlen)
    else
      find (i + 1)
  in
  find 0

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
    else (
      let chunk = Eio.Buf_read.take chunk_len reader in
      Buffer.add_string buf chunk;
      let _crlf = Eio.Buf_read.line reader in
      loop ())
  in
  loop ()

type raw_http_resp = {
  status : int;
  headers : (string * string) list;
  body : string;
  conn_close : bool;
}

let get_header_ci headers name =
  let target = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.lowercase_ascii k = target then Some v else None)
    headers

module Keepalive_conn = struct
  type t = {
    net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t;
    host : string;
    port : int;
    mutable conn_sw : Eio.Switch.t option;
    mutable cancel_fn : (unit -> unit) option;
    mutable flow :
      [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t option;
    mutable reader : Eio.Buf_read.t option;
  }

  let create ~net ~host ~port =
    {
      net;
      host;
      port;
      conn_sw = None;
      cancel_fn = None;
      flow = None;
      reader = None;
    }

  let disconnect t =
    (match t.flow with
     | Some fl -> (try Eio.Flow.close fl with _ -> ())
     | None -> ());
    t.flow <- None;
    t.reader <- None;
    (match t.cancel_fn with
     | Some fn ->
         t.cancel_fn <- None;
         fn ()
     | None -> ())

  let ensure_connected ~parent_sw t =
    match (t.flow, t.reader) with
    | Some fl, Some rd -> (fl, rd, false)
    | _ ->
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
            t.conn_sw <- Some c_sw;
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
        (match Eio.Promise.await ready_p with
         | Ok (fl, rd) -> (fl, rd, true)
         | Error exn -> raise exn)

  let request ~parent_sw t ~target ~headers =
    let rec send_once ~allow_reconnect =
      let fl, rd, fresh = ensure_connected ~parent_sw t in
      let buf = Buffer.create 256 in
      Buffer.add_string buf (Printf.sprintf "GET %s HTTP/1.1\r\n" target);
      Buffer.add_string buf
        (Printf.sprintf "Host: %s:%d\r\n" t.host t.port);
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
              (* Idle keep-alive socket was closed cleanly between requests *)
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
          if status = 204 || status = 304 then
            ""
          else if !is_chunked then
            read_chunked_body rd
          else
            match !content_length with
            | Some n when n >= 0 -> Eio.Buf_read.take n rd
            | _ ->
                conn_close := true;
                Eio.Buf_read.take_all rd
        in
        if !conn_close then disconnect t;
        Ok
          {
            status;
            headers = List.rev !hdrs_rev;
            body;
            conn_close = !conn_close;
          }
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
      else
        Unix.inet_addr_of_string host |> Eio_unix.Net.Ipaddr.of_unix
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
             if
               kl = "transfer-encoding"
               && String.lowercase_ascii v = "chunked"
             then
               is_chunked := true;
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
    Ok { status; headers = List.rev !hdrs_rev; body; conn_close = true }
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

let seed_fixture ~database_url =
  let user_uuid = "11111111-1111-4111-8111-111111111160" in
  let post_uuid = "22222222-2222-4222-8222-222222222260" in
  let user_id =
    match Shared.Ids.User_id.of_string user_uuid with
    | Ok id -> id
    | Error m -> failwith m
  in
  let post_id =
    match Shared.Ids.Post_id.of_string post_uuid with
    | Ok id -> id
    | Error m -> failwith m
  in
  let team_slug =
    match Shared.Ids.Team_slug.of_string "core-team" with
    | Ok t -> t
    | Error m -> failwith m
  in
  App.Dev.with_env ~database_url (fun env ->
    let existing_user = App.Models.Accounts.find_by_id env.db user_id in
    let _ =
      App.Framework.Db.transaction env.db (fun tx ->
        (match existing_user with
         | Some _ -> ()
         | None ->
             App.Models.Accounts.create_user tx ~id:user_id
               ~email:"devstress@example.com" ~password_hash:"not-used-in-get"
               ~email_verified_at:(Some "2026-12-05T00:00:00Z"));
        (match App.Models.Publishing.find_post_tx tx post_id with
         | Some _ -> ()
         | None ->
             App.Models.Publishing.create_post_tx tx ~id:post_id ~team_slug
               ~author_id:user_id ~slug:"dev-stress-post"
               ~title:"Dev Supervisor Stress Fixture"
               ~subtitle:(Some "Zero-drop live reload")
               ~body:"Body fixture for 20-fiber concurrent hot-reload verification."
               ~status:"published"
               ~published_at:(Some "2026-12-05T00:00:00Z"));
        Ok ())
    in
    let session, raw_token =
      App.Framework.Session.Store.load_or_create env.sessions ~cookie_token:None
    in
    let principal : App.Framework.Session.Principal.t =
      {
        user_id;
        email = "devstress@example.com";
        email_verified_at = Some "2026-12-05T00:00:00Z";
      }
    in
    App.Framework.Session.set_principal session (Some principal);
    App.Framework.Session.Store.persist env.sessions session ~raw_token;
    (raw_token, post_uuid))

let parse_int_csv raw =
  String.split_on_char ',' raw
  |> List.filter_map (fun s ->
       let t = String.trim s in
       if t = "" then None else int_of_string_opt t)

let run_stress base_url fibers swaps inject_errors_csv sup_pid posts_file
    database_url_opt mode_s json_out =
  let database_url =
    match database_url_opt with
    | Some s when String.trim s <> "" -> String.trim s
    | _ -> (
        match Sys.getenv_opt "DATABASE_URL" with
        | Some s when String.trim s <> "" -> String.trim s
        | _ -> failwith "DATABASE_URL or --database-url is required")
  in
  let uri = Uri.of_string base_url in
  let host = Option.value (Uri.host uri) ~default:"127.0.0.1" in
  let port = Option.value (Uri.port uri) ~default:8000 in
  let inject_errors = parse_int_csv inject_errors_csv in
  let is_direct_mode = String.equal mode_s "direct-fd" in

  let orig_posts_ml = read_file posts_file in
  Fun.protect
    ~finally:(fun () -> write_file_atomic posts_file orig_posts_ml)
    (fun () ->
      let session_token, post_uuid = seed_fixture ~database_url in
      let cookie_hdr = ("Cookie", "laravel_ml_session=" ^ session_token) in

      Eio_main.run @@ fun stdenv ->
      Eio.Switch.run @@ fun sw ->
      let net =
        (stdenv#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t)
      in
      let clock = stdenv#clock in

      (* Wait for initial worker readiness on /healthz *)
      let rec wait_initial deadline =
        if Unix.gettimeofday () > deadline then
          failwith "Timed out waiting for initial supervisor /healthz 200 OK";
        match
          single_http_get ~net ~host ~port ~target:"/healthz" ~headers:[]
        with
        | Ok r when r.status = 200 -> ()
        | _ ->
            Eio.Time.sleep clock 0.05;
            wait_initial deadline
      in
      wait_initial (Unix.gettimeofday () +. 20.0);

      (* Counters shared across 20 load fibers *)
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
          let prev = Option.value (Hashtbl.find_opt seen_gens g) ~default:0 in
          Hashtbl.replace seen_gens g (prev + 1))
      in

      (* Spawn N concurrent keep-alive load fibers *)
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
                let use_api_work = (!iter_n + fiber_idx) mod 4 = 0 in
                let target, accept_hdr =
                  if use_api_work then
                    ( Printf.sprintf "/api/posts/%s?work_ms=25" post_uuid,
                      ("Accept", "application/json") )
                  else
                    ("/posts", ("Accept", "text/html"))
                in
                let min_expected_gen = Atomic.get confirmed_gen in
                let in_err_before = Atomic.get inject_window_active in
                let res =
                  Keepalive_conn.request ~parent_sw:sw conn ~target
                    ~headers:[ cookie_hdr; accept_hdr ]
                in
                let in_err_after = Atomic.get inject_window_active in
                let in_err = in_err_before || in_err_after in
                ignore (Atomic.fetch_and_add total_requests 1);
                (match res with
                 | Error _ -> ignore (Atomic.fetch_and_add transport_errors 1)
                 | Ok resp -> (
                     if resp.status = 502 || resp.status = 503 then
                       ignore (Atomic.fetch_and_add unintended_502_503 1)
                     else if resp.status = 200 then (
                       match get_header_ci resp.headers "X-Spike-Gen" with
                       | Some gs -> (
                           match int_of_string_opt (String.trim gs) with
                           | Some g ->
                               record_gen g;
                               if g < min_expected_gen then
                                 ignore
                                   (Atomic.fetch_and_add non_monotonic_gen 1)
                           | None -> ())
                       | None -> ())
                     else if resp.status = 500 && in_err then
                       ignore (Atomic.fetch_and_add expected_overlay_500s 1)
                     else
                       ignore (Atomic.fetch_and_add unexpected_status 1)));
                Eio.Fiber.yield ();
                loop ())
            in
            loop ());
          done_p)
      in

      (* Overlay check results & telemetry samples *)
      let overlay_checks_passed = ref 0 in
      let overlay_stale_200s = ref 0 in
      let overlay_recoveries = ref 0 in
      let fd_at_5 = ref None in
      let fd_at_50 = ref None in
      let rss_at_5 = ref None in
      let rss_at_50 = ref None in
      let rss_samples = ref [] in
      let swap_latencies_ms = ref [] in

      let wait_for_gen target_gen =
        let t0 = now_ms () in
        let deadline = Unix.gettimeofday () +. 20.0 in
        let rec poll () =
          if Unix.gettimeofday () > deadline then
            failwith
              (Printf.sprintf "Timed out waiting for X-Spike-Gen=%d" target_gen);
          match
            single_http_get ~net ~host ~port ~target:"/healthz" ~headers:[]
          with
          | Ok r when r.status = 200 -> (
              match get_header_ci r.headers "X-Spike-Gen" with
              | Some gs
                when Option.value (int_of_string_opt (String.trim gs))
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

      for swap_idx = 1 to swaps do
        if List.mem swap_idx inject_errors then (
          Atomic.set inject_window_active true;
          let broken_src =
            rewrite_spike_gen ~orig_source:orig_posts_ml
              ~gen_expr:
                (Printf.sprintf "let spike_gen : int = \"broken_swap_%d\""
                   swap_idx)
          in
          write_file_atomic posts_file broken_src;

          (* Wait for overlay 500 to engage *)
          let err_deadline = Unix.gettimeofday () +. 15.0 in
          let rec wait_500 () =
            if Unix.gettimeofday () > err_deadline then
              failwith
                (Printf.sprintf
                   "Timed out waiting for compile-error overlay on swap %d"
                   swap_idx);
            match
              single_http_get ~net ~host ~port ~target:"/posts"
                ~headers:[ cookie_hdr; ("Accept", "text/html") ]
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
                ~headers:[ cookie_hdr; ("Accept", "application/json") ]
            with
            | Ok r -> r
            | Error exn -> raise exn
          in
          (* Probe 5 times while broken to verify zero stale 200 responses *)
          for _ = 1 to 5 do
            match
              single_http_get ~net ~host ~port ~target:"/healthz"
                ~headers:[ ("Accept", "text/html") ]
            with
            | Ok r when r.status = 200 -> incr overlay_stale_200s
            | _ -> ()
          done;
          let html_ok =
            html_resp.status = 500
            && contains_sub html_resp.body "app/http/controllers/posts.ml:12"
            && contains_sub html_resp.body "/_dev/events"
          in
          let json_ok =
            if json_resp.status <> 500 then
              false
            else
              try
                let j = Yojson.Safe.from_string json_resp.body in
                let open Yojson.Safe.Util in
                let st = j |> member "state" |> to_string in
                let diags = j |> member "diagnostics" |> to_list in
                st = "build_failed"
                && List.exists
                     (fun d ->
                       (d |> member "path" |> to_string)
                       = "app/http/controllers/posts.ml"
                       && (d |> member "startLine" |> to_int) = 12)
                     diags
              with _ -> false
          in
          if html_ok && json_ok then incr overlay_checks_passed;

          (* Apply fixed edit for swap_idx and verify automatic recovery to 200 OK *)
          let fixed_src =
            rewrite_spike_gen ~orig_source:orig_posts_ml
              ~gen_expr:(Printf.sprintf "let spike_gen = \"%d\"" swap_idx)
          in
          write_file_atomic posts_file fixed_src;
          let dt = wait_for_gen swap_idx in
          swap_latencies_ms := dt :: !swap_latencies_ms;
          Atomic.set confirmed_gen swap_idx;
          incr overlay_recoveries;
          (* Brief settle so any fiber finishing an in-flight 500 overlay read completes *)
          Eio.Time.sleep clock 0.04;
          Atomic.set inject_window_active false)
        else (
          let next_src =
            rewrite_spike_gen ~orig_source:orig_posts_ml
              ~gen_expr:(Printf.sprintf "let spike_gen = \"%d\"" swap_idx)
          in
          write_file_atomic posts_file next_src;
          let dt = wait_for_gen swap_idx in
          swap_latencies_ms := dt :: !swap_latencies_ms;
          (* In proxy-unix-fd mode, cutover is atomic before wait_for_gen observes gen;
             allow 30ms for any request already dispatched to gen-1 (including 25ms work) to finish *)
          Eio.Time.sleep clock 0.035;
          Atomic.set confirmed_gen swap_idx);

        if swap_idx mod 5 = 0 then (
          let rss = sample_rss_kb sup_pid in
          let fds = sample_lsof_count sup_pid in
          rss_samples := (swap_idx, rss, fds) :: !rss_samples;
          if swap_idx = 5 then (
            fd_at_5 := fds;
            rss_at_5 := rss);
          if swap_idx = swaps then (
            fd_at_50 := fds;
            rss_at_50 := rss))
      done;

      (* Let load fibers run 150ms on final generation, then stop cleanly *)
      Eio.Time.sleep clock 0.15;
      Atomic.set stop_load true;
      List.iter Eio.Promise.await fiber_handles;

      let observed_gen_list =
        Eio.Mutex.use_ro seen_gens_mu (fun () ->
          Hashtbl.to_seq_keys seen_gens |> List.of_seq |> List.sort Int.compare)
      in
      let all_gens_observed =
        let rec check g =
          if g > swaps then true
          else List.mem g observed_gen_list && check (g + 1)
        in
        check 1
      in
      let sorted_swaps = List.sort Float.compare !swap_latencies_ms in
      let median_swap_ms =
        match sorted_swaps with
        | [] -> 0.0
        | xs -> List.nth xs (List.length xs / 2)
      in
      let fd_delta =
        match (!fd_at_5, !fd_at_50) with
        | Some a, Some b -> Some (b - a)
        | _ -> None
      in
      let rss_delta_kb =
        match (!rss_at_5, !rss_at_50) with
        | Some a, Some b -> Some (b - a)
        | _ -> None
      in

      let passed =
        if is_direct_mode then
          !overlay_recoveries = List.length inject_errors
        else
          Atomic.get transport_errors = 0
          && Atomic.get unintended_502_503 = 0
          && Atomic.get unexpected_status = 0
          && Atomic.get non_monotonic_gen = 0
          && all_gens_observed
          && !overlay_checks_passed = List.length inject_errors
          && !overlay_stale_200s = 0
          && !overlay_recoveries = List.length inject_errors
      in

      let summary_json =
        `Assoc
          [
            ("passed", `Bool passed);
            ("mode", `String mode_s);
            ("fibers", `Int fibers);
            ("swaps", `Int swaps);
            ("totalRequests", `Int (Atomic.get total_requests));
            ("transportErrors", `Int (Atomic.get transport_errors));
            ("unintended502or503", `Int (Atomic.get unintended_502_503));
            ("unexpectedStatus", `Int (Atomic.get unexpected_status));
            ("expectedOverlay500s", `Int (Atomic.get expected_overlay_500s));
            ("nonMonotonicGenAfterCutover", `Int (Atomic.get non_monotonic_gen));
            ("allGenerationsObserved", `Bool all_gens_observed);
            ("observedGenerationCount", `Int (List.length observed_gen_list));
            ("injectedErrorCount", `Int (List.length inject_errors));
            ("overlayChecksPassed", `Int !overlay_checks_passed);
            ("overlayStale200s", `Int !overlay_stale_200s);
            ("overlayRecoveries", `Int !overlay_recoveries);
            ("medianSwapWallMs", `Float median_swap_ms);
            ( "fdAtSwap5",
              match !fd_at_5 with Some n -> `Int n | None -> `Null );
            ( "fdAtFinalSwap",
              match !fd_at_50 with Some n -> `Int n | None -> `Null );
            ( "fdDelta",
              match fd_delta with Some n -> `Int n | None -> `Null );
            ( "rssKbAtSwap5",
              match !rss_at_5 with Some n -> `Int n | None -> `Null );
            ( "rssKbAtFinalSwap",
              match !rss_at_50 with Some n -> `Int n | None -> `Null );
            ( "rssDeltaKb",
              match rss_delta_kb with Some n -> `Int n | None -> `Null );
            ( "samplesEvery5Swaps",
              `List
                (List.rev_map
                   (fun (sw_i, r_opt, f_opt) ->
                     `Assoc
                       [
                         ("swap", `Int sw_i);
                         ( "rssKb",
                           match r_opt with Some n -> `Int n | None -> `Null );
                         ( "fds",
                           match f_opt with Some n -> `Int n | None -> `Null );
                       ])
                   !rss_samples) );
          ]
      in
      if json_out then
        print_endline (Yojson.Safe.to_string summary_json)
      else
        print_endline (Yojson.Safe.pretty_to_string summary_json);
      if passed then 0 else 1)

let url_arg =
  Arg.(
    value
    & opt string "http://127.0.0.1:8000"
    & info [ "url" ] ~docv:"URL" ~doc:"Base HTTP URL of spike-dev.")

let fibers_arg =
  Arg.(
    value & opt int 20
    & info [ "fibers" ] ~docv:"N" ~doc:"Concurrent HTTP load fibers.")

let swaps_arg =
  Arg.(
    value & opt int 50
    & info [ "swaps" ] ~docv:"N"
        ~doc:"Number of consecutive source edits and worker swaps.")

let inject_errors_arg =
  Arg.(
    value
    & opt string "15,30,45"
    & info [ "inject-errors" ] ~docv:"CSV"
        ~doc:"Comma-separated swap numbers that inject a compile error first.")

let sup_pid_arg =
  Arg.(
    value & opt int 0
    & info [ "supervisor-pid" ] ~docv:"PID"
        ~doc:"PID of spike-dev for FD and RSS sampling.")

let posts_file_arg =
  Arg.(
    value
    & opt string "app/http/controllers/posts.ml"
    & info [ "posts-file" ] ~docv:"PATH"
        ~doc:"Controller source file to edit during swaps.")

let database_url_arg =
  Arg.(
    value
    & opt (some string) None
    & info [ "database-url" ] ~docv:"URI"
        ~doc:"Database connection URI for seeding the authenticated stress fixture.")

let mode_arg =
  Arg.(
    value
    & opt string "proxy-unix-fd"
    & info [ "mode" ] ~docv:"MODE"
        ~doc:"Expected supervisor mode (proxy-unix-fd or direct-fd).")

let json_arg =
  Arg.(value & flag & info [ "json" ] ~doc:"Emit compact single-line JSON.")

let cmd =
  let info =
    Cmd.info "dev_stress_test"
      ~doc:"Concurrent hot-reload, compile-error overlay, and leak verifier."
  in
  Cmd.v info
    Term.(
      const run_stress $ url_arg $ fibers_arg $ swaps_arg $ inject_errors_arg
      $ sup_pid_arg $ posts_file_arg $ database_url_arg $ mode_arg $ json_arg)

let () = exit (Cmd.eval' cmd)
