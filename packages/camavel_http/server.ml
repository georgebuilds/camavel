module Config = struct
  type t = {
    header_read_timeout_s : float;
    idle_keepalive_timeout_s : float;
    request_deadline_s : float;
    default_max_body_bytes : int;
    max_connections : int;
    readiness_grace_s : float;
    shutdown_drain_s : float;
  }

  let default =
    {
      header_read_timeout_s = 5.0;
      idle_keepalive_timeout_s = 30.0;
      request_deadline_s = 30.0;
      default_max_body_bytes = 1_048_576;
      max_connections = 256;
      readiness_grace_s = 0.0;
      shutdown_drain_s = 5.0;
    }
end

type bind =
  [ `Tcp of string * int
  | `Unix_domain of string
  | `Inherited_fd of Unix.file_descr ]

type transport_connection = {
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
  is_secure : bool;
  close : unit -> unit;
}

type connection_upgrader =
  sw:Eio.Switch.t ->
  peer_addr:Eio.Net.Sockaddr.stream ->
  [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t ->
  (transport_connection, string) result

let stop_key : unit Eio.Promise.t Request.Attr.key =
  Request.Attr.create_key ~name:"camavel.http.server.stop" ()

let clock_key : float Eio.Time.clock_ty Eio.Resource.t Request.Attr.key =
  Request.Attr.create_key ~name:"camavel.http.server.clock" ()

let default_unix_socket_var = "CAMAVEL_UNIX_SOCKET"

let bind_from_env ?(fd_env = Fd_import.default_listen_fd_var)
    ?(unix_env = default_unix_socket_var) ~default_host ~default_port () =
  match Fd_import.listening_socket_from_env ~var:fd_env () with
  | Error _ as err -> err
  | Ok (Some fd) -> Ok (`Inherited_fd fd)
  | Ok None -> (
      match Sys.getenv_opt unix_env with
      | Some sock_path when String.length (String.trim sock_path) > 0 ->
          Ok (`Unix_domain (String.trim sock_path))
      | _ -> Ok (`Tcp (default_host, default_port)))

let install_signal_stop ~sw ~clock () =
  let stop_p, stop_u = Eio.Promise.create () in
  let resolved = Atomic.make false in
  let triggered = Atomic.make false in
  let pipe_r, pipe_w = Unix.pipe ~cloexec:true () in
  let pipe_closed = Atomic.make false in
  Unix.set_nonblock pipe_r;
  Unix.set_nonblock pipe_w;
  let resolve_once () =
    if Atomic.compare_and_set resolved false true then
      Eio.Promise.resolve stop_u ()
  in
  let on_signal _signum =
    Atomic.set triggered true;
    if not (Atomic.get pipe_closed) then
      try ignore (Unix.single_write_substring pipe_w "s" 0 1) with _ -> ()
  in
  let prev_sigpipe = Sys.signal Sys.sigpipe Sys.Signal_ignore in
  let prev_sigterm = Sys.signal Sys.sigterm (Sys.Signal_handle on_signal) in
  let prev_sigint = Sys.signal Sys.sigint (Sys.Signal_handle on_signal) in
  Eio.Switch.on_release sw (fun () ->
      Atomic.set pipe_closed true;
      Sys.set_signal Sys.sigterm prev_sigterm;
      Sys.set_signal Sys.sigint prev_sigint;
      Sys.set_signal Sys.sigpipe prev_sigpipe;
      (try Unix.close pipe_r with Unix.Unix_error _ -> ());
      try Unix.close pipe_w with Unix.Unix_error _ -> ());
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec wait_loop () =
        if Atomic.get triggered then ()
        else
          match
            Eio.Time.with_timeout clock 0.05 (fun () ->
                Eio_unix.await_readable pipe_r;
                Ok ())
          with
          | Ok () -> ()
          | Error `Timeout -> wait_loop ()
      in
      wait_loop ();
      (try
         let b = Bytes.create 16 in
         ignore (Unix.read pipe_r b 0 16)
       with _ -> ());
      resolve_once ();
      `Stop_daemon);
  stop_p

module Req_io = Cohttp.Request.Private.Make (Cohttp_eio.Private.IO)
module Resp_io = Cohttp.Response.Private.Make (Cohttp_eio.Private.IO)

let method_of_cohttp (m : Cohttp.Code.meth) : Method.t option =
  Method.of_string (Cohttp.Code.string_of_method m)

let parse_content_length headers =
  match Headers.get headers "Content-Length" with
  | None -> None
  | Some raw -> Int64.of_string_opt (String.trim raw)

let has_request_body cohttp_req headers =
  match Headers.get headers "Transfer-Encoding" with
  | Some te when String.length (String.trim te) > 0 -> true
  | _ -> (
      match parse_content_length headers with
      | Some n when n > 0L -> true
      | Some _ -> false
      | None -> Cohttp.Request.has_body cohttp_req = `Yes)

module Chunk_source = struct
  type t = {
    read_chunk : unit -> Cohttp.Transfer.chunk;
    on_eof : unit -> unit;
    mutable buffered : (string * int) option;
    mutable reached_eof : bool;
  }

  let read_methods = []

  let rec single_read t dst =
    let dst_len = Cstruct.length dst in
    match t.buffered with
    | Some (buf, pos) ->
        let avail = String.length buf - pos in
        if dst_len >= avail then (
          Cstruct.blit_from_string buf pos dst 0 avail;
          t.buffered <- None;
          avail)
        else (
          Cstruct.blit_from_string buf pos dst 0 dst_len;
          t.buffered <- Some (buf, pos + dst_len);
          dst_len)
    | None -> (
        if t.reached_eof then raise End_of_file
        else
          match t.read_chunk () with
          | Cohttp.Transfer.Done ->
              t.reached_eof <- true;
              t.on_eof ();
              raise End_of_file
          | Cohttp.Transfer.Chunk "" -> single_read t dst
          | Cohttp.Transfer.Chunk data ->
              t.buffered <- Some (data, 0);
              single_read t dst
          | Cohttp.Transfer.Final_chunk "" ->
              t.reached_eof <- true;
              t.on_eof ();
              raise End_of_file
          | Cohttp.Transfer.Final_chunk data ->
              t.reached_eof <- true;
              t.on_eof ();
              t.buffered <- Some (data, 0);
              single_read t dst)
end

let chunk_source_ops = Eio.Flow.Pi.source (module Chunk_source)

let make_body_source ~read_chunk ~on_eof : Eio.Flow.source_ty Eio.Resource.t =
  Eio.Resource.T
    ( { Chunk_source.read_chunk; on_eof; buffered = None; reached_eof = false },
      chunk_source_ops )

module Writer_sink = struct
  type t = { write_str : string -> unit }

  let single_write t bufs =
    let total = ref 0 in
    List.iter
      (fun cs ->
        let len = Cstruct.length cs in
        if len > 0 then (
          t.write_str (Cstruct.to_string cs);
          total := !total + len))
      bufs;
    !total

  let copy t ~src =
    let buf = Cstruct.create 16384 in
    let rec loop () =
      match Eio.Flow.single_read src buf with
      | n ->
          if n > 0 then t.write_str (Cstruct.to_string (Cstruct.sub buf 0 n));
          loop ()
      | exception End_of_file -> ()
    in
    loop ()
end

let writer_sink_ops = Eio.Flow.Pi.sink (module Writer_sink)

let make_writer_sink write_str : Eio.Flow.sink_ty Eio.Resource.t =
  Eio.Resource.T ({ Writer_sink.write_str }, writer_sink_ops)

exception Write_stalled

(* Fails when the peer does not accept any bytes for [timeout_s]. Raising from
   the writer fiber of [Buf_write.with_flow] cancels the whole connection, so
   this also covers upgraded WebSocket sessions and event streams. *)
module Timed_sink = struct
  type t = {
    sink : Eio.Flow.sink_ty Eio.Resource.t;
    clock : float Eio.Time.clock_ty Eio.Resource.t;
    timeout_s : float;
    max_batch : int option;
  }

  let limit_batch max bufs =
    let rec take left = function
      | [] -> []
      | _ when left <= 0 -> []
      | b :: rest ->
          let n = Cstruct.length b in
          if n >= left then [ Cstruct.sub b 0 left ]
          else b :: take (left - n) rest
    in
    take max bufs

  let single_write t bufs =
    let bufs =
      match t.max_batch with None -> bufs | Some max -> limit_batch max bufs
    in
    match
      Eio.Time.with_timeout t.clock t.timeout_s (fun () ->
          Ok (Eio.Flow.single_write t.sink bufs))
    with
    | Ok n -> n
    | Error `Timeout -> raise Write_stalled

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
end

let timed_sink_ops = Eio.Flow.Pi.sink (module Timed_sink)

(* A TLS flow writes a complete batch before it returns, so a batch is limited
   to one record there. Otherwise a slow client that is still reading a large
   response would look stalled. *)
let make_timed_sink ~clock ~timeout_s ~is_secure flow :
    Eio.Flow.sink_ty Eio.Resource.t =
  Eio.Resource.T
    ( {
        Timed_sink.sink = (flow :> Eio.Flow.sink_ty Eio.Resource.t);
        clock;
        timeout_s;
        max_batch = (if is_secure then Some 16_384 else None);
      },
      timed_sink_ops )

let has_unsafe_wire_chars s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c = 0x00 || c = 0x0d || c = 0x0a || c = 0x7f || (c < 0x20 && c <> 0x09)
      then true
      else loop (i + 1)
  in
  loop 0

let is_unbuffered_stream (resp : Response.t) =
  match resp.body with
  | Body.Stream { length = None; _ } ->
      let is_sse =
        match Response.header resp "Content-Type" with
        | Some ct ->
            String.starts_with ~prefix:"text/event-stream"
              (String.lowercase_ascii (String.trim ct))
        | None -> false
      in
      let no_buffer =
        match Response.header resp "X-Accel-Buffering" with
        | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "no"
        | None -> false
      in
      is_sse || no_buffer
  | _ -> false

let validate_headers_wire_safe resp_headers_list =
  List.iter
    (fun (k, v) ->
      if has_unsafe_wire_chars k || has_unsafe_wire_chars v then
        invalid_arg
          "Camavel_http.Server: refusing to serialize unsafe HTTP header")
    resp_headers_list

let write_upgrade_headers ~output (resp : Response.t) =
  let resp_headers_list = Headers.to_list resp.headers in
  validate_headers_wire_safe resp_headers_list;
  Eio.Buf_write.string output "HTTP/1.1 101 Switching Protocols\r\n";
  List.iter
    (fun (k, v) ->
      let low = String.lowercase_ascii k in
      if low <> "content-length" && low <> "transfer-encoding" then (
        Eio.Buf_write.string output k;
        Eio.Buf_write.string output ": ";
        Eio.Buf_write.string output v;
        Eio.Buf_write.string output "\r\n"))
    (List.rev resp_headers_list);
  Eio.Buf_write.string output "\r\n";
  Eio.Buf_write.flush output

let wait_client_eof input =
  let rec loop () =
    match Eio.Buf_read.ensure input 1 with
    | () ->
        let n = Eio.Buf_read.buffered_bytes input in
        if n > 0 then Eio.Buf_read.consume input n;
        loop ()
    | exception End_of_file -> ()
    | exception Eio.Io (Eio.Net.E (Connection_reset _), _) -> ()
  in
  loop ()

let max_unflushed_body_bytes = 65_536

let write_response ~output ?input ?stop ?(unbuffered_stream = false)
    ?(head = false) ~keep_alive (resp : Response.t) =
  let resp_headers_list = Headers.to_list resp.headers in
  validate_headers_wire_safe resp_headers_list;
  let base_headers =
    List.fold_left
      (fun acc (k, v) -> Cohttp.Header.add acc k v)
      (Cohttp.Header.init ())
      (List.rev resp_headers_list)
  in
  let has_header name = Option.is_some (Headers.get resp.headers name) in
  let headers =
    let hs =
      if not keep_alive then
        Cohttp.Header.replace base_headers "Connection" "close"
      else if has_header "Connection" then base_headers
      else Cohttp.Header.add base_headers "Connection" "keep-alive"
    in
    match resp.body with
    | Body.Empty ->
        if
          resp.status = Status.no_content
          || resp.status = Status.not_modified
          || has_header "Content-Length"
        then hs
        else Cohttp.Header.add hs "Content-Length" "0"
    | Body.String s ->
        if has_header "Content-Length" then hs
        else
          Cohttp.Header.add hs "Content-Length"
            (string_of_int (String.length s))
    | Body.Stream { length = Some len; _ } ->
        if has_header "Content-Length" then hs
        else Cohttp.Header.add hs "Content-Length" (Int64.to_string len)
    | Body.Stream { length = None; _ } ->
        if has_header "Transfer-Encoding" then hs
        else Cohttp.Header.add hs "Transfer-Encoding" "chunked"
  in
  let status = Cohttp.Code.status_of_code resp.status in
  let cohttp_resp = Cohttp.Response.make ~headers ~status () in
  Resp_io.write ~flush:false
    (fun writer ->
      match resp.body with
      | Body.Empty -> ()
      | Body.String "" -> ()
      | Body.String s -> if not head then Resp_io.write_body writer s
      | Body.Stream _ when head -> ()
      | Body.Stream { write; _ } ->
          if unbuffered_stream then (
            Eio.Buf_write.flush output;
            let sink =
              make_writer_sink (fun chunk ->
                  Resp_io.write_body writer chunk;
                  Eio.Buf_write.flush output)
            in
            match (input, stop) with
            | Some inp, Some stop_p ->
                Eio.Fiber.first
                  (fun () -> write sink)
                  (fun () ->
                    Eio.Fiber.first
                      (fun () -> wait_client_eof inp)
                      (fun () -> Eio.Promise.await stop_p))
            | Some inp, None ->
                Eio.Fiber.first
                  (fun () -> write sink)
                  (fun () -> wait_client_eof inp)
            | None, Some stop_p ->
                Eio.Fiber.first
                  (fun () -> write sink)
                  (fun () -> Eio.Promise.await stop_p)
            | None, None -> write sink)
          else
            (* Wait for the client regularly. Otherwise the whole body collects
               in memory when it is produced faster than the client reads. *)
            let unflushed = ref 0 in
            let sink =
              make_writer_sink (fun chunk ->
                  Resp_io.write_body writer chunk;
                  unflushed := !unflushed + String.length chunk;
                  if !unflushed >= max_unflushed_body_bytes then (
                    Eio.Buf_write.flush output;
                    unflushed := 0))
            in
            write sink)
    cohttp_resp output;
  Eio.Buf_write.flush output

let serve_socket ~sw:_ ~clock ~(config : Config.t) ~socket ~stop
    ?(is_draining = fun () -> false) ?readiness_grace_s ?on_ready
    ?upgrade_connection ?on_upgrade_error handler =
  let draining () = Eio.Promise.is_resolved stop || is_draining () in
  let eff_grace =
    Option.value readiness_grace_s ~default:config.readiness_grace_s
  in
  let grace_s =
    if Float.is_finite eff_grace && eff_grace > 0.0 then
      Float.min eff_grace config.shutdown_drain_s
    else 0.0
  in
  Eio.Switch.run @@ fun server_sw ->
  let accept_stop =
    if grace_s <= 0.0 then stop
    else
      let p, u = Eio.Promise.create () in
      Eio.Fiber.fork_daemon ~sw:server_sw (fun () ->
          Eio.Promise.await stop;
          Eio.Time.sleep clock grace_s;
          Eio.Promise.resolve u ();
          `Stop_daemon);
      p
  in
  let handle_connection client_sock peer_addr =
    let client_addr = Format.asprintf "%a" Eio.Net.Sockaddr.pp peer_addr in
    Eio.Switch.run @@ fun conn_sw ->
    let transport_res =
      match upgrade_connection with
      | None ->
          Ok
            {
              flow = (client_sock :> Eio.Flow.two_way_ty Eio.Resource.t);
              is_secure = false;
              close = (fun () -> ());
            }
      | Some upgrader -> (
          try upgrader ~sw:conn_sw ~peer_addr client_sock with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn -> Error (Printexc.to_string exn))
    in
    match transport_res with
    | Error reason ->
        Option.iter
          (fun cb -> cb ~peer_addr:client_addr reason)
          on_upgrade_error
    | Ok { flow; is_secure; close } ->
        Fun.protect
          ~finally:(fun () -> try close () with _ -> ())
          (fun () ->
            let input =
              Eio.Buf_read.of_flow ~initial_size:16384 ~max_size:(256 * 1024)
                flow
            in
            try
              Eio.Buf_write.with_flow
                (make_timed_sink ~clock
                   ~timeout_s:config.idle_keepalive_timeout_s ~is_secure flow)
              @@ fun output ->
              let rec loop ~is_first =
                let proceed =
                  if is_first then true
                  else if Eio.Promise.is_resolved accept_stop then false
                  else
                    match
                      Eio.Fiber.first
                        (fun () ->
                          Eio.Promise.await accept_stop;
                          `Stop)
                        (fun () ->
                          match
                            Eio.Time.with_timeout clock
                              config.idle_keepalive_timeout_s (fun () ->
                                Eio.Buf_read.ensure input 1;
                                Ok ())
                          with
                          | Ok () -> `Ready
                          | Error `Timeout -> `Timeout
                          | exception End_of_file -> `Eof
                          | exception Eio.Io (Eio.Net.E (Connection_reset _), _)
                            ->
                              `Eof)
                    with
                    | `Ready -> true
                    | `Stop | `Timeout | `Eof -> false
                in
                if not proceed then ()
                else
                  match
                    Eio.Time.with_timeout clock config.header_read_timeout_s
                      (fun () -> Ok (Req_io.read input))
                  with
                  | Error `Timeout -> (
                      try
                        write_response ~output ~keep_alive:false
                          (Response.text Status.request_timeout
                             "408 Request Timeout")
                      with
                      | Eio.Cancel.Cancelled _ as exn -> raise exn
                      | _ -> ())
                  | Ok `Eof -> ()
                  | Ok (`Invalid _) -> (
                      try
                        write_response ~output ~keep_alive:false
                          (Response.empty Status.bad_request)
                      with
                      | Eio.Cancel.Cancelled _ as exn -> raise exn
                      | _ -> ())
                  | Ok (`Ok cohttp_req) -> (
                      match
                        try
                          Ok
                            (Headers.of_list
                               (Cohttp.Header.to_list
                                  (Cohttp.Request.headers cohttp_req)))
                        with Invalid_argument _ -> Error ()
                      with
                      | Error () ->
                          write_response ~output ~keep_alive:false
                            (Response.empty Status.bad_request)
                      | Ok headers -> (
                          match
                            method_of_cohttp (Cohttp.Request.meth cohttp_req)
                          with
                          | None ->
                              write_response ~output ~keep_alive:false
                                (Response.empty Status.method_not_allowed)
                          | Some meth -> (
                              let content_length =
                                parse_content_length headers
                              in
                              let req_has_body =
                                has_request_body cohttp_req headers
                              in
                              let body_eof = ref (not req_has_body) in
                              let body_source () =
                                if not req_has_body then
                                  (Eio.Flow.string_source ""
                                    :> Eio.Flow.source_ty Eio.Resource.t)
                                else
                                  let reader =
                                    Req_io.make_body_reader cohttp_req input
                                  in
                                  make_body_source
                                    ~read_chunk:(fun () ->
                                      Req_io.read_body_chunk reader)
                                    ~on_eof:(fun () -> body_eof := true)
                              in
                              let resp_opt =
                                Eio.Switch.run @@ fun req_sw ->
                                let req =
                                  Request.make_stream ~meth
                                    ~raw_target:
                                      (Cohttp.Request.resource cohttp_req)
                                    ~headers ~content_length ~client_addr
                                    ~sw:req_sw ~body_source
                                  |> Request.with_is_secure is_secure
                                  |> Request.with_attr stop_key stop
                                  |> Request.with_attr clock_key clock
                                in
                                let run_handler () =
                                  try
                                    let resp =
                                      Deadline.with_deadline ~clock
                                        ~timeout_s:config.request_deadline_s
                                        (fun r ->
                                          try handler r
                                          with
                                          | Request.Payload_too_large
                                              { max_bytes; _ }
                                          ->
                                            Response
                                            .content_too_large_for_request
                                              ~max_bytes r)
                                        req
                                    in
                                    Some resp
                                  with
                                  | Eio.Io (Eio.Net.E (Connection_reset _), _)
                                    ->
                                      None
                                  | End_of_file -> None
                                  | Eio.Cancel.Cancelled _ as exn -> raise exn
                                  | _ ->
                                      Some
                                        (Response.empty
                                           Status.internal_server_error)
                                in
                                if req_has_body || is_secure then run_handler ()
                                else
                                  Eio.Fiber.first run_handler (fun () ->
                                      match Eio.Buf_read.ensure input 1 with
                                      | () -> Eio.Fiber.await_cancel ()
                                      | exception End_of_file -> None
                                      | exception
                                          Eio.Io
                                            (Eio.Net.E (Connection_reset _), _)
                                        ->
                                          None)
                              in
                              match resp_opt with
                              | None -> ()
                              | Some resp -> (
                                  match Response.Internal.take_upgrade resp with
                                  | Some upgrade_handler ->
                                      write_upgrade_headers ~output resp;
                                      Eio.Switch.run (fun conn_sw ->
                                          upgrade_handler ~sw:conn_sw ~clock
                                            ~stop ~input ~output)
                                  | None ->
                                      let unbuffered_stream =
                                        is_unbuffered_stream resp
                                      in
                                      let resp_wants_close =
                                        match
                                          Response.header resp "Connection"
                                        with
                                        | Some v ->
                                            String.equal
                                              (String.lowercase_ascii
                                                 (String.trim v))
                                              "close"
                                        | None -> false
                                      in
                                      let force_close =
                                        unbuffered_stream || draining ()
                                        || resp.status
                                           = Status.content_too_large
                                        || resp.status = Status.request_timeout
                                        || (req_has_body && not !body_eof)
                                        || resp_wants_close
                                      in
                                      let keep_alive =
                                        (not force_close)
                                        && Cohttp.Request.is_keep_alive
                                             cohttp_req
                                      in
                                      write_response ~output
                                        ?input:
                                          (if unbuffered_stream then Some input
                                           else None)
                                        ?stop:
                                          (if unbuffered_stream then Some stop
                                           else None)
                                        ~unbuffered_stream
                                        ~head:(meth = Method.HEAD) ~keep_alive
                                        resp;
                                      if keep_alive then loop ~is_first:false)))
                      )
              in
              loop ~is_first:true
            with
            | Eio.Io (Eio.Net.E (Connection_reset _), _) -> ()
            | End_of_file -> ()
            | Eio.Buf_read.Buffer_limit_exceeded -> ()
            | Eio.Cancel.Cancelled _ as exn -> raise exn
            | _ -> ())
  in
  Eio.Fiber.first
    (fun () ->
      Option.iter (fun f -> f ()) on_ready;
      Eio.Net.run_server ~max_connections:config.max_connections
        ~stop:accept_stop
        ~on_error:(fun _ -> ())
        socket handle_connection)
    (fun () ->
      Eio.Promise.await stop;
      Eio.Time.sleep clock config.shutdown_drain_s)

let strip_ipv6_brackets s =
  let len = String.length s in
  if len >= 2 && s.[0] = '[' && s.[len - 1] = ']' then String.sub s 1 (len - 2)
  else s

let ip_of_host host =
  let trimmed = strip_ipv6_brackets (String.trim host) in
  if String.equal (String.lowercase_ascii trimmed) "localhost" then
    Eio.Net.Ipaddr.V4.loopback
  else if String.equal trimmed "127.0.0.1" then Eio.Net.Ipaddr.V4.loopback
  else if String.equal trimmed "0.0.0.0" then Eio.Net.Ipaddr.V4.any
  else if String.equal trimmed "" then
    invalid_arg "Camavel_http.Server.ip_of_host: bind host cannot be empty"
  else
    match Unix.inet_addr_of_string trimmed with
    | addr -> Eio_unix.Net.Ipaddr.of_unix addr
    | exception Failure _ ->
        invalid_arg
          (Printf.sprintf "Camavel_http.Server.ip_of_host: invalid bind host %S"
             host)

let serve ~sw ~env ~config ~bind ~stop ?is_draining ?readiness_grace_s ?on_ready
    ?upgrade_connection ?on_upgrade_error handler =
  let net = (env#net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t) in
  let clock = (env#clock : float Eio.Time.clock_ty Eio.Resource.t) in
  let listen_sock :
      [ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t =
    match bind with
    | `Inherited_fd fd ->
        (Eio_unix.Net.import_socket_listening ~sw ~close_unix:false fd
          :> [ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t)
    | `Unix_domain path ->
        (try Unix.unlink path with Unix.Unix_error _ -> ());
        Eio.Net.listen net ~sw ~backlog:128 ~reuse_addr:true (`Unix path)
    | `Tcp (host, port) ->
        let ip = ip_of_host host in
        Eio.Net.listen net ~sw ~backlog:128 ~reuse_addr:true (`Tcp (ip, port))
  in
  serve_socket ~sw ~clock ~config ~socket:listen_sock ~stop ?is_draining
    ?readiness_grace_s ?on_ready ?upgrade_connection ?on_upgrade_error handler
