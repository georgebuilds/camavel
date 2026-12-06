type body =
  | Empty
  | String of string
  | Stream of {
      length : int64 option;
      write : Eio.Flow.sink_ty Eio.Resource.t -> unit;
    }

type raw_request = {
  meth : Shared.Route.Method.t;
  raw_target : string;
  headers : (string * string) list;
  content_length : int64 option;
  client_addr : string;
  sw : Eio.Switch.t;
  body_source : unit -> Eio.Flow.source_ty Eio.Resource.t;
}

type raw_response = {
  status : int;
  headers : (string * string) list;
  body : body;
}

let name = "httpun-eio"

let method_of_httpun (m : Httpun.Method.t) : Shared.Route.Method.t option =
  Shared.Route.Method.of_string (Httpun.Method.to_string m)

let header_mem_ci headers target =
  let t = String.lowercase_ascii target in
  List.exists (fun (k, _) -> String.equal (String.lowercase_ascii k) t) headers

let header_get_ci headers target =
  let t = String.lowercase_ascii target in
  List.find_map
    (fun (k, v) -> if String.equal (String.lowercase_ascii k) t then Some v else None)
    headers

let parse_content_length headers =
  match header_get_ci headers "content-length" with
  | None -> None
  | Some raw -> Int64.of_string_opt (String.trim raw)

module Reader_source = struct
  type t = {
    reader : Httpun.Body.Reader.t;
    disconnected : unit Eio.Promise.t;
    mutable buffered : (Cstruct.t * int) option;
    mutable eof : bool;
  }

  let read_methods = []

  let rec single_read t dst =
    let dst_len = Cstruct.length dst in
    match t.buffered with
    | Some (cs, pos) ->
        let avail = Cstruct.length cs - pos in
        if dst_len >= avail then (
          Cstruct.blit cs pos dst 0 avail;
          t.buffered <- None;
          avail)
        else (
          Cstruct.blit cs pos dst 0 dst_len;
          t.buffered <- Some (cs, pos + dst_len);
          dst_len)
    | None ->
        if t.eof || Eio.Promise.is_resolved t.disconnected then
          raise End_of_file
        else
          let p, u = Eio.Promise.create () in
          let resolved = ref false in
          let resolve_once v =
            if not !resolved then (
              resolved := true;
              Eio.Promise.resolve u v)
          in
          Httpun.Body.Reader.schedule_read t.reader
            ~on_eof:(fun () -> resolve_once `Eof)
            ~on_read:(fun bs ~off ~len ->
              let copy = Cstruct.create len in
              let src = Cstruct.of_bigarray bs ~off ~len in
              Cstruct.blit src 0 copy 0 len;
              resolve_once (`Chunk copy));
          let res =
            Eio.Fiber.first
              (fun () ->
                Eio.Promise.await t.disconnected;
                `Disconnected)
              (fun () -> Eio.Promise.await p)
          in
          match res with
          | `Eof | `Disconnected ->
              t.eof <- true;
              raise End_of_file
          | `Chunk cs ->
              if Cstruct.length cs = 0 then
                single_read t dst
              else (
                t.buffered <- Some (cs, 0);
                single_read t dst)
end

let reader_source_ops = Eio.Flow.Pi.source (module Reader_source)

let make_body_source ~disconnected reader : Eio.Flow.source_ty Eio.Resource.t =
  Eio.Resource.T
    ({ Reader_source.reader; disconnected; buffered = None; eof = false }, reader_source_ops)

module Writer_sink = struct
  type t = { writer : Httpun.Body.Writer.t }

  let write_chunk writer cs =
    let len = Cstruct.length cs in
    if len > 0 then (
      let s = Cstruct.to_string cs in
      Httpun.Body.Writer.write_string writer s;
      let p, u = Eio.Promise.create () in
      Httpun.Body.Writer.flush writer (fun res -> Eio.Promise.resolve u res);
      match Eio.Promise.await p with
      | `Written -> ()
      | `Closed -> raise End_of_file)

  let single_write t bufs =
    let total = ref 0 in
    List.iter
      (fun cs ->
        write_chunk t.writer cs;
        total := !total + Cstruct.length cs)
      bufs;
    !total

  let copy t ~src =
    let buf = Cstruct.create 16384 in
    let rec loop () =
      match Eio.Flow.single_read src buf with
      | n ->
          if n > 0 then
            write_chunk t.writer (Cstruct.sub buf 0 n);
          loop ()
      | exception End_of_file -> ()
    in
    loop ()
end

let writer_sink_ops = Eio.Flow.Pi.sink (module Writer_sink)

let make_writer_sink writer : Eio.Flow.sink_ty Eio.Resource.t =
  Eio.Resource.T ({ Writer_sink.writer }, writer_sink_ops)

type conn_phase =
  | Reading_header of float
  | In_request of float
  | Idle_keepalive of float
  | Closing

let write_httpun_response ~reqd ~force_close (resp : raw_response) =
  let hs =
    let base = resp.headers in
    let with_conn =
      if force_close then
        let filtered =
          List.filter
            (fun (k, _) -> not (String.equal (String.lowercase_ascii k) "connection"))
            base
        in
        filtered @ [ ("Connection", "close") ]
      else
        base
    in
    match resp.body with
    | Empty ->
        if resp.status = 204 || resp.status = 304 || header_mem_ci with_conn "content-length" then
          with_conn
        else
          with_conn @ [ ("Content-Length", "0") ]
    | String s ->
        if header_mem_ci with_conn "content-length" then
          with_conn
        else
          with_conn @ [ ("Content-Length", string_of_int (String.length s)) ]
    | Stream { length = Some len; _ } ->
        if header_mem_ci with_conn "content-length" then
          with_conn
        else
          with_conn @ [ ("Content-Length", Int64.to_string len) ]
    | Stream { length = None; _ } ->
        if header_mem_ci with_conn "transfer-encoding" then
          with_conn
        else
          with_conn @ [ ("Transfer-Encoding", "chunked") ]
  in
  let httpun_headers = Httpun.Headers.of_list hs in
  let status = Httpun.Status.of_code resp.status in
  let httpun_resp = Httpun.Response.create ~headers:httpun_headers status in
  match resp.body with
  | Empty ->
      let writer =
        Httpun.Reqd.respond_with_streaming ~flush_headers_immediately:true reqd httpun_resp
      in
      let p, u = Eio.Promise.create () in
      Httpun.Body.Writer.flush writer (fun _ -> Eio.Promise.resolve u ());
      Httpun.Body.Writer.close writer;
      Eio.Promise.await p
  | String s ->
      let writer =
        Httpun.Reqd.respond_with_streaming ~flush_headers_immediately:true reqd httpun_resp
      in
      if String.length s > 0 then
        Httpun.Body.Writer.write_string writer s;
      let p, u = Eio.Promise.create () in
      Httpun.Body.Writer.flush writer (fun _ -> Eio.Promise.resolve u ());
      Httpun.Body.Writer.close writer;
      Eio.Promise.await p
  | Stream { write; _ } ->
      let writer =
        Httpun.Reqd.respond_with_streaming ~flush_headers_immediately:true reqd httpun_resp
      in
      Fun.protect
        ~finally:(fun () ->
          if not (Httpun.Body.Writer.is_closed writer) then
            Httpun.Body.Writer.close writer)
        (fun () ->
          let sink = make_writer_sink writer in
          write sink;
          let p, u = Eio.Promise.create () in
          Httpun.Body.Writer.flush writer (fun _ -> Eio.Promise.resolve u ());
          Eio.Promise.await p)

let serve_socket ~sw:_ ~clock ~header_read_timeout_s ~idle_keepalive_timeout_s
    ~request_deadline_s ~max_connections ~shutdown_drain_s ~socket ~stop
    ?on_ready handler =
  let httpun_config : Httpun.Config.t =
    {
      read_buffer_size = 8192;
      request_body_buffer_size = 8192;
      response_buffer_size = 4096;
      response_body_buffer_size = 8192;
    }
  in
  let handle_connection client_sock peer_addr =
    let client_addr = Format.asprintf "%a" Eio.Net.Sockaddr.pp peer_addr in
    let phase = ref (Reading_header (Eio.Time.now clock +. header_read_timeout_s)) in
    let phase_changed = Eio.Condition.create () in
    let disconnected_p, disconnected_u = Eio.Promise.create () in
    let mark_disconnected () =
      if not (Eio.Promise.is_resolved disconnected_p) then
        Eio.Promise.resolve disconnected_u ()
    in
    let set_phase p =
      phase := p;
      Eio.Condition.broadcast phase_changed
    in
    let rec watchdog () =
      match !phase with
      | Closing -> ()
      | Idle_keepalive deadline when Eio.Promise.is_resolved stop ->
          let _ = deadline in
          ()
      | (Reading_header deadline | In_request deadline | Idle_keepalive deadline) as cur ->
          let remaining = deadline -. Eio.Time.now clock in
          if remaining <= 0.0 then
            ()
          else
            let woke =
              match cur with
              | Idle_keepalive _ ->
                  Eio.Fiber.first
                    (fun () ->
                      Eio.Promise.await stop;
                      `Stop)
                    (fun () ->
                      Eio.Fiber.first
                        (fun () ->
                          Eio.Condition.await_no_mutex phase_changed;
                          `Changed)
                        (fun () ->
                          Eio.Time.sleep clock remaining;
                          `Expired))
              | Reading_header _ | In_request _ ->
                  Eio.Fiber.first
                    (fun () ->
                      Eio.Condition.await_no_mutex phase_changed;
                      `Changed)
                    (fun () ->
                      Eio.Time.sleep clock remaining;
                      `Expired)
              | Closing -> `Stop
            in
            match woke with
            | `Changed -> watchdog ()
            | `Expired | `Stop -> ()
    in
    Eio.Switch.run @@ fun conn_sw ->
    let request_handler _addr ({ Gluten.reqd; upgrade = _ } : Httpun.Reqd.t Gluten.reqd) =
      let httpun_req = Httpun.Reqd.request reqd in
      let body_reader = Httpun.Reqd.request_body reqd in
      set_phase (In_request (Eio.Time.now clock +. request_deadline_s));
      Eio.Fiber.fork ~sw:conn_sw (fun () ->
        let headers = Httpun.Headers.to_list httpun_req.headers in
        match method_of_httpun httpun_req.meth with
        | None ->
            Httpun.Body.Reader.close body_reader;
            write_httpun_response ~reqd ~force_close:true
              { status = 405; headers = []; body = Empty };
            set_phase Closing
        | Some meth ->
            let content_length = parse_content_length headers in
            let body_source () =
              make_body_source ~disconnected:disconnected_p body_reader
            in
            let resp_opt =
              Eio.Switch.run @@ fun req_sw ->
              let raw_req =
                {
                  meth;
                  raw_target = httpun_req.target;
                  headers;
                  content_length;
                  client_addr;
                  sw = req_sw;
                  body_source;
                }
              in
              Eio.Fiber.first
                (fun () ->
                  Eio.Promise.await disconnected_p;
                  None)
                (fun () ->
                  match
                    Eio.Time.with_timeout clock request_deadline_s (fun () ->
                      Ok (handler raw_req))
                  with
                  | Ok resp -> Some resp
                  | Error `Timeout ->
                      Some { status = 408; headers = []; body = Empty }
                  | exception End_of_file -> None
                  | exception Eio.Io (Eio.Net.E (Connection_reset _), _) -> None
                  | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
                  | exception _ ->
                      Some { status = 500; headers = []; body = Empty })
            in
            match resp_opt with
            | None ->
                Httpun.Body.Reader.close body_reader;
                set_phase Closing
            | Some resp ->
                let force_close =
                  Eio.Promise.is_resolved stop
                  || resp.status = 413
                  || resp.status = 408
                  || (not (Httpun.Request.persistent_connection httpun_req))
                  || (match header_get_ci resp.headers "connection" with
                      | Some v ->
                          String.equal (String.lowercase_ascii (String.trim v)) "close"
                      | None -> false)
                in
                if force_close then
                  Httpun.Body.Reader.close body_reader;
                (try write_httpun_response ~reqd ~force_close resp with _ -> ());
                if force_close then
                  set_phase Closing
                else
                  set_phase
                    (Idle_keepalive (Eio.Time.now clock +. idle_keepalive_timeout_s)))
    in
    let error_handler _addr ?request:_ _error start_response =
      mark_disconnected ();
      (try
         let writer = start_response (Httpun.Headers.of_list [ ("Connection", "close") ]) in
         Httpun.Body.Writer.close writer
       with _ -> ());
      set_phase Closing
    in
    try
      Eio.Fiber.first
        (fun () ->
          Fun.protect
            ~finally:(fun () ->
              mark_disconnected ();
              set_phase Closing)
            (fun () ->
              Httpun_eio.Server.create_connection_handler ~config:httpun_config
                ~request_handler ~error_handler ~sw:conn_sw peer_addr client_sock))
        (fun () -> watchdog ())
    with
    | Eio.Io (Eio.Net.E (Connection_reset _), _) -> ()
    | End_of_file -> ()
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | _ -> ()
  in
  Eio.Fiber.first
    (fun () ->
      Option.iter (fun f -> f ()) on_ready;
      Eio.Net.run_server ~max_connections ~stop ~on_error:(fun _ -> ()) socket
        handle_connection)
    (fun () ->
      Eio.Promise.await stop;
      Eio.Time.sleep clock shutdown_drain_s)
