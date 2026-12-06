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

let name = "cohttp-eio"

module Req_io = Cohttp.Request.Private.Make (Cohttp_eio.Private.IO)
module Resp_io = Cohttp.Response.Private.Make (Cohttp_eio.Private.IO)

let method_of_cohttp (m : Cohttp.Code.meth) : Shared.Route.Method.t option =
  Shared.Route.Method.of_string (Cohttp.Code.string_of_method m)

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

let has_request_body cohttp_req headers =
  match header_get_ci headers "transfer-encoding" with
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
        if t.reached_eof then
          raise End_of_file
        else
          match t.read_chunk () with
          | Cohttp.Transfer.Done ->
              t.reached_eof <- true;
              t.on_eof ();
              raise End_of_file
          | Cohttp.Transfer.Chunk "" ->
              single_read t dst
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
    ({ Chunk_source.read_chunk; on_eof; buffered = None; reached_eof = false }, chunk_source_ops)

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
          if n > 0 then
            t.write_str (Cstruct.to_string (Cstruct.sub buf 0 n));
          loop ()
      | exception End_of_file -> ()
    in
    loop ()
end

let writer_sink_ops = Eio.Flow.Pi.sink (module Writer_sink)

let make_writer_sink write_str : Eio.Flow.sink_ty Eio.Resource.t =
  Eio.Resource.T ({ Writer_sink.write_str }, writer_sink_ops)

let write_response ~output ~keep_alive (resp : raw_response) =
  let base_headers =
    List.fold_left
      (fun acc (k, v) -> Cohttp.Header.add acc k v)
      (Cohttp.Header.init ())
      (List.rev resp.headers)
  in
  let headers =
    let hs =
      if header_mem_ci resp.headers "connection" then
        base_headers
      else
        Cohttp.Header.add base_headers "Connection"
          (if keep_alive then "keep-alive" else "close")
    in
    match resp.body with
    | Empty ->
        if resp.status = 204 || resp.status = 304 || header_mem_ci resp.headers "content-length" then
          hs
        else
          Cohttp.Header.add hs "Content-Length" "0"
    | String s ->
        if header_mem_ci resp.headers "content-length" then
          hs
        else
          Cohttp.Header.add hs "Content-Length" (string_of_int (String.length s))
    | Stream { length = Some len; _ } ->
        if header_mem_ci resp.headers "content-length" then
          hs
        else
          Cohttp.Header.add hs "Content-Length" (Int64.to_string len)
    | Stream { length = None; _ } ->
        if header_mem_ci resp.headers "transfer-encoding" then
          hs
        else
          Cohttp.Header.add hs "Transfer-Encoding" "chunked"
  in
  let status = Cohttp.Code.status_of_code resp.status in
  let cohttp_resp = Cohttp.Response.make ~headers ~status () in
  Resp_io.write ~flush:false
    (fun writer ->
      match resp.body with
      | Empty -> ()
      | String "" -> ()
      | String s -> Resp_io.write_body writer s
      | Stream { write; _ } ->
          let sink =
            make_writer_sink (fun chunk -> Resp_io.write_body writer chunk)
          in
          write sink)
    cohttp_resp output;
  Eio.Buf_write.flush output

let serve_socket ~sw:_ ~clock ~header_read_timeout_s ~idle_keepalive_timeout_s
    ~request_deadline_s ~max_connections ~shutdown_drain_s ~socket ~stop
    ?on_ready handler =
  let handle_connection client_sock peer_addr =
    let client_addr = Format.asprintf "%a" Eio.Net.Sockaddr.pp peer_addr in
    let input =
      Eio.Buf_read.of_flow ~initial_size:16384 ~max_size:(256 * 1024) client_sock
    in
    try
      Eio.Buf_write.with_flow client_sock @@ fun output ->
      let rec loop ~is_first =
        let proceed =
          if is_first then
            true
          else if Eio.Promise.is_resolved stop then
            false
          else
            match
              Eio.Fiber.first
                (fun () ->
                  Eio.Promise.await stop;
                  `Stop)
                (fun () ->
                  match
                    Eio.Time.with_timeout clock idle_keepalive_timeout_s (fun () ->
                      Eio.Buf_read.ensure input 1;
                      Ok ())
                  with
                  | Ok () -> `Ready
                  | Error `Timeout -> `Timeout
                  | exception End_of_file -> `Eof
                  | exception Eio.Io (Eio.Net.E (Connection_reset _), _) -> `Eof)
            with
            | `Ready -> true
            | `Stop | `Timeout | `Eof -> false
        in
        if not proceed then
          ()
        else
          match
            Eio.Time.with_timeout clock header_read_timeout_s (fun () ->
              Ok (Req_io.read input))
          with
          | Error `Timeout ->
              (try
                 write_response ~output ~keep_alive:false
                   { status = 408; headers = []; body = Empty }
               with _ -> ())
          | Ok `Eof -> ()
          | Ok (`Invalid _) ->
              (try
                 write_response ~output ~keep_alive:false
                   { status = 400; headers = []; body = Empty }
               with _ -> ())
          | Ok (`Ok cohttp_req) -> (
              let headers = Cohttp.Header.to_list (Cohttp.Request.headers cohttp_req) in
              match method_of_cohttp (Cohttp.Request.meth cohttp_req) with
              | None ->
                  write_response ~output ~keep_alive:false
                    { status = 405; headers = []; body = Empty }
              | Some meth ->
                  let content_length = parse_content_length headers in
                  let req_has_body = has_request_body cohttp_req headers in
                  let body_eof = ref (not req_has_body) in
                  let body_reader_created = ref false in
                  let body_source () =
                    if not req_has_body then
                      (Eio.Flow.string_source "" :> Eio.Flow.source_ty Eio.Resource.t)
                    else (
                      body_reader_created := true;
                      let reader = Req_io.make_body_reader cohttp_req input in
                      make_body_source
                        ~read_chunk:(fun () -> Req_io.read_body_chunk reader)
                        ~on_eof:(fun () -> body_eof := true))
                  in
                  let resp_opt =
                    Eio.Switch.run @@ fun req_sw ->
                    let raw_req =
                      {
                        meth;
                        raw_target = Cohttp.Request.resource cohttp_req;
                        headers;
                        content_length;
                        client_addr;
                        sw = req_sw;
                        body_source;
                      }
                    in
                    match
                      Eio.Time.with_timeout clock request_deadline_s (fun () ->
                        Ok (handler raw_req))
                    with
                    | Ok resp -> Some resp
                    | Error `Timeout ->
                        Some { status = 408; headers = []; body = Empty }
                    | exception Eio.Io (Eio.Net.E (Connection_reset _), _) -> None
                    | exception End_of_file -> None
                    | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
                    | exception _ ->
                        Some { status = 500; headers = []; body = Empty }
                  in
                  match resp_opt with
                  | None -> ()
                  | Some resp ->
                      let force_close =
                        Eio.Promise.is_resolved stop
                        || resp.status = 413
                        || resp.status = 408
                        || (req_has_body && not !body_eof)
                        || (match header_get_ci resp.headers "connection" with
                            | Some v ->
                                String.equal (String.lowercase_ascii (String.trim v)) "close"
                            | None -> false)
                      in
                      let keep_alive =
                        (not force_close) && Cohttp.Request.is_keep_alive cohttp_req
                      in
                      write_response ~output ~keep_alive resp;
                      if keep_alive then
                        loop ~is_first:false)
      in
      loop ~is_first:true
    with
    | Eio.Io (Eio.Net.E (Connection_reset _), _) -> ()
    | End_of_file -> ()
    | Eio.Buf_read.Buffer_limit_exceeded -> ()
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
