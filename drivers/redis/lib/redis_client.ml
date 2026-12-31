(* MIT License. Pure-OCaml Eio RESP3 pooled Redis/Valkey client and Subscriber. *)

type error =
  | Connect_failed of string
  | Tls_required of string
  | Auth_failed of string
  | Timeout of string
  | Protocol of Resp3.parse_error
  | Server_error of { code : string; message : string }
  | Pool_closed

let pp_error fmt = function
  | Connect_failed msg -> Format.fprintf fmt "Redis connect failed: %s" msg
  | Tls_required msg -> Format.fprintf fmt "Redis TLS required: %s" msg
  | Auth_failed msg -> Format.fprintf fmt "Redis authentication failed: %s" msg
  | Timeout msg -> Format.fprintf fmt "Redis timeout: %s" msg
  | Protocol err -> Resp3.pp_parse_error fmt err
  | Server_error { code; message } ->
      Format.fprintf fmt "Redis server error %s: %s" code message
  | Pool_closed -> Format.pp_print_string fmt "Redis connection pool is closed"

let error_to_string err = Format.asprintf "%a" pp_error err

let sanitize_error_msg (cfg : Redis_config.t) msg =
  match cfg.password with
  | None -> msg
  | Some secret ->
      let raw = Camavel.Secret.expose_for_crypto secret in
      let rlen = String.length raw in
      if rlen = 0 then msg
      else
        let mlen = String.length msg in
        let buf = Buffer.create mlen in
        let rec loop i =
          if i >= mlen then Buffer.contents buf
          else if i + rlen <= mlen && String.sub msg i rlen = raw then (
            Buffer.add_string buf Camavel.Secret.redacted;
            loop (i + rlen))
          else (
            Buffer.add_char buf msg.[i];
            loop (i + 1))
        in
        loop 0

type conn = { flow : Redis_config.flow; reader : Eio.Buf_read.t }

let close_conn c = try Eio.Flow.close c.flow with _ -> ()

let resolve_addr ~net ~host ~port =
  let trimmed = String.trim host in
  if String.equal (String.lowercase_ascii trimmed) "localhost" then
    Ok (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  else
    match Unix.inet_addr_of_string trimmed with
    | addr -> Ok (`Tcp (Eio_unix.Net.Ipaddr.of_unix addr, port))
    | exception Failure _ -> (
        match
          Eio.Net.getaddrinfo_stream ~service:(string_of_int port) net trimmed
        with
        | addr :: _ -> Ok addr
        | [] -> Error (Connect_failed ("Could not resolve host " ^ trimmed))
        | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
        | exception exn ->
            Error
              (Connect_failed
                 (Printf.sprintf "DNS resolution failed for %s: %s" trimmed
                    (Printexc.to_string exn))))

let rec read_reply_skipping_push reader =
  match Resp3.read_value reader with
  | Ok (Resp3.Push _) -> read_reply_skipping_push reader
  | other -> other

let send_raw_on_conn ~clock ~timeout_s ~cfg conn args =
  let encoded = Resp3.encode_command args in
  match
    Eio.Time.with_timeout clock timeout_s (fun () ->
        try
          Eio.Flow.copy_string encoded conn.flow;
          match read_reply_skipping_push conn.reader with
          | Ok v -> Ok (Ok v)
          | Error pe -> Ok (Error (Protocol pe))
        with
        | Eio.Cancel.Cancelled _ as exn -> raise exn
        | exn ->
            Ok
              (Error
                 (Connect_failed
                    (sanitize_error_msg cfg (Printexc.to_string exn)))))
  with
  | Ok res -> res
  | Error `Timeout -> Error (Timeout "Redis command timed out")

let open_connection ~sw ~net ~clock ?tls_upgrader (cfg : Redis_config.t) =
  if cfg.use_tls && Option.is_none tls_upgrader then
    Error
      (Tls_required
         "rediss:// URI requires an explicit ~tls_upgrader capability")
  else
    match resolve_addr ~net ~host:cfg.host ~port:cfg.port with
    | Error _ as err -> err
    | Ok addr -> (
        let connect_res =
          Eio.Time.with_timeout clock cfg.connect_timeout_s (fun () ->
              try
                let sock = Eio.Net.connect ~sw net addr in
                let raw_flow = (sock :> Redis_config.flow) in
                let close_raw () =
                  Eio.Cancel.protect (fun () ->
                      try Eio.Flow.close raw_flow with _ -> ())
                in
                match (cfg.use_tls, tls_upgrader) with
                | true, Some upgrade -> (
                    match upgrade ~sw ~host:cfg.host raw_flow with
                    | Ok tls_flow -> Ok (Ok tls_flow)
                    | Error msg ->
                        close_raw ();
                        Ok (Error (Connect_failed (sanitize_error_msg cfg msg)))
                    | exception exn ->
                        close_raw ();
                        raise exn)
                | false, _ -> Ok (Ok raw_flow)
                | true, None ->
                    close_raw ();
                    Ok (Error (Tls_required "TLS upgrader missing"))
              with
              | Eio.Cancel.Cancelled _ as exn -> raise exn
              | exn ->
                  Ok
                    (Error
                       (Connect_failed
                          (sanitize_error_msg cfg (Printexc.to_string exn)))))
        in
        match connect_res with
        | Error `Timeout -> Error (Timeout "Redis connect timed out")
        | Ok (Error _ as err) -> err
        | Ok (Ok flow) -> (
            let reader =
              Eio.Buf_read.of_flow ~initial_size:16384
                ~max_size:(Resp3.default_max_bulk_bytes + 4096)
                flow
            in
            let conn = { flow; reader } in
            let hello_args =
              match (cfg.username, cfg.password) with
              | _, None -> [ "HELLO"; "3" ]
              | Some user, Some pass ->
                  [
                    "HELLO";
                    "3";
                    "AUTH";
                    user;
                    Camavel.Secret.expose_for_crypto pass;
                  ]
              | None, Some pass ->
                  [
                    "HELLO";
                    "3";
                    "AUTH";
                    "default";
                    Camavel.Secret.expose_for_crypto pass;
                  ]
            in
            let handshake () =
              match
                send_raw_on_conn ~clock ~timeout_s:cfg.connect_timeout_s ~cfg
                  conn hello_args
              with
              | Error _ as err ->
                  close_conn conn;
                  err
              | Ok (Resp3.Simple_error { code; message })
              | Ok (Resp3.Bulk_error { code; message }) ->
                  close_conn conn;
                  let clean = sanitize_error_msg cfg message in
                  if
                    String.equal code "WRONGPASS"
                    || String.equal code "NOAUTH" || String.equal code "NOPERM"
                  then Error (Auth_failed (code ^ ": " ^ clean))
                  else Error (Server_error { code; message = clean })
              | Ok _ -> (
                  if cfg.database = 0 then Ok conn
                  else
                    match
                      send_raw_on_conn ~clock ~timeout_s:cfg.connect_timeout_s
                        ~cfg conn
                        [ "SELECT"; string_of_int cfg.database ]
                    with
                    | Ok (Resp3.Simple_string _) -> Ok conn
                    | Ok (Resp3.Simple_error { code; message })
                    | Ok (Resp3.Bulk_error { code; message }) ->
                        close_conn conn;
                        Error
                          (Server_error
                             { code; message = sanitize_error_msg cfg message })
                    | Ok _ -> Ok conn
                    | Error _ as err ->
                        close_conn conn;
                        err)
            in
            try handshake ()
            with exn ->
              Eio.Cancel.protect (fun () -> close_conn conn);
              raise exn))

type t = {
  sw : Eio.Switch.t;
  net : [ `Generic ] Eio.Net.ty Eio.Resource.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  tls_upgrader : Redis_config.tls_upgrader option;
  config : Redis_config.t;
  mu : Eio.Mutex.t;
  cond : Eio.Condition.t;
  idle : conn Queue.t;
  mutable total : int;
  mutable closed : bool;
}

let close t =
  let to_close =
    Eio.Mutex.use_rw ~protect:true t.mu (fun () ->
        t.closed <- true;
        let lst = Queue.fold (fun acc c -> c :: acc) [] t.idle in
        Queue.clear t.idle;
        t.total <- 0;
        Eio.Condition.broadcast t.cond;
        lst)
  in
  List.iter close_conn to_close

let create ~sw ~net ~clock ?tls_upgrader (cfg : Redis_config.t) =
  let generic_net = (net :> [ `Generic ] Eio.Net.ty Eio.Resource.t) in
  match open_connection ~sw ~net:generic_net ~clock ?tls_upgrader cfg with
  | Error _ as err -> err
  | Ok first_conn ->
      let idle = Queue.create () in
      Queue.add first_conn idle;
      let pool =
        {
          sw;
          net = generic_net;
          clock;
          tls_upgrader;
          config = cfg;
          mu = Eio.Mutex.create ();
          cond = Eio.Condition.create ();
          idle;
          total = 1;
          closed = false;
        }
      in
      Eio.Switch.on_release sw (fun () -> close pool);
      Ok pool

let config t = t.config

let acquire t =
  let slot =
    Eio.Mutex.lock t.mu;
    Fun.protect
      ~finally:(fun () -> Eio.Mutex.unlock t.mu)
      (fun () ->
        let rec loop () =
          if t.closed then `Closed
          else
            match Queue.take_opt t.idle with
            | Some c -> `Existing c
            | None ->
                if t.total < t.config.pool_size then (
                  t.total <- t.total + 1;
                  `Create)
                else (
                  Eio.Condition.await t.cond t.mu;
                  loop ())
        in
        loop ())
  in
  match slot with
  | `Closed -> Error Pool_closed
  | `Existing c -> Ok (`Reused, c)
  | `Create -> (
      match
        open_connection ~sw:t.sw ~net:t.net ~clock:t.clock
          ?tls_upgrader:t.tls_upgrader t.config
      with
      | Ok c -> Ok (`New, c)
      | Error _ as err ->
          Eio.Cancel.protect (fun () ->
              Eio.Mutex.use_rw ~protect:true t.mu (fun () ->
                  t.total <- max 0 (t.total - 1);
                  Eio.Condition.broadcast t.cond));
          err
      | exception exn ->
          Eio.Cancel.protect (fun () ->
              Eio.Mutex.use_rw ~protect:true t.mu (fun () ->
                  t.total <- max 0 (t.total - 1);
                  Eio.Condition.broadcast t.cond));
          raise exn)

let release_ok t conn =
  let must_close =
    Eio.Mutex.use_rw ~protect:true t.mu (fun () ->
        if t.closed then true
        else (
          Queue.add conn t.idle;
          Eio.Condition.broadcast t.cond;
          false))
  in
  if must_close then close_conn conn

let release_broken t conn =
  close_conn conn;
  Eio.Mutex.use_rw ~protect:true t.mu (fun () ->
      t.total <- max 0 (t.total - 1);
      Eio.Condition.broadcast t.cond)

let command_on t conn args =
  match
    send_raw_on_conn ~clock:t.clock ~timeout_s:t.config.command_timeout_s
      ~cfg:t.config conn args
  with
  | Ok (Resp3.Simple_error { code; message })
  | Ok (Resp3.Bulk_error { code; message }) ->
      release_ok t conn;
      Error
        (Server_error { code; message = sanitize_error_msg t.config message })
  | Ok v ->
      release_ok t conn;
      Ok v
  | Error _ as err ->
      release_broken t conn;
      err
  | exception (Eio.Cancel.Cancelled _ as exn) ->
      Eio.Cancel.protect (fun () -> release_broken t conn);
      raise exn

let command t args =
  match acquire t with
  | Error _ as err -> err
  | Ok (_, conn) -> command_on t conn args

let drop_idle t =
  let stale =
    Eio.Mutex.use_rw ~protect:true t.mu (fun () ->
        let conns = List.of_seq (Queue.to_seq t.idle) in
        Queue.clear t.idle;
        t.total <- max 0 (t.total - List.length conns);
        Eio.Condition.broadcast t.cond;
        conns)
  in
  List.iter close_conn stale

(* Only for commands that are safe to repeat. A restart of the server or the
   network leaves closed connections in the pool, so a read that finds one
   discards the idle connections and tries once more on a new one. *)
let read_command t args =
  match acquire t with
  | Error _ as err -> err
  | Ok (origin, conn) -> (
      match (command_on t conn args, origin) with
      | Error (Connect_failed _ | Protocol Resp3.Unexpected_eof), `Reused ->
          drop_idle t;
          command t args
      | result, _ -> result)

let ping t =
  match command t [ "PING" ] with
  | Ok (Resp3.Simple_string s) | Ok (Resp3.Bulk_string s) -> Ok s
  | Ok _ -> Error (Protocol (Resp3.Protocol_error "Unexpected PING reply"))
  | Error _ as err -> err

let get t key =
  match read_command t [ "GET"; key ] with
  | Ok Resp3.Null -> Ok None
  | Ok (Resp3.Bulk_string s) | Ok (Resp3.Simple_string s) -> Ok (Some s)
  | Ok _ -> Error (Protocol (Resp3.Protocol_error "Unexpected GET reply"))
  | Error _ as err -> err

let set t ?px_ms ?(nx = false) ?(xx = false) key value =
  let args = [ "SET"; key; value ] in
  let args =
    match px_ms with
    | Some ms when ms > 0L -> args @ [ "PX"; Int64.to_string ms ]
    | _ -> args
  in
  let args = if nx then args @ [ "NX" ] else args in
  let args = if xx then args @ [ "XX" ] else args in
  match command t args with
  | Ok (Resp3.Simple_string "OK") | Ok (Resp3.Bulk_string "OK") -> Ok true
  | Ok Resp3.Null -> Ok false
  | Ok _ -> Error (Protocol (Resp3.Protocol_error "Unexpected SET reply"))
  | Error _ as err -> err

let del t keys =
  if keys = [] then Ok 0L
  else
    match command t ("DEL" :: keys) with
    | Ok (Resp3.Integer n) -> Ok n
    | Ok _ -> Error (Protocol (Resp3.Protocol_error "Unexpected DEL reply"))
    | Error _ as err -> err

let unlink t keys =
  if keys = [] then Ok 0L
  else
    match command t ("UNLINK" :: keys) with
    | Ok (Resp3.Integer n) -> Ok n
    | Ok _ -> Error (Protocol (Resp3.Protocol_error "Unexpected UNLINK reply"))
    | Error _ as err -> err

let pexpire t key ~px_ms =
  match command t [ "PEXPIRE"; key; Int64.to_string px_ms ] with
  | Ok (Resp3.Integer n) -> Ok (n = 1L)
  | Ok _ -> Error (Protocol (Resp3.Protocol_error "Unexpected PEXPIRE reply"))
  | Error _ as err -> err

let evalsha_or_eval t ~script ~keys ~args =
  let sha1 = Digestif.SHA1.(digest_string script |> to_hex) in
  let num_keys = string_of_int (List.length keys) in
  let evalsha_cmd = ("EVALSHA" :: sha1 :: num_keys :: keys) @ args in
  match command t evalsha_cmd with
  | Ok _ as ok -> ok
  | Error (Server_error { code; _ })
    when String.equal (String.uppercase_ascii code) "NOSCRIPT" ->
      let eval_cmd = ("EVAL" :: script :: num_keys :: keys) @ args in
      command t eval_cmd
  | Error _ as err -> err

let publish t ~channel ~payload =
  match command t [ "PUBLISH"; channel; payload ] with
  | Ok (Resp3.Integer n) -> Ok n
  | Ok _ -> Error (Protocol (Resp3.Protocol_error "Unexpected PUBLISH reply"))
  | Error _ as err -> err

module Subscriber = struct
  type t = {
    config : Redis_config.t;
    write_mu : Eio.Mutex.t;
    channels_mu : Eio.Mutex.t;
    channels : (string, unit) Hashtbl.t;
    conn_ref : conn option ref;
    closed : bool Atomic.t;
    stop_p : unit Eio.Promise.t;
    stop_u : unit Eio.Promise.u;
    stop_once : bool Atomic.t;
  }

  let send_on_sub t args =
    Eio.Mutex.lock t.write_mu;
    Fun.protect
      ~finally:(fun () -> Eio.Mutex.unlock t.write_mu)
      (fun () ->
        if Atomic.get t.closed then Error Pool_closed
        else
          match !(t.conn_ref) with
          | None ->
              Error (Connect_failed "Subscriber is currently reconnecting")
          | Some conn -> (
              try
                Eio.Flow.copy_string (Resp3.encode_command args) conn.flow;
                Ok ()
              with
              | Eio.Cancel.Cancelled _ as exn -> raise exn
              | exn ->
                  Error
                    (Connect_failed
                       (sanitize_error_msg t.config (Printexc.to_string exn)))))

  let close t =
    Atomic.set t.closed true;
    if Atomic.compare_and_set t.stop_once false true then
      Eio.Promise.resolve t.stop_u ();
    Eio.Mutex.use_rw ~protect:true t.write_mu (fun () ->
        match !(t.conn_ref) with
        | None -> ()
        | Some conn ->
            t.conn_ref := None;
            close_conn conn)

  let extract_message = function
    | Resp3.Push
        [
          (Resp3.Bulk_string "message" | Resp3.Simple_string "message");
          (Resp3.Bulk_string ch | Resp3.Simple_string ch);
          (Resp3.Bulk_string payload | Resp3.Simple_string payload);
        ]
    | Resp3.Array
        [
          (Resp3.Bulk_string "message" | Resp3.Simple_string "message");
          (Resp3.Bulk_string ch | Resp3.Simple_string ch);
          (Resp3.Bulk_string payload | Resp3.Simple_string payload);
        ] ->
        Some (ch, payload)
    | _ -> None

  let start ~sw ~net ~clock ?tls_upgrader ~(config : Redis_config.t) ~on_message
      ?on_reconnect () =
    let generic_net = (net :> [ `Generic ] Eio.Net.ty Eio.Resource.t) in
    match open_connection ~sw ~net:generic_net ~clock ?tls_upgrader config with
    | Error _ as err -> err
    | Ok first_conn ->
        let stop_p, stop_u = Eio.Promise.create () in
        let t =
          {
            config;
            write_mu = Eio.Mutex.create ();
            channels_mu = Eio.Mutex.create ();
            channels = Hashtbl.create 16;
            conn_ref = ref (Some first_conn);
            closed = Atomic.make false;
            stop_p;
            stop_u;
            stop_once = Atomic.make false;
          }
        in
        Eio.Switch.on_release sw (fun () -> close t);
        Eio.Fiber.fork_daemon ~sw (fun () ->
            let pong = ref false in
            (* PONG frames are not read while [on_message] runs, so a slow
               callback does not mean that the connection is dead. *)
            let busy = ref false in
            let rec heartbeat () =
              let timeout = config.command_timeout_s in
              Eio.Time.sleep clock timeout;
              pong := false;
              match
                Eio.Time.with_timeout clock timeout (fun () ->
                    match send_on_sub t [ "PING" ] with
                    | Error _ -> Ok false
                    | Ok () -> Ok true)
              with
              | Ok true ->
                  Eio.Time.sleep clock timeout;
                  if !pong || !busy then heartbeat () else `Disconnected
              | _ -> `Disconnected
            in
            let rec read_loop conn =
              if Atomic.get t.closed then `Closed
              else
                match Resp3.read_value conn.reader with
                | Ok (Resp3.Simple_string "PONG") ->
                    pong := true;
                    read_loop conn
                | Ok frame ->
                    (match extract_message frame with
                    | Some (channel, payload) ->
                        busy := true;
                        Fun.protect
                          ~finally:(fun () ->
                            busy := false;
                            pong := true)
                          (fun () ->
                            try on_message ~channel ~payload with
                            | Eio.Cancel.Cancelled _ as exn -> raise exn
                            | _ -> ())
                    | None -> ());
                    read_loop conn
                | Error _ -> `Disconnected
            in
            let rec outer_loop attempt current_conn =
              if Atomic.get t.closed then `Stop_daemon
              else
                let res =
                  try
                    if attempt > 0 then
                      Option.iter
                        (fun f ->
                          (* The connection is good even if the hook fails. *)
                          try f ~attempt with
                          | Eio.Cancel.Cancelled _ as exn -> raise exn
                          | _ -> ())
                        on_reconnect;
                    Eio.Fiber.first
                      (fun () ->
                        Eio.Promise.await t.stop_p;
                        `Closed)
                      (fun () ->
                        Eio.Fiber.first
                          (fun () -> read_loop current_conn)
                          heartbeat)
                  with
                  | Eio.Cancel.Cancelled _ as exn -> raise exn
                  | _ -> `Disconnected
                in
                match res with
                | `Closed -> `Stop_daemon
                | `Disconnected ->
                    Eio.Mutex.use_rw ~protect:true t.write_mu (fun () ->
                        (match !(t.conn_ref) with
                        | Some c when c == current_conn -> t.conn_ref := None
                        | _ -> ());
                        close_conn current_conn);
                    reconnect_loop 1
            and reconnect_loop attempt =
              if Atomic.get t.closed then `Stop_daemon
              else
                let base_delay =
                  Float.min 5.0
                    (0.05 *. Float.pow 2.0 (float_of_int (min 6 (attempt - 1))))
                in
                let jitter = 0.85 +. Random.float 0.30 in
                let step =
                  Eio.Fiber.first
                    (fun () ->
                      Eio.Promise.await t.stop_p;
                      `Closed)
                    (fun () ->
                      Eio.Time.sleep clock (base_delay *. jitter);
                      `Retry)
                in
                match step with
                | `Closed -> `Stop_daemon
                | `Retry -> (
                    let open_step =
                      Eio.Fiber.first
                        (fun () ->
                          Eio.Promise.await t.stop_p;
                          `Closed)
                        (fun () ->
                          `Opened
                            (open_connection ~sw ~net:generic_net ~clock
                               ?tls_upgrader config))
                    in
                    match open_step with
                    | `Closed -> `Stop_daemon
                    | `Opened (Error _) ->
                        if Atomic.get t.closed then `Stop_daemon
                        else reconnect_loop (attempt + 1)
                    | `Opened (Ok new_conn) ->
                        let installed =
                          Eio.Mutex.use_rw ~protect:true t.write_mu (fun () ->
                              if Atomic.get t.closed then false
                              else (
                                t.conn_ref := Some new_conn;
                                true))
                        in
                        if not installed then (
                          close_conn new_conn;
                          `Stop_daemon)
                        else
                          let active =
                            Eio.Mutex.use_rw ~protect:true t.channels_mu
                              (fun () ->
                                Hashtbl.fold
                                  (fun ch () acc -> ch :: acc)
                                  t.channels [])
                          in
                          let resub_ok =
                            List.for_all
                              (fun ch ->
                                match send_on_sub t [ "SUBSCRIBE"; ch ] with
                                | Ok () -> true
                                | Error _ -> false)
                              active
                          in
                          if not resub_ok then (
                            Eio.Mutex.use_rw ~protect:true t.write_mu (fun () ->
                                match !(t.conn_ref) with
                                | Some c when c == new_conn ->
                                    t.conn_ref := None
                                | _ -> ());
                            close_conn new_conn;
                            if Atomic.get t.closed then `Stop_daemon
                            else reconnect_loop (attempt + 1))
                          else if Atomic.get t.closed then (
                            Eio.Mutex.use_rw ~protect:true t.write_mu (fun () ->
                                match !(t.conn_ref) with
                                | Some c when c == new_conn ->
                                    t.conn_ref := None
                                | _ -> ());
                            close_conn new_conn;
                            `Stop_daemon)
                          else outer_loop attempt new_conn)
            in
            outer_loop 0 first_conn);
        Ok t

  let subscribe t channel =
    Eio.Mutex.use_rw ~protect:true t.channels_mu (fun () ->
        Hashtbl.replace t.channels channel ());
    send_on_sub t [ "SUBSCRIBE"; channel ]

  let unsubscribe t channel =
    Eio.Mutex.use_rw ~protect:true t.channels_mu (fun () ->
        Hashtbl.remove t.channels channel);
    send_on_sub t [ "UNSUBSCRIBE"; channel ]
end
