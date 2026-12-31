type stats = {
  connected : bool;
  listen_wakeups : int;
  reconnects : int;
  last_error : string option;
}

type config = {
  uri : Uri.t;
  channel : string;
  queues : string list;
  application_name : string;
  reconnect_base_s : float;
  reconnect_max_s : float;
  health_poll_s : float;
}

let validate_channel channel =
  let len = String.length channel in
  if len = 0 || len > 63 then
    invalid_arg
      (Printf.sprintf
         "Camavel_db.Pg_listener: invalid channel %S (must match \
          ^[A-Za-z_][A-Za-z0-9_]{0,62}$)"
         channel);
  let is_start = function
    | 'A' .. 'Z' | 'a' .. 'z' | '_' -> true
    | _ -> false
  in
  let is_rest = function
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true
    | _ -> false
  in
  if not (is_start channel.[0]) then
    invalid_arg
      (Printf.sprintf
         "Camavel_db.Pg_listener: invalid channel %S (must match \
          ^[A-Za-z_][A-Za-z0-9_]{0,62}$)"
         channel);
  for i = 1 to len - 1 do
    if not (is_rest channel.[i]) then
      invalid_arg
        (Printf.sprintf
           "Camavel_db.Pg_listener: invalid channel %S (must match \
            ^[A-Za-z_][A-Za-z0-9_]{0,62}$)"
           channel)
  done

let truncate_app_name s =
  let trimmed = String.trim s in
  if String.length trimmed = 0 then "camavel_worker_listener"
  else if String.length trimmed > 63 then String.sub trimmed 0 63
  else trimmed

let default_config ?(channel = "camavel_jobs") ?(queues = [])
    ?(application_name = "camavel_worker_listener") uri =
  validate_channel channel;
  {
    uri;
    channel;
    queues;
    application_name = truncate_app_name application_name;
    reconnect_base_s = 0.1;
    reconnect_max_s = 5.0;
    health_poll_s = 5.0;
  }

let effective_conninfo (cfg : config) =
  let app_name = truncate_app_name cfg.application_name in
  let uri =
    Uri.remove_query_param cfg.uri "application_name" |> fun u ->
    Uri.add_query_param' u ("application_name", app_name)
  in
  let uri =
    List.fold_left
      (fun uri (key, value) ->
        match Uri.get_query_param uri key with
        | Some _ -> uri
        | None -> Uri.add_query_param' uri (key, value))
      uri
      [
        ("connect_timeout", "5");
        ("keepalives_idle", "30");
        ("keepalives_interval", "10");
        ("keepalives_count", "3");
      ]
  in
  Pool.Admin.pg_conninfo_of_uri uri

let matches_queue queues payload =
  queues = [] || String.length payload = 0 || List.mem payload queues

let drain_notifies ~(conn : Postgresql.connection) ~queues =
  let rec loop matched =
    match conn#notifies with
    | None -> matched
    | Some (n : Postgresql.Notification.t) ->
        let next =
          if matches_queue queues n.extra then matched + 1 else matched
        in
        loop next
  in
  loop 0

let jittered_delay ~base_s ~max_s ~attempt =
  let base = if Float.is_finite base_s then Float.max 0.01 base_s else 0.1 in
  let cap = if Float.is_finite max_s then Float.max base max_s else 5.0 in
  let exp = min 20 (max 0 (attempt - 1)) in
  let raw = Float.min cap (base *. Float.pow 2.0 (float_of_int exp)) in
  let half = 0.5 *. raw in
  if half <= 0.0 then 0.0 else half +. Random.float half

let run ~clock ~stop ~on_wakeup ~on_ready ~(config : config) =
  validate_channel config.channel;
  let connected = Atomic.make false in
  let listen_wakeups = Atomic.make 0 in
  let reconnects = Atomic.make 0 in
  let last_error : string option Atomic.t = Atomic.make None in
  let ready_fired = Atomic.make false in
  let ever_connected = Atomic.make false in
  let snapshot () =
    {
      connected = Atomic.get connected;
      listen_wakeups = Atomic.get listen_wakeups;
      reconnects = Atomic.get reconnects;
      last_error = Atomic.get last_error;
    }
  in
  let fire_ready_once () =
    if Atomic.compare_and_set ready_fired false true then on_ready ()
  in
  let health_poll_s =
    if Float.is_finite config.health_poll_s && config.health_poll_s > 0.0 then
      config.health_poll_s
    else 5.0
  in
  let wait_for_readable_or_stop fd =
    Eio.Fiber.first
      (fun () ->
        Eio.Promise.await stop;
        `Stop)
      (fun () ->
        match
          Eio.Time.with_timeout clock health_poll_s (fun () ->
              Eio_unix.await_readable fd;
              Ok ())
        with
        | Ok () -> `Readable
        | Error `Timeout -> `Health_tick)
  in
  let sleep_or_stop delay_s =
    Eio.Fiber.first
      (fun () ->
        Eio.Promise.await stop;
        `Stop)
      (fun () ->
        Eio.Time.sleep clock delay_s;
        `Retry)
  in
  let run_session () =
    let conninfo = effective_conninfo config in
    let conn =
      Eio_unix.run_in_systhread (fun () ->
          new Postgresql.connection ~conninfo ())
    in
    Fun.protect
      ~finally:(fun () ->
        Eio.Cancel.protect (fun () ->
            Atomic.set connected false;
            try Eio_unix.run_in_systhread (fun () -> conn#finish) with _ -> ()))
      (fun () ->
        if conn#status <> Postgresql.Ok then
          failwith
            ("PostgreSQL listener connect failed: "
            ^ String.trim conn#error_message);
        let listen_res =
          Eio_unix.run_in_systhread (fun () ->
              conn#exec ("LISTEN " ^ config.channel))
        in
        if listen_res#status <> Postgresql.Command_ok then
          failwith ("PostgreSQL LISTEN failed: " ^ String.trim listen_res#error);
        let was_connected = Atomic.exchange ever_connected true in
        Atomic.set connected true;
        Atomic.set last_error None;
        if was_connected then Atomic.incr reconnects;
        fire_ready_once ();
        (* Initial and post-reconnect sweep to pick up any jobs committed
           before LISTEN or while disconnected. *)
        on_wakeup ();
        let fd = conn#socket_descr in
        let rec session_loop () =
          if Eio.Promise.is_resolved stop then ()
          else
            match wait_for_readable_or_stop fd with
            | `Stop -> ()
            | `Readable ->
                Eio_unix.run_in_systhread (fun () -> conn#consume_input);
                let matched = drain_notifies ~conn ~queues:config.queues in
                if conn#status <> Postgresql.Ok then
                  failwith "PostgreSQL listener connection status became Bad";
                if matched > 0 then (
                  ignore (Atomic.fetch_and_add listen_wakeups matched);
                  on_wakeup ();
                  session_loop ())
                else
                  (* Socket became readable without yielding a notification:
                     either an unrelated queue payload arrived, or PostgreSQL
                     sent a FATAL/EOF (e.g. pg_terminate_backend). Probe via a
                     lightweight SELECT 1 to force immediate EOF detection,
                     draining any notifications buffered during the probe. *)
                  let ping =
                    Eio_unix.run_in_systhread (fun () -> conn#exec "SELECT 1")
                  in
                  if
                    conn#status <> Postgresql.Ok
                    || ping#status <> Postgresql.Tuples_ok
                  then
                    failwith
                      ("PostgreSQL listener probe failed: "
                     ^ String.trim ping#error);
                  let after_ping = drain_notifies ~conn ~queues:config.queues in
                  if after_ping > 0 then (
                    ignore (Atomic.fetch_and_add listen_wakeups after_ping);
                    on_wakeup ());
                  session_loop ()
            | `Health_tick ->
                Eio_unix.run_in_systhread (fun () -> conn#consume_input);
                let matched = drain_notifies ~conn ~queues:config.queues in
                if matched > 0 then (
                  ignore (Atomic.fetch_and_add listen_wakeups matched);
                  on_wakeup ());
                let ping =
                  Eio_unix.run_in_systhread (fun () -> conn#exec "SELECT 1")
                in
                if
                  conn#status <> Postgresql.Ok
                  || ping#status <> Postgresql.Tuples_ok
                then
                  failwith
                    ("PostgreSQL listener health check failed: "
                   ^ String.trim ping#error);
                let after_ping = drain_notifies ~conn ~queues:config.queues in
                if after_ping > 0 then (
                  ignore (Atomic.fetch_and_add listen_wakeups after_ping);
                  on_wakeup ());
                session_loop ()
        in
        session_loop ())
  in
  let loop () =
    let rec outer attempt =
      if Eio.Promise.is_resolved stop then ()
      else
        let failed_err =
          try
            run_session ();
            None
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | Postgresql.Error err -> Some (Postgresql.string_of_error err)
          | exn -> Some (Printexc.to_string exn)
        in
        match failed_err with
        | None -> ()
        | Some msg -> (
            Atomic.set connected false;
            Atomic.set last_error (Some msg);
            if Eio.Promise.is_resolved stop then ()
            else
              let delay_s =
                jittered_delay ~base_s:config.reconnect_base_s
                  ~max_s:config.reconnect_max_s ~attempt
              in
              match sleep_or_stop delay_s with
              | `Stop -> ()
              | `Retry -> outer (attempt + 1))
    in
    outer 1
  in
  (snapshot, loop)
