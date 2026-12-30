type parsed_opts = {
  database_url : string option;
  queues : string list;
  concurrency : int;
  once : bool;
  max_jobs : int option;
  poll_interval_ms : int option;
  lease_s : float option;
  drain_timeout_s : float option;
  worker_id : string option;
  no_listen : bool;
  ready_file : string option;
  json : bool;
}

let parse_queues_csv raw =
  let parts =
    String.split_on_char ',' raw
    |> List.map String.trim
    |> List.filter (fun s -> String.length s > 0)
  in
  if parts = [] then Error "--queues must specify at least one queue name."
  else
    let seen = Hashtbl.create (List.length parts) in
    let deduped =
      List.filter
        (fun q ->
          if Hashtbl.mem seen q then false
          else (
            Hashtbl.add seen q ();
            true))
        parts
    in
    try
      List.iter Camavel_db.Jobs.validate_queue_name deduped;
      Ok deduped
    with Invalid_argument msg -> Error msg

let argv_has_json argv =
  let len = Array.length argv in
  let rec loop i =
    if i >= len then false
    else if String.equal argv.(i) "--json" then true
    else loop (i + 1)
  in
  loop 1

let parse_argv argv =
  let database_url = ref None in
  let queues = ref [ "default"; "mail" ] in
  let concurrency = ref 4 in
  let once = ref false in
  let max_jobs = ref None in
  let poll_interval_ms = ref None in
  let lease_s = ref None in
  let drain_timeout_s = ref None in
  let worker_id = ref None in
  let no_listen = ref false in
  let ready_file = ref None in
  let json = ref false in
  let len = Array.length argv in
  let start =
    if len >= 2 && String.equal argv.(1) "--camavel-queue-work" then 2 else 1
  in
  let rec loop i =
    if i >= len then
      Ok
        {
          database_url = !database_url;
          queues = !queues;
          concurrency = !concurrency;
          once = !once;
          max_jobs = !max_jobs;
          poll_interval_ms = !poll_interval_ms;
          lease_s = !lease_s;
          drain_timeout_s = !drain_timeout_s;
          worker_id = !worker_id;
          no_listen = !no_listen;
          ready_file = !ready_file;
          json = !json;
        }
    else
      let need_value flag =
        if i + 1 >= len then
          Error (Printf.sprintf "Option %s requires a value." flag)
        else Ok argv.(i + 1)
      in
      match argv.(i) with
      | "--database-url" -> (
          match need_value "--database-url" with
          | Error _ as e -> e
          | Ok v ->
              database_url := Some (String.trim v);
              loop (i + 2))
      | "--queues" | "--queue" -> (
          match need_value "--queues" with
          | Error _ as e -> e
          | Ok v -> (
              match parse_queues_csv v with
              | Error _ as e -> e
              | Ok qs ->
                  queues := qs;
                  loop (i + 2)))
      | "--concurrency" -> (
          match need_value "--concurrency" with
          | Error _ as e -> e
          | Ok v -> (
              match int_of_string_opt (String.trim v) with
              | Some n when n >= 1 ->
                  concurrency := n;
                  loop (i + 2)
              | _ -> Error "--concurrency must be an integer >= 1."))
      | "--once" ->
          once := true;
          loop (i + 1)
      | "--max-jobs" -> (
          match need_value "--max-jobs" with
          | Error _ as e -> e
          | Ok v -> (
              match int_of_string_opt (String.trim v) with
              | Some n when n >= 1 ->
                  max_jobs := Some n;
                  loop (i + 2)
              | _ -> Error "--max-jobs must be an integer >= 1."))
      | "--poll-interval-ms" -> (
          match need_value "--poll-interval-ms" with
          | Error _ as e -> e
          | Ok v -> (
              match int_of_string_opt (String.trim v) with
              | Some n when n >= 10 ->
                  poll_interval_ms := Some n;
                  loop (i + 2)
              | _ -> Error "--poll-interval-ms must be an integer >= 10."))
      | "--lease-s" | "--lease-seconds" -> (
          match need_value "--lease-s" with
          | Error _ as e -> e
          | Ok v -> (
              match float_of_string_opt (String.trim v) with
              | Some f when Float.is_finite f && f > 0.0 ->
                  lease_s := Some f;
                  loop (i + 2)
              | _ -> Error "--lease-s must be a positive finite number."))
      | "--drain-timeout-s" | "--drain-timeout" -> (
          match need_value "--drain-timeout-s" with
          | Error _ as e -> e
          | Ok v -> (
              match float_of_string_opt (String.trim v) with
              | Some f when Float.is_finite f && f > 0.0 ->
                  drain_timeout_s := Some f;
                  loop (i + 2)
              | _ -> Error "--drain-timeout-s must be a positive finite number."
              ))
      | "--worker-id" -> (
          match need_value "--worker-id" with
          | Error _ as e -> e
          | Ok v ->
              let trimmed = String.trim v in
              if String.length trimmed = 0 then
                Error "--worker-id must not be empty."
              else (
                worker_id := Some trimmed;
                loop (i + 2)))
      | "--no-listen" ->
          no_listen := true;
          loop (i + 1)
      | "--ready-file" -> (
          match need_value "--ready-file" with
          | Error _ as e -> e
          | Ok v ->
              let trimmed = String.trim v in
              if String.length trimmed = 0 then
                Error "--ready-file must not be empty."
              else (
                ready_file := Some trimmed;
                loop (i + 2)))
      | "--json" ->
          json := true;
          loop (i + 1)
      | other -> Error (Printf.sprintf "Unknown queue:work option: %s" other)
  in
  loop start

let default_dotenv_path () =
  match Sys.getenv_opt "CAMAVEL_DOTENV_PATH" with
  | Some p when String.length (String.trim p) > 0 -> Some (String.trim p)
  | _ ->
      if Sys.file_exists ".env" then Some ".env"
      else if Sys.file_exists "starter/.env" then Some "starter/.env"
      else None

let write_ready_file path =
  let tmp = Printf.sprintf "%s.tmp.%d" path (Unix.getpid ()) in
  let oc = open_out_bin tmp in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      output_string oc (Printf.sprintf "%d\n" (Unix.getpid ()));
      flush oc);
  Unix.rename tmp path

let emit_json_envelope ~ok ~data ~errors =
  let doc =
    `Assoc
      [
        ("schemaVersion", `Int 1);
        ("ok", `Bool ok);
        ("command", `String "queue:work");
        ("data", data);
        ("errors", `List errors);
      ]
  in
  print_endline (Yojson.Safe.to_string doc);
  flush stdout

let error_item ~code ~message ?details () =
  let base = [ ("code", `String code); ("message", `String message) ] in
  let fields =
    match details with None -> base | Some d -> base @ [ ("details", d) ]
  in
  `Assoc fields

let emit_error ~json ~code ~message ?details () =
  if json then
    emit_json_envelope ~ok:false ~data:`Null
      ~errors:[ error_item ~code ~message ?details () ]
  else (
    prerr_endline message;
    flush stderr)

let format_human_summary (s : Camavel_db.Worker.summary) =
  Printf.sprintf
    "queue:work (%s, worker=%s, stop=%s, drained=%b): claimed=%d succeeded=%d \
     retried=%d failed=%d poison=%d renewals=%d released=%d"
    (Camavel_db.Dialect.to_string s.dialect)
    s.worker_id
    (Camavel_db.Worker.stop_reason_to_string s.stop_reason)
    s.drained_cleanly s.claimed s.succeeded s.retried s.failed_archived
    s.poison_archived s.lease_renewals s.released_on_shutdown

let run_from_argv ~argv ~build_registry ?around_handler ?on_job_event ?make_mail
    () =
  let json_requested = argv_has_json argv in
  match parse_argv argv with
  | Error msg ->
      emit_error ~json:json_requested ~code:"usage_error" ~message:msg ();
      2
  | Ok opts -> (
      let dotenv_path = default_dotenv_path () in
      let env key =
        if String.equal key "DATABASE_URL" then
          match opts.database_url with
          | Some u -> Some u
          | None -> Sys.getenv_opt key
        else Sys.getenv_opt key
      in
      match Config.load ?dotenv_path ~env () with
      | Error issues ->
          let msg = Config.Boot_error.to_human_string issues in
          emit_error ~json:opts.json ~code:"invalid_configuration" ~message:msg
            ~details:(Config.Boot_error.to_yojson issues)
            ();
          3
      | Ok raw_cfg -> (
          let cfg =
            {
              raw_cfg with
              db_pool_max_size =
                Int.max raw_cfg.db_pool_max_size (opts.concurrency + 2);
            }
          in
          let drain_timeout_s =
            Option.value opts.drain_timeout_s ~default:cfg.shutdown_drain_s
          in
          try
            let summary =
              Eio_main.run @@ fun stdenv ->
              Eio.Switch.run @@ fun sw ->
              let clock =
                (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t)
              in
              Shutdown.with_graceful_shutdown ~sw ~clock ~handle_signals:true
                ~drain_timeout_s (fun shutdown ->
                  let mail =
                    Env.build_mail ?make_mail ~net:stdenv#net ~clock cfg
                  in
                  Env.with_live ~sw ~stdenv ~config:cfg ~shutdown ?mail
                    (fun app_env ->
                      Fun.protect
                        ~finally:(fun () ->
                          Eio.Cancel.protect (fun () ->
                              Camavel_db.Pool.drain app_env.db
                                ~timeout_s:(Float.min 3.0 drain_timeout_s)))
                        (fun () ->
                          let registry = build_registry app_env in
                          let dialect = Camavel_db.Pool.dialect app_env.db in
                          let poll_interval_s =
                            Option.map
                              (fun ms -> float_of_int ms /. 1000.0)
                              opts.poll_interval_ms
                          in
                          let enable_pg_listen =
                            if opts.no_listen then false
                            else dialect = Camavel_db.Dialect.Postgres
                          in
                          let listen_uri =
                            Camavel_db.Database_url.expose_uri_for_driver
                              cfg.database_url
                          in
                          let on_ready =
                            Option.map
                              (fun path () -> write_ready_file path)
                              opts.ready_file
                          in
                          let eff_around_handler =
                            match around_handler with
                            | None ->
                                Telemetry.worker_around_handler
                                  app_env.telemetry
                            | Some user_wrap ->
                                fun record run ->
                                  Telemetry.worker_around_handler
                                    app_env.telemetry record (fun () ->
                                      user_wrap record run)
                          in
                          let eff_on_job_event ev =
                            Telemetry.worker_on_job_event app_env.telemetry ev;
                            Option.iter (fun cb -> cb ev) on_job_event
                          in
                          let worker_cfg =
                            Camavel_db.Worker.default_config
                              ?worker_id:opts.worker_id ~queues:opts.queues
                              ~concurrency:opts.concurrency ~once:opts.once
                              ?max_jobs:opts.max_jobs ?poll_interval_s
                              ?default_lease_s:opts.lease_s ~drain_timeout_s
                              ~enable_pg_listen ~listen_uri
                              ~around_handler:eff_around_handler
                              ~on_job_event:eff_on_job_event ?on_ready dialect
                          in
                          let raw_summary =
                            Camavel_db.Worker.run ~sw ~clock
                              ~stop:(Shutdown.stop_promise shutdown)
                              ~pool:app_env.db ~registry ~config:worker_cfg ()
                          in
                          match
                            (Shutdown.reason shutdown, raw_summary.stop_reason)
                          with
                          | Shutdown.Signal _, Camavel_db.Worker.Stop_requested
                            ->
                              {
                                raw_summary with
                                stop_reason = Camavel_db.Worker.Shutdown_signal;
                              }
                          | _ -> raw_summary)))
            in
            if opts.json then
              emit_json_envelope ~ok:true
                ~data:(Camavel_db.Worker.summary_to_yojson summary)
                ~errors:[]
            else (
              print_endline (format_human_summary summary);
              flush stdout);
            0
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | Env.Mail_transport_required msg ->
              emit_error ~json:opts.json ~code:"mail_transport_required"
                ~message:msg ();
              3
          | Invalid_argument msg ->
              emit_error ~json:opts.json ~code:"usage_error" ~message:msg ();
              2
          | exn ->
              let msg = Printexc.to_string exn in
              emit_error ~json:opts.json ~code:"runtime_io_error" ~message:msg
                ();
              4))
