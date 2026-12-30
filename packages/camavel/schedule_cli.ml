let default_dotenv_path () =
  match Sys.getenv_opt "CAMAVEL_DOTENV_PATH" with
  | Some p when String.length (String.trim p) > 0 -> Some (String.trim p)
  | _ ->
      if Sys.file_exists ".env" then Some ".env"
      else if Sys.file_exists "starter/.env" then Some "starter/.env"
      else None

let parse_rfc3339 raw =
  match Ptime.of_rfc3339 raw with
  | Ok (pt, _, _) -> Ok pt
  | Error _ ->
      Error
        (Printf.sprintf
           "Invalid ISO-8601 timestamp %S (expected RFC 3339 such as \
            2026-12-06T12:00:00Z)"
           raw)

let emit_json_ok ~command ~data =
  let envelope =
    `Assoc
      [
        ("schemaVersion", `Int 1);
        ("ok", `Bool true);
        ("command", `String command);
        ("data", data);
        ("errors", `List []);
      ]
  in
  print_endline (Yojson.Safe.to_string envelope);
  flush stdout

let emit_json_error ~command ~code ~message =
  let envelope =
    `Assoc
      [
        ("schemaVersion", `Int 1);
        ("ok", `Bool false);
        ("command", `String command);
        ("data", `Null);
        ( "errors",
          `List
            [
              `Assoc
                [
                  ("code", `String code);
                  ("message", `String message);
                  ("details", `Null);
                ];
            ] );
      ]
  in
  print_endline (Yojson.Safe.to_string envelope);
  flush stdout

let load_config_with_override ?database_url () =
  let dotenv_path = default_dotenv_path () in
  let env_lookup k =
    match (k, database_url) with
    | "DATABASE_URL", Some url -> Some url
    | _ -> Sys.getenv_opt k
  in
  match Config.load ?dotenv_path ~env:env_lookup () with
  | Ok cfg -> Ok cfg
  | Error issues -> (
      match database_url with
      | Some db_url -> (
          match Camavel_db.Database_url.parse db_url with
          | Error err -> Error (Camavel_db.Database_url.error_to_string err)
          | Ok _ -> (
              try Ok (Config.make_test ~database_url:db_url ())
              with Invalid_argument msg -> Error msg))
      | None -> Error (Config.Boot_error.to_human_string issues))

let default_timezone_from_env () =
  match Sys.getenv_opt "SCHEDULE_TIMEZONE" with
  | Some raw when String.length (String.trim raw) > 0 ->
      Schedule.Timezone.of_string raw
  | _ -> (
      match Config.load ?dotenv_path:(default_dotenv_path ()) () with
      | Ok cfg -> Ok cfg.schedule_timezone
      | Error _ -> Ok Schedule.Timezone.utc)

let write_ready_file path =
  let tmp = path ^ ".tmp" in
  let oc = open_out_bin tmp in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc "ready\n");
  Sys.rename tmp path

let run_list_from_argv ~argv ~build_registry () =
  let now_raw = ref None in
  let len = Array.length argv in
  let i = ref 2 in
  while !i < len do
    match argv.(!i) with
    | "--now" when !i + 1 < len ->
        now_raw := Some argv.(!i + 1);
        i := !i + 2
    | _ -> incr i
  done;
  let now_res =
    match !now_raw with
    | None -> Ok (Ptime_clock.now ())
    | Some raw -> parse_rfc3339 raw
  in
  match (now_res, default_timezone_from_env ()) with
  | Error msg, _ ->
      emit_json_error ~command:"schedule:list" ~code:"usage_error" ~message:msg;
      2
  | _, Error msg ->
      emit_json_error ~command:"schedule:list" ~code:"config_error" ~message:msg;
      3
  | Ok now, Ok default_tz ->
      let registry = build_registry () in
      let tasks = Schedule.describe_tasks registry ~default_tz ~now in
      let data =
        `Assoc
          [
            ( "evaluatedAt",
              `String (Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 now) );
            ("defaultTimezone", `String (Schedule.Timezone.name default_tz));
            ("taskCount", `Int (List.length tasks));
            ("tasks", `List tasks);
          ]
      in
      emit_json_ok ~command:"schedule:list" ~data;
      0

let run_tick_from_argv ~argv ~build_registry ?make_mail () =
  let now_raw = ref None in
  let max_concurrency = ref 8 in
  let database_url = ref None in
  let parse_err = ref None in
  let len = Array.length argv in
  let i = ref 2 in
  while !i < len && Option.is_none !parse_err do
    match argv.(!i) with
    | "--now" when !i + 1 < len ->
        now_raw := Some argv.(!i + 1);
        i := !i + 2
    | "--max-concurrency" when !i + 1 < len -> (
        match int_of_string_opt (String.trim argv.(!i + 1)) with
        | Some n when n >= 1 ->
            max_concurrency := n;
            i := !i + 2
        | _ -> parse_err := Some "--max-concurrency must be an integer >= 1.")
    | "--database-url" when !i + 1 < len ->
        database_url := Some (String.trim argv.(!i + 1));
        i := !i + 2
    | "--json" -> incr i
    | _ -> incr i
  done;
  match !parse_err with
  | Some msg ->
      emit_json_error ~command:"schedule:run" ~code:"usage_error" ~message:msg;
      2
  | None -> (
      let now_res =
        match !now_raw with
        | None -> Ok None
        | Some raw -> Result.map Option.some (parse_rfc3339 raw)
      in
      match now_res with
      | Error msg ->
          emit_json_error ~command:"schedule:run" ~code:"usage_error"
            ~message:msg;
          2
      | Ok now -> (
          match load_config_with_override ?database_url:!database_url () with
          | Error msg ->
              emit_json_error ~command:"schedule:run" ~code:"config_error"
                ~message:msg;
              3
          | Ok cfg -> (
              try
                let report =
                  Eio_main.run @@ fun stdenv ->
                  Eio.Switch.run @@ fun sw ->
                  let mail =
                    Env.build_mail ?make_mail ~net:stdenv#net
                      ~clock:stdenv#clock cfg
                  in
                  Env.with_live ~sw ~stdenv ~config:cfg ?mail (fun env ->
                      Fun.protect
                        ~finally:(fun () ->
                          Camavel_db.Pool.drain env.db ~timeout_s:3.0)
                        (fun () ->
                          let registry = build_registry () in
                          Schedule.run_due env registry ?now
                            ~max_concurrency:!max_concurrency ()))
                in
                let data = Schedule.tick_report_to_yojson report in
                if report.failed_count = 0 then (
                  emit_json_ok ~command:"schedule:run" ~data;
                  0)
                else
                  let err_envelope =
                    `Assoc
                      [
                        ("schemaVersion", `Int 1);
                        ("ok", `Bool false);
                        ("command", `String "schedule:run");
                        ("data", data);
                        ( "errors",
                          `List
                            [
                              `Assoc
                                [
                                  ("code", `String "scheduled_task_failed");
                                  ( "message",
                                    `String
                                      (Printf.sprintf
                                         "%d scheduled task(s) failed"
                                         report.failed_count) );
                                  ("details", `Null);
                                ];
                            ] );
                      ]
                  in
                  print_endline (Yojson.Safe.to_string err_envelope);
                  flush stdout;
                  1
              with
              | Eio.Cancel.Cancelled _ as exn -> raise exn
              | Env.Mail_transport_required message ->
                  emit_json_error ~command:"schedule:run"
                    ~code:"mail_transport_required" ~message;
                  3
              | exn ->
                  emit_json_error ~command:"schedule:run"
                    ~code:"runtime_io_error" ~message:(Printexc.to_string exn);
                  4)))

let run_work_from_argv ~argv ~build_registry ?make_mail () =
  let poll_interval_ms = ref 1000 in
  let drain_timeout_s = ref 30.0 in
  let max_concurrency = ref 8 in
  let database_url = ref None in
  let ready_file = ref None in
  let json = ref false in
  let parse_err = ref None in
  let len = Array.length argv in
  let i = ref 2 in
  while !i < len && Option.is_none !parse_err do
    match argv.(!i) with
    | "--poll-interval-ms" when !i + 1 < len -> (
        match int_of_string_opt (String.trim argv.(!i + 1)) with
        | Some n when n >= 10 ->
            poll_interval_ms := n;
            i := !i + 2
        | _ -> parse_err := Some "--poll-interval-ms must be an integer >= 10.")
    | ("--drain-timeout" | "--drain-timeout-s") when !i + 1 < len -> (
        match float_of_string_opt (String.trim argv.(!i + 1)) with
        | Some f when Float.is_finite f && f > 0.0 ->
            drain_timeout_s := f;
            i := !i + 2
        | _ ->
            parse_err :=
              Some "--drain-timeout must be a positive finite number.")
    | "--max-concurrency" when !i + 1 < len -> (
        match int_of_string_opt (String.trim argv.(!i + 1)) with
        | Some n when n >= 1 ->
            max_concurrency := n;
            i := !i + 2
        | _ -> parse_err := Some "--max-concurrency must be an integer >= 1.")
    | "--database-url" when !i + 1 < len ->
        database_url := Some (String.trim argv.(!i + 1));
        i := !i + 2
    | "--ready-file" when !i + 1 < len ->
        ready_file := Some (String.trim argv.(!i + 1));
        i := !i + 2
    | "--json" ->
        json := true;
        incr i
    | _ -> incr i
  done;
  match !parse_err with
  | Some msg ->
      if !json then
        emit_json_error ~command:"schedule:work" ~code:"usage_error"
          ~message:msg
      else (
        prerr_endline msg;
        flush stderr);
      2
  | None -> (
      match load_config_with_override ?database_url:!database_url () with
      | Error msg ->
          if !json then
            emit_json_error ~command:"schedule:work" ~code:"config_error"
              ~message:msg
          else (
            prerr_endline msg;
            flush stderr);
          3
      | Ok cfg -> (
          try
            let ticks_run = ref 0 in
            let executed_total = ref 0 in
            let enqueued_total = ref 0 in
            let failed_total = ref 0 in
            let owner_id = Schedule.generate_owner_id () in
            let reason_label = ref "stopped" in
            Eio_main.run @@ fun stdenv ->
            Eio.Switch.run @@ fun sw ->
            let clock = Eio.Stdenv.clock stdenv in
            Shutdown.with_graceful_shutdown ~sw ~clock ~handle_signals:true
              ~drain_timeout_s:!drain_timeout_s (fun shutdown ->
                let mail =
                  Env.build_mail ?make_mail ~net:stdenv#net ~clock cfg
                in
                Env.with_live ~sw ~stdenv ~config:cfg ?mail (fun env ->
                    Fun.protect
                      ~finally:(fun () ->
                        Camavel_db.Pool.drain env.db ~timeout_s:3.0)
                      (fun () ->
                        let registry = build_registry () in
                        Option.iter write_ready_file !ready_file;
                        Schedule.work ~sw ~shutdown ~owner_id
                          ~poll_interval_s:
                            (float_of_int !poll_interval_ms /. 1000.0)
                          ~max_concurrency:!max_concurrency
                          ~on_tick:(fun (r : Schedule.tick_report) ->
                            incr ticks_run;
                            executed_total := !executed_total + r.executed_count;
                            enqueued_total := !enqueued_total + r.enqueued_count;
                            failed_total := !failed_total + r.failed_count)
                          env registry));
                reason_label :=
                  match Shutdown.reason shutdown with
                  | Shutdown.Signal s -> Printf.sprintf "signal_%d" s
                  | Shutdown.Manual -> "manual"
                  | Shutdown.Running -> "stopped");
            let data =
              `Assoc
                [
                  ("ownerId", `String owner_id);
                  ("ticksRun", `Int !ticks_run);
                  ("executedCount", `Int !executed_total);
                  ("enqueuedCount", `Int !enqueued_total);
                  ("failedCount", `Int !failed_total);
                  ("shutdownReason", `String !reason_label);
                ]
            in
            if !json then emit_json_ok ~command:"schedule:work" ~data
            else
              Printf.printf
                "schedule:work (owner=%s, ticks=%d, executed=%d, enqueued=%d, \
                 failed=%d, stop=%s)\n\
                 %!"
                owner_id !ticks_run !executed_total !enqueued_total
                !failed_total !reason_label;
            0
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | Env.Mail_transport_required message ->
              if !json then
                emit_json_error ~command:"schedule:work"
                  ~code:"mail_transport_required" ~message
              else (
                prerr_endline message;
                flush stderr);
              3
          | exn ->
              let msg = Printexc.to_string exn in
              if !json then
                emit_json_error ~command:"schedule:work"
                  ~code:"runtime_io_error" ~message:msg
              else (
                prerr_endline msg;
                flush stderr);
              4))
