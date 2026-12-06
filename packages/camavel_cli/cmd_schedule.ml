let list_command_name = "schedule:list"
let run_command_name = "schedule:run"
let work_command_name = "schedule:work"

let make_error ~command ~code ~err_code ~message ?data ?details () =
  let err = { Cli_json.code = err_code; message; details } in
  let envelope = Cli_json.error_envelope ~command ?data ~errors:[ err ] () in
  (code, envelope, [ message ])

let parse_rfc3339 raw =
  match Ptime.of_rfc3339 raw with
  | Ok (pt, _, _) -> Ok pt
  | Error _ ->
      Error
        (Printf.sprintf
           "Invalid ISO-8601 timestamp %S (expected RFC 3339 such as \
            2026-12-06T12:00:00Z)"
           raw)

let format_list_human ~default_tz tasks_json =
  let header =
    Printf.sprintf "Scheduled tasks (%d, default timezone: %s):"
      (List.length tasks_json)
      (Camavel.Schedule.Timezone.name default_tz)
  in
  let open Yojson.Safe.Util in
  let rows =
    List.map
      (fun item ->
        let name = member "name" item |> to_string in
        let cron = member "cron" item |> to_string in
        let tz = member "timezone" item |> to_string in
        let next_due =
          match member "nextDueAt" item with `String s -> s | _ -> "none"
        in
        Printf.sprintf "  %-36s  %-15s  %-16s  next=%s" name cron tz next_due)
      tasks_json
  in
  header :: rows

let format_tick_human (report : Camavel.Schedule.tick_report) =
  let header =
    Printf.sprintf
      "schedule:run slot=%s due=%d executed=%d enqueued=%d overlapping=%d \
       failed=%d"
      (Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 report.slot_utc)
      report.due_count report.executed_count report.enqueued_count
      report.skipped_overlapping_count report.failed_count
  in
  let rows =
    List.map
      (fun (o : Camavel.Schedule.task_outcome) ->
        let st =
          match o.status with
          | Executed -> "executed"
          | Enqueued id -> Printf.sprintf "enqueued(%Ld)" id
          | Skipped_not_due -> "skipped_not_due"
          | Skipped_overlapping -> "skipped_overlapping"
          | Failed msg -> "failed: " ^ msg
          | Timed_out secs -> Printf.sprintf "timed_out(%.2fs)" secs
        in
        Printf.sprintf "  %-36s  %s (%.2fms)" o.task_name st o.duration_ms)
      report.outcomes
  in
  header :: rows

let run_list_in_process ~registry ~default_tz ?now_raw () =
  let now_res =
    match now_raw with
    | None -> Ok (Ptime_clock.now ())
    | Some raw -> parse_rfc3339 raw
  in
  match now_res with
  | Error msg ->
      make_error ~command:list_command_name ~code:Exit_code.Usage_error
        ~err_code:"usage_error" ~message:msg ()
  | Ok now ->
      let tasks = Camavel.Schedule.describe_tasks registry ~default_tz ~now in
      let data =
        `Assoc
          [
            ( "evaluatedAt",
              `String (Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 now) );
            ( "defaultTimezone",
              `String (Camavel.Schedule.Timezone.name default_tz) );
            ("taskCount", `Int (List.length tasks));
            ("tasks", `List tasks);
          ]
      in
      let envelope = Cli_json.ok_envelope ~command:list_command_name ~data in
      (Exit_code.Ok, envelope, format_list_human ~default_tz tasks)

let run_tick_in_process ~env ~registry ?now_raw ?(max_concurrency = 8) () =
  if max_concurrency < 1 then
    make_error ~command:run_command_name ~code:Exit_code.Usage_error
      ~err_code:"usage_error" ~message:"--max-concurrency must be >= 1." ()
  else
    let now_res =
      match now_raw with
      | None -> Ok None
      | Some raw -> Result.map Option.some (parse_rfc3339 raw)
    in
    match now_res with
    | Error msg ->
        make_error ~command:run_command_name ~code:Exit_code.Usage_error
          ~err_code:"usage_error" ~message:msg ()
    | Ok now ->
        let report =
          Camavel.Schedule.run_due env registry ?now ~max_concurrency ()
        in
        let data = Camavel.Schedule.tick_report_to_yojson report in
        let human = format_tick_human report in
        if report.failed_count = 0 then
          let envelope = Cli_json.ok_envelope ~command:run_command_name ~data in
          (Exit_code.Ok, envelope, human)
        else
          let err =
            {
              Cli_json.code = "scheduled_task_failed";
              message =
                Printf.sprintf "%d scheduled task(s) failed" report.failed_count;
              details = None;
            }
          in
          let envelope =
            Cli_json.error_envelope ~command:run_command_name ~data
              ~errors:[ err ] ()
          in
          (Exit_code.Validation_failed, envelope, human)

let exit_code_of_int = Exit_code.of_int

let relay_app_envelope ~command ~code ~json =
  let open Yojson.Safe.Util in
  let ok = match member "ok" json with `Bool b -> b | _ -> code = 0 in
  let data = member "data" json in
  if ok then
    let envelope = Cli_json.ok_envelope ~command ~data in
    let summary = Printf.sprintf "%s completed." command in
    (Exit_code.Ok, envelope, [ summary ])
  else
    let errors =
      match member "errors" json with
      | `List items when items <> [] ->
          List.map
            (fun item ->
              let c =
                match member "code" item with
                | `String s -> s
                | _ -> "app_error"
              in
              let m =
                match member "message" item with
                | `String s -> s
                | _ -> command ^ " failed"
              in
              let details =
                match member "details" item with
                | `Null -> None
                | other -> Some other
              in
              { Cli_json.code = c; message = m; details })
            items
      | _ ->
          [
            {
              Cli_json.code = "app_error";
              message =
                Printf.sprintf "%s failed with exit code %d" command code;
              details = None;
            };
          ]
    in
    let envelope = Cli_json.error_envelope ~command ~data ~errors () in
    let human = List.map (fun (e : Cli_json.error_item) -> e.message) errors in
    (exit_code_of_int code, envelope, human)

let rec waitpid_eintr pid =
  try Unix.waitpid [] pid
  with Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_eintr pid

let drain_two_pipes ~stdout_fd ~stderr_fd =
  let out_buf = Buffer.create 512 in
  let err_buf = Buffer.create 256 in
  let tmp = Bytes.create 4096 in
  let out_open = ref true in
  let err_open = ref true in
  let read_into fd buf is_open =
    try
      let n = Unix.read fd tmp 0 (Bytes.length tmp) in
      if n = 0 then is_open := false else Buffer.add_subbytes buf tmp 0 n
    with
    | Unix.Unix_error (Unix.EINTR, _, _) -> ()
    | Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK), _, _) -> ()
    | Unix.Unix_error _ -> is_open := false
  in
  while !out_open || !err_open do
    let fds =
      (if !out_open then [ stdout_fd ] else [])
      @ if !err_open then [ stderr_fd ] else []
    in
    let ready =
      try
        let r, _, _ = Unix.select fds [] [] 0.5 in
        r
      with Unix.Unix_error (Unix.EINTR, _, _) -> []
    in
    List.iter
      (fun fd ->
        if fd = stdout_fd then read_into stdout_fd out_buf out_open
        else if fd = stderr_fd then read_into stderr_fd err_buf err_open)
      ready
  done;
  (Buffer.contents out_buf, Buffer.contents err_buf)

let run_subprocess_with_signals ~app_bin ~args =
  let argv = Array.of_list (app_bin :: args) in
  let env = Native_env.subprocess_env () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let err_r, err_w = Unix.pipe ~cloexec:true () in
  let close_fd_once fd_ref =
    match !fd_ref with
    | None -> ()
    | Some fd -> (
        fd_ref := None;
        try Unix.close fd with Unix.Unix_error _ -> ())
  in
  let out_r_ref = ref (Some out_r) in
  let out_w_ref = ref (Some out_w) in
  let err_r_ref = ref (Some err_r) in
  let err_w_ref = ref (Some err_w) in
  let child_pid = ref 0 in
  let pending_signal = ref None in
  let forward_signal signum =
    let pid = !child_pid in
    if pid > 0 then try Unix.kill pid signum with Unix.Unix_error _ -> ()
    else pending_signal := Some signum
  in
  let prev_term = Sys.signal Sys.sigterm (Sys.Signal_handle forward_signal) in
  let prev_int = Sys.signal Sys.sigint (Sys.Signal_handle forward_signal) in
  Fun.protect
    ~finally:(fun () ->
      Sys.set_signal Sys.sigterm prev_term;
      Sys.set_signal Sys.sigint prev_int;
      close_fd_once out_r_ref;
      close_fd_once out_w_ref;
      close_fd_once err_r_ref;
      close_fd_once err_w_ref)
    (fun () ->
      try
        let pid =
          Unix.create_process_env app_bin argv env Unix.stdin out_w err_w
        in
        child_pid := pid;
        (match !pending_signal with
        | Some s -> ( try Unix.kill pid s with Unix.Unix_error _ -> ())
        | None -> ());
        close_fd_once out_w_ref;
        close_fd_once err_w_ref;
        let out_s, err_s = drain_two_pipes ~stdout_fd:out_r ~stderr_fd:err_r in
        let _, status = waitpid_eintr pid in
        let rc =
          match status with
          | Unix.WEXITED c -> c
          | Unix.WSIGNALED s -> 128 + s
          | Unix.WSTOPPED s -> 128 + s
        in
        let trimmed = String.trim out_s in
        if String.length trimmed = 0 then
          Error
            (Printf.sprintf
               "Schedule subprocess (%s) produced empty output (exit %d): %s"
               app_bin rc (String.trim err_s))
        else
          match Yojson.Safe.from_string trimmed with
          | json -> Ok (rc, json)
          | exception Yojson.Json_error msg ->
              Error
                (Printf.sprintf "Invalid JSON from schedule subprocess (%s): %s"
                   app_bin msg)
      with
      | Unix.Unix_error (err, _, _) ->
          Error
            (Printf.sprintf "Failed to execute app binary %s: %s" app_bin
               (Unix.error_message err))
      | Sys_error msg -> Error msg)

let json_flag =
  Cmdliner.Arg.(
    value & flag
    & info [ "json" ]
        ~doc:"Emit deterministic schemaVersion 1 JSON output on stdout.")

let app_bin_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "app-bin" ] ~docv:"PATH"
        ~doc:
          "Path to the compiled Camavel application binary (defaults to \
           CAMAVEL_APP_BIN or _build/default/.../main.exe).")

let now_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "now" ] ~docv:"ISO8601"
        ~doc:
          "Explicit UTC RFC 3339 timestamp for deterministic schedule \
           evaluation.")

let database_url_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "database-url" ] ~docv:"URI"
        ~doc:
          "Database connection URI override (defaults to DATABASE_URL or .env).")

let max_concurrency_arg =
  Cmdliner.Arg.(
    value
    & opt (some int) None
    & info [ "max-concurrency" ] ~docv:"N"
        ~doc:"Maximum concurrent due tasks per scheduler tick (default 8).")

let make_list_entry () =
  let synopsis = "List registered scheduled tasks and next due timestamps." in
  let info = Cmdliner.Cmd.info list_command_name ~doc:synopsis in
  let action _json now_opt app_bin =
    match App_introspect.resolve_app_binary ?app_bin () with
    | Error msg ->
        make_error ~command:list_command_name ~code:Exit_code.Runtime_io_error
          ~err_code:"app_binary_not_found" ~message:msg ()
    | Ok app_bin -> (
        let args =
          "--camavel-schedule-list" :: "--json"
          :: (match now_opt with Some s -> [ "--now"; s ] | None -> [])
        in
        match App_introspect.run_app_json ~app_bin ~args with
        | Error msg ->
            make_error ~command:list_command_name
              ~code:Exit_code.Runtime_io_error ~err_code:"app_introspect_failed"
              ~message:msg ()
        | Ok (code, json) ->
            relay_app_envelope ~command:list_command_name ~code ~json)
  in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(const action $ json_flag $ now_arg $ app_bin_arg)
  in
  {
    Subcommand_registry.name = list_command_name;
    synopsis;
    implemented = true;
    cmd;
  }

let make_run_entry () =
  let synopsis =
    "Evaluate and execute due scheduled tasks for one minute tick."
  in
  let info = Cmdliner.Cmd.info run_command_name ~doc:synopsis in
  let action _json now_opt max_conc_opt db_url_opt app_bin =
    match App_introspect.resolve_app_binary ?app_bin () with
    | Error msg ->
        make_error ~command:run_command_name ~code:Exit_code.Runtime_io_error
          ~err_code:"app_binary_not_found" ~message:msg ()
    | Ok app_bin -> (
        let args =
          [ "--camavel-schedule-run"; "--json" ]
          @ (match now_opt with Some s -> [ "--now"; s ] | None -> [])
          @ (match max_conc_opt with
            | Some n -> [ "--max-concurrency"; string_of_int n ]
            | None -> [])
          @
          match db_url_opt with
          | Some u -> [ "--database-url"; u ]
          | None -> []
        in
        match App_introspect.run_app_json ~app_bin ~args with
        | Error msg ->
            make_error ~command:run_command_name
              ~code:Exit_code.Runtime_io_error ~err_code:"app_introspect_failed"
              ~message:msg ()
        | Ok (code, json) ->
            relay_app_envelope ~command:run_command_name ~code ~json)
  in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ now_arg $ max_concurrency_arg
        $ database_url_arg $ app_bin_arg)
  in
  {
    Subcommand_registry.name = run_command_name;
    synopsis;
    implemented = true;
    cmd;
  }

let make_work_entry () =
  let synopsis =
    "Run the continuous minute-aligned task scheduler with graceful SIGTERM \
     drain."
  in
  let info = Cmdliner.Cmd.info work_command_name ~doc:synopsis in
  let poll_interval_ms_arg =
    Cmdliner.Arg.(
      value & opt int 1000
      & info [ "poll-interval-ms" ] ~docv:"MS"
          ~doc:"Sleep slice between scheduler ticks in milliseconds.")
  in
  let drain_timeout_arg =
    Cmdliner.Arg.(
      value & opt float 30.0
      & info
          [ "drain-timeout"; "drain-timeout-s" ]
          ~docv:"SECONDS"
          ~doc:"Maximum seconds to wait for active scheduled tasks on SIGTERM.")
  in
  let ready_file_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "ready-file" ] ~docv:"PATH"
          ~doc:"Optional file path written once the scheduler loop is ready.")
  in
  let action _json poll_ms drain_s max_conc_opt db_url_opt ready_opt app_bin =
    if poll_ms < 10 then
      make_error ~command:work_command_name ~code:Exit_code.Usage_error
        ~err_code:"usage_error" ~message:"--poll-interval-ms must be >= 10." ()
    else if (not (Float.is_finite drain_s)) || drain_s <= 0.0 then
      make_error ~command:work_command_name ~code:Exit_code.Usage_error
        ~err_code:"usage_error"
        ~message:"--drain-timeout must be a positive finite number." ()
    else
      match App_introspect.resolve_app_binary ?app_bin () with
      | Error msg ->
          make_error ~command:work_command_name ~code:Exit_code.Runtime_io_error
            ~err_code:"app_binary_not_found" ~message:msg ()
      | Ok app_bin -> (
          let args =
            [
              "--camavel-schedule-work";
              "--json";
              "--poll-interval-ms";
              string_of_int poll_ms;
              "--drain-timeout";
              Printf.sprintf "%.6g" drain_s;
            ]
            @ (match max_conc_opt with
              | Some n -> [ "--max-concurrency"; string_of_int n ]
              | None -> [])
            @ (match db_url_opt with
              | Some u -> [ "--database-url"; u ]
              | None -> [])
            @
            match ready_opt with
            | Some p -> [ "--ready-file"; p ]
            | None -> []
          in
          match run_subprocess_with_signals ~app_bin ~args with
          | Error msg ->
              make_error ~command:work_command_name
                ~code:Exit_code.Runtime_io_error
                ~err_code:"app_introspect_failed" ~message:msg ()
          | Ok (code, json) ->
              relay_app_envelope ~command:work_command_name ~code ~json)
  in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ poll_interval_ms_arg $ drain_timeout_arg
        $ max_concurrency_arg $ database_url_arg $ ready_file_arg $ app_bin_arg)
  in
  {
    Subcommand_registry.name = work_command_name;
    synopsis;
    implemented = true;
    cmd;
  }

let register_all reg =
  Subcommand_registry.register_or_replace reg (make_list_entry ());
  Subcommand_registry.register_or_replace reg (make_run_entry ());
  Subcommand_registry.register_or_replace reg (make_work_entry ())
