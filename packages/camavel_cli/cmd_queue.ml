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

let make_error_result ~command ~code ~err_code ~message ?data ?details () =
  let item = { Cli_json.code = err_code; message; details } in
  let envelope = Cli_json.error_envelope ~command ?data ~errors:[ item ] () in
  (code, envelope, [ message ])

let resolve_database_url ~command db_url_opt =
  let raw_opt =
    match db_url_opt with
    | Some s when String.length (String.trim s) > 0 -> Some (String.trim s)
    | _ -> (
        match Sys.getenv_opt "DATABASE_URL" with
        | Some s when String.length (String.trim s) > 0 -> Some (String.trim s)
        | _ -> Project_context.read_dotenv_var ~key:"DATABASE_URL" ())
  in
  match raw_opt with
  | None ->
      Error
        (make_error_result ~command ~code:Exit_code.Config_error
           ~err_code:"missing_database_url"
           ~message:
             "Missing database URL: pass --database-url URI, set DATABASE_URL, \
              or define DATABASE_URL in .env."
           ())
  | Some raw -> (
      match Camavel_db.Database_url.parse raw with
      | Error err ->
          Error
            (make_error_result ~command ~code:Exit_code.Config_error
               ~err_code:"invalid_database_url"
               ~message:(Camavel_db.Database_url.error_to_string err)
               ())
      | Ok parsed ->
          Ok (raw, Camavel_db.Database_url.expose_uri_for_driver parsed))

let json_flag =
  Cmdliner.Arg.(
    value & flag
    & info [ "json" ]
        ~doc:"Emit deterministic schemaVersion 1 JSON output on stdout.")

let database_url_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "database-url" ] ~docv:"URI"
        ~doc:
          "Database connection URI (defaults to DATABASE_URL env var or .env).")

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

let run_worker_subprocess ~app_bin ~args =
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
        Ok (rc, out_s, err_s)
      with
      | Unix.Unix_error (err, _, _) ->
          Error
            (Printf.sprintf "Failed to launch worker binary %s: %s" app_bin
               (Unix.error_message err))
      | Sys_error msg -> Error msg)

let parse_error_items json =
  let open Yojson.Safe.Util in
  try
    member "errors" json |> to_list
    |> List.map (fun item ->
        let code =
          try member "code" item |> to_string with _ -> "runtime_io_error"
        in
        let message =
          try member "message" item |> to_string with _ -> "queue:work failed"
        in
        let details =
          match member "details" item with `Null -> None | d -> Some d
        in
        { Cli_json.code; message; details })
  with _ -> []

let format_work_human_line data =
  let open Yojson.Safe.Util in
  try
    let dialect = member "dialect" data |> to_string in
    let worker_id = member "workerId" data |> to_string in
    let stop_reason = member "stopReason" data |> to_string in
    let drained = member "drainedCleanly" data |> to_bool in
    let claimed = member "claimed" data |> to_int in
    let succeeded = member "succeeded" data |> to_int in
    let retried = member "retried" data |> to_int in
    let failed = member "failedArchived" data |> to_int in
    let poison = member "poisonArchived" data |> to_int in
    let renewals = member "leaseRenewals" data |> to_int in
    let released = member "releasedOnShutdown" data |> to_int in
    Printf.sprintf
      "queue:work (%s, worker=%s, stop=%s, drained=%b): claimed=%d \
       succeeded=%d retried=%d failed=%d poison=%d renewals=%d released=%d"
      dialect worker_id stop_reason drained claimed succeeded retried failed
      poison renewals released
  with _ -> "queue:work completed."

(* -------------------------------------------------------------------------- *)
(* 1. camavel queue:work                                                      *)
(* -------------------------------------------------------------------------- *)

let work_entry ?in_process_runner () : Subcommand_registry.entry =
  let name = "queue:work" in
  let synopsis =
    "Run durable background queue workers against PostgreSQL 16 or SQLite 3."
  in
  let queues_arg =
    Cmdliner.Arg.(
      value & opt string "default,mail"
      & info [ "queues" ] ~docv:"CSV"
          ~doc:"Comma-separated list of queue names to process.")
  in
  let concurrency_arg =
    Cmdliner.Arg.(
      value & opt int 4
      & info [ "concurrency" ] ~docv:"N"
          ~doc:"Number of concurrent Eio worker slots (default 4).")
  in
  let once_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "once" ] ~doc:"Process at most one ready job and exit.")
  in
  let max_jobs_arg =
    Cmdliner.Arg.(
      value
      & opt (some int) None
      & info [ "max-jobs" ] ~docv:"N"
          ~doc:"Stop cleanly after processing N claimed jobs.")
  in
  let poll_interval_ms_arg =
    Cmdliner.Arg.(
      value
      & opt (some int) None
      & info [ "poll-interval-ms" ] ~docv:"MS"
          ~doc:"Fallback poll interval in milliseconds.")
  in
  let lease_s_arg =
    Cmdliner.Arg.(
      value
      & opt (some float) None
      & info [ "lease-s" ] ~docv:"SECONDS"
          ~doc:"Default job lease duration in seconds.")
  in
  let drain_timeout_s_arg =
    Cmdliner.Arg.(
      value
      & opt (some float) None
      & info [ "drain-timeout-s" ] ~docv:"SECONDS"
          ~doc:"Graceful SIGTERM drain budget in seconds.")
  in
  let worker_id_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "worker-id" ] ~docv:"ID"
          ~doc:"Explicit worker identity fencing token.")
  in
  let no_listen_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "no-listen" ]
          ~doc:
            "Disable the dedicated PostgreSQL LISTEN connection and rely on \
             jittered polling (for transaction-mode poolers).")
  in
  let ready_file_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "ready-file" ] ~docv:"PATH"
          ~doc:"Write worker PID to PATH once the worker is ready.")
  in
  let app_bin_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "app-bin" ] ~docv:"PATH"
          ~doc:"Path to the compiled application executable.")
  in
  let action _json queues_csv concurrency once max_jobs poll_interval_ms lease_s
      drain_timeout_s worker_id no_listen ready_file db_url_opt app_bin =
    match parse_queues_csv queues_csv with
    | Error msg ->
        make_error_result ~command:name ~code:Exit_code.Usage_error
          ~err_code:"invalid_queues" ~message:msg ()
    | Ok queues -> (
        if concurrency < 1 then
          make_error_result ~command:name ~code:Exit_code.Usage_error
            ~err_code:"invalid_concurrency"
            ~message:"--concurrency must be an integer >= 1." ()
        else
          match max_jobs with
          | Some n when n < 1 ->
              make_error_result ~command:name ~code:Exit_code.Usage_error
                ~err_code:"invalid_max_jobs"
                ~message:"--max-jobs must be an integer >= 1." ()
          | _ -> (
              match poll_interval_ms with
              | Some ms when ms < 10 ->
                  make_error_result ~command:name ~code:Exit_code.Usage_error
                    ~err_code:"invalid_poll_interval"
                    ~message:"--poll-interval-ms must be an integer >= 10." ()
              | _ -> (
                  match lease_s with
                  | Some s when (not (Float.is_finite s)) || s <= 0.0 ->
                      make_error_result ~command:name
                        ~code:Exit_code.Usage_error ~err_code:"invalid_lease"
                        ~message:"--lease-s must be a positive finite number."
                        ()
                  | _ -> (
                      match drain_timeout_s with
                      | Some s when (not (Float.is_finite s)) || s <= 0.0 ->
                          make_error_result ~command:name
                            ~code:Exit_code.Usage_error
                            ~err_code:"invalid_drain_timeout"
                            ~message:
                              "--drain-timeout-s must be a positive finite \
                               number."
                            ()
                      | _ -> (
                          let db_arg_res =
                            match db_url_opt with
                            | None -> Ok None
                            | Some raw -> (
                                let trimmed = String.trim raw in
                                if trimmed = "" then Ok None
                                else
                                  match
                                    Camavel_db.Database_url.parse trimmed
                                  with
                                  | Ok _ -> Ok (Some trimmed)
                                  | Error err ->
                                      Error
                                        (make_error_result ~command:name
                                           ~code:Exit_code.Config_error
                                           ~err_code:"invalid_database_url"
                                           ~message:
                                             (Camavel_db.Database_url
                                              .error_to_string err)
                                           ()))
                          in
                          match db_arg_res with
                          | Error res -> res
                          | Ok validated_db_url -> (
                              let child_args =
                                [
                                  "--camavel-queue-work";
                                  "--queues";
                                  String.concat "," queues;
                                  "--concurrency";
                                  string_of_int concurrency;
                                  "--json";
                                ]
                                @ (if once then [ "--once" ] else [])
                                @ (match max_jobs with
                                  | None -> []
                                  | Some n -> [ "--max-jobs"; string_of_int n ])
                                @ (match poll_interval_ms with
                                  | None -> []
                                  | Some ms ->
                                      [ "--poll-interval-ms"; string_of_int ms ])
                                @ (match lease_s with
                                  | None -> []
                                  | Some s ->
                                      [ "--lease-s"; Printf.sprintf "%.6g" s ])
                                @ (match drain_timeout_s with
                                  | None -> []
                                  | Some s ->
                                      [
                                        "--drain-timeout-s";
                                        Printf.sprintf "%.6g" s;
                                      ])
                                @ (match worker_id with
                                  | None -> []
                                  | Some wid -> [ "--worker-id"; wid ])
                                @ (if no_listen then [ "--no-listen" ] else [])
                                @ (match ready_file with
                                  | None -> []
                                  | Some p -> [ "--ready-file"; p ])
                                @
                                match validated_db_url with
                                | None -> []
                                | Some u -> [ "--database-url"; u ]
                              in
                              match in_process_runner with
                              | Some runner ->
                                  let rc, data, human = runner child_args in
                                  let code = Exit_code.of_int rc in
                                  if rc = 0 then
                                    ( code,
                                      Cli_json.ok_envelope ~command:name ~data,
                                      human )
                                  else
                                    let errs = parse_error_items data in
                                    let errs =
                                      if errs <> [] then errs
                                      else
                                        [
                                          {
                                            Cli_json.code =
                                              Exit_code.default_error_code code;
                                            message =
                                              (match human with
                                              | h :: _ -> h
                                              | [] -> "queue:work failed");
                                            details = None;
                                          };
                                        ]
                                    in
                                    ( code,
                                      Cli_json.error_envelope ~command:name
                                        ~errors:errs (),
                                      human )
                              | None -> (
                                  match
                                    App_introspect.resolve_app_binary ?app_bin
                                      ()
                                  with
                                  | Error msg ->
                                      make_error_result ~command:name
                                        ~code:Exit_code.Usage_error
                                        ~err_code:"missing_app_binary"
                                        ~message:msg ()
                                  | Ok bin -> (
                                      match
                                        run_worker_subprocess ~app_bin:bin
                                          ~args:child_args
                                      with
                                      | Error msg ->
                                          make_error_result ~command:name
                                            ~code:Exit_code.Runtime_io_error
                                            ~err_code:"runtime_io_error"
                                            ~message:msg ()
                                      | Ok (rc, out_s, err_s) -> (
                                          let trimmed = String.trim out_s in
                                          if String.length trimmed = 0 then
                                            let msg =
                                              Printf.sprintf
                                                "Worker process (%s) exited \
                                                 with code %d without output%s"
                                                bin rc
                                                (if
                                                   String.length
                                                     (String.trim err_s)
                                                   > 0
                                                 then ": " ^ String.trim err_s
                                                 else "")
                                            in
                                            make_error_result ~command:name
                                              ~code:(Exit_code.of_int rc)
                                              ~err_code:"worker_process_failed"
                                              ~message:msg ()
                                          else
                                            match
                                              Yojson.Safe.from_string trimmed
                                            with
                                            | exception Yojson.Json_error msg ->
                                                make_error_result ~command:name
                                                  ~code:
                                                    Exit_code.Runtime_io_error
                                                  ~err_code:
                                                    "invalid_worker_json"
                                                  ~message:
                                                    (Printf.sprintf
                                                       "Invalid JSON from \
                                                        worker (%s): %s"
                                                       bin msg)
                                                  ()
                                            | json ->
                                                let open Yojson.Safe.Util in
                                                let ok =
                                                  try
                                                    member "ok" json |> to_bool
                                                  with _ -> rc = 0
                                                in
                                                let data =
                                                  try member "data" json
                                                  with _ -> `Null
                                                in
                                                if ok && rc = 0 then
                                                  let env =
                                                    Cli_json.ok_envelope
                                                      ~command:name ~data
                                                  in
                                                  ( Exit_code.Ok,
                                                    env,
                                                    [
                                                      format_work_human_line
                                                        data;
                                                    ] )
                                                else
                                                  let code =
                                                    if rc = 0 then
                                                      Exit_code.Runtime_io_error
                                                    else Exit_code.of_int rc
                                                  in
                                                  let errors =
                                                    match
                                                      parse_error_items json
                                                    with
                                                    | [] ->
                                                        [
                                                          {
                                                            Cli_json.code =
                                                              Exit_code
                                                              .default_error_code
                                                                code;
                                                            message =
                                                              (if
                                                                 String.length
                                                                   (String.trim
                                                                      err_s)
                                                                 > 0
                                                               then
                                                                 String.trim
                                                                   err_s
                                                               else
                                                                 "Worker \
                                                                  process \
                                                                  failed.");
                                                            details = None;
                                                          };
                                                        ]
                                                    | items -> items
                                                  in
                                                  let env =
                                                    Cli_json.error_envelope
                                                      ~command:name ~data
                                                      ~errors ()
                                                  in
                                                  let human =
                                                    List.map
                                                      (fun (e :
                                                             Cli_json.error_item)
                                                         -> e.message)
                                                      errors
                                                  in
                                                  (code, env, human))))))))))
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ queues_arg $ concurrency_arg $ once_flag
        $ max_jobs_arg $ poll_interval_ms_arg $ lease_s_arg
        $ drain_timeout_s_arg $ worker_id_arg $ no_listen_flag $ ready_file_arg
        $ database_url_arg $ app_bin_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

(* -------------------------------------------------------------------------- *)
(* 2. camavel queue:failed                                                    *)
(* -------------------------------------------------------------------------- *)

let failed_record_to_yojson (r : Camavel_db.Failed_jobs.failed_record) :
    Yojson.Safe.t =
  let payload =
    try Yojson.Safe.from_string r.payload_json
    with Yojson.Json_error _ -> `String r.payload_json
  in
  `Assoc
    [
      ("id", `String (Int64.to_string r.id));
      ("originalJobId", `String (Int64.to_string r.original_job_id));
      ("queue", `String r.queue);
      ("jobName", `String r.job_name);
      ("payloadVersion", `Int r.payload_version);
      ("payload", payload);
      ("lastError", `String r.last_error);
      ( "failedAt",
        `String (Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 r.failed_at) );
    ]

let with_cli_pool ~uri f =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let cfg =
    Camavel_db.Pool.default_config ~max_size:2
      ~application_name:"camavel_queue_cli" uri
  in
  Camavel_db.Pool.with_pool ~sw ~clock:stdenv#clock ~stdenv ~config:cfg f

let failed_entry () : Subcommand_registry.entry =
  let name = "queue:failed" in
  let synopsis = "Inspect archived dead-letter rows in failed_jobs." in
  let queue_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "queue" ] ~docv:"QUEUE" ~doc:"Optional queue name filter.")
  in
  let limit_arg =
    Cmdliner.Arg.(
      value & opt int 50
      & info [ "limit" ] ~docv:"N"
          ~doc:"Maximum failed jobs to return (1..500, default 50).")
  in
  let action _json queue_opt limit db_url_opt =
    let queue_check =
      match queue_opt with
      | None -> Ok None
      | Some q -> (
          let trimmed = String.trim q in
          try
            Camavel_db.Jobs.validate_queue_name trimmed;
            Ok (Some trimmed)
          with Invalid_argument msg -> Error msg)
    in
    match queue_check with
    | Error msg ->
        make_error_result ~command:name ~code:Exit_code.Usage_error
          ~err_code:"invalid_queue" ~message:msg ()
    | Ok queue -> (
        if limit < 1 then
          make_error_result ~command:name ~code:Exit_code.Usage_error
            ~err_code:"invalid_limit"
            ~message:"--limit must be an integer >= 1." ()
        else
          let eff_limit = min 500 limit in
          match resolve_database_url ~command:name db_url_opt with
          | Error res -> res
          | Ok (_raw, uri) -> (
              try
                let dialect, records =
                  with_cli_pool ~uri (fun pool ->
                      ( Camavel_db.Pool.dialect pool,
                        Camavel_db.Failed_jobs.list pool ?queue ~limit:eff_limit
                          () ))
                in
                let data =
                  `Assoc
                    [
                      ("dialect", `String (Camavel_db.Dialect.to_string dialect));
                      ( "queueFilter",
                        match queue with None -> `Null | Some q -> `String q );
                      ("limit", `Int eff_limit);
                      ("count", `Int (List.length records));
                      ( "failedJobs",
                        `List (List.map failed_record_to_yojson records) );
                    ]
                in
                let envelope = Cli_json.ok_envelope ~command:name ~data in
                let header =
                  Printf.sprintf "Failed jobs (%s): %d row(s)"
                    (Camavel_db.Dialect.to_string dialect)
                    (List.length records)
                in
                let lines =
                  List.map
                    (fun (r : Camavel_db.Failed_jobs.failed_record) ->
                      Printf.sprintf "  #%Ld (orig=%Ld) [%s] %s v%d: %s" r.id
                        r.original_job_id r.queue r.job_name r.payload_version
                        r.last_error)
                    records
                in
                (Exit_code.Ok, envelope, header :: lines)
              with
              | Eio.Cancel.Cancelled _ as exn -> raise exn
              | exn ->
                  make_error_result ~command:name
                    ~code:Exit_code.Runtime_io_error
                    ~err_code:"runtime_io_error"
                    ~message:(Printexc.to_string exn) ()))
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ queue_arg $ limit_arg $ database_url_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

(* -------------------------------------------------------------------------- *)
(* 3. camavel queue:retry                                                     *)
(* -------------------------------------------------------------------------- *)

let retried_item_to_yojson (it : Camavel_db.Failed_jobs.retried_item) :
    Yojson.Safe.t =
  `Assoc
    [
      ("failedJobId", `String (Int64.to_string it.failed_job_id));
      ("originalJobId", `String (Int64.to_string it.original_job_id));
      ("newJobId", `String (Int64.to_string it.new_job_id));
      ("queue", `String it.queue);
      ("jobName", `String it.job_name);
      ("payloadVersion", `Int it.payload_version);
    ]

let retry_entry () : Subcommand_registry.entry =
  let name = "queue:retry" in
  let synopsis =
    "Replay one failed job by ID or all matching rows from failed_jobs."
  in
  let id_arg =
    Cmdliner.Arg.(
      value
      & pos 0 (some string) None
      & info [] ~docv:"FAILED_JOB_ID"
          ~doc:
            "Numeric failed_jobs.id to replay (mutually exclusive with --all).")
  in
  let all_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "all" ]
          ~doc:"Replay all failed jobs (optionally filtered by --queue).")
  in
  let queue_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "queue" ] ~docv:"QUEUE"
          ~doc:"Optional queue filter when used with --all.")
  in
  let max_attempts_arg =
    Cmdliner.Arg.(
      value & opt int 5
      & info [ "max-attempts" ] ~docv:"N"
          ~doc:"Retry attempt ceiling for replayed jobs (default 5).")
  in
  let action _json id_opt all_mode queue_opt max_attempts db_url_opt =
    if max_attempts < 1 then
      make_error_result ~command:name ~code:Exit_code.Usage_error
        ~err_code:"invalid_max_attempts"
        ~message:"--max-attempts must be an integer >= 1." ()
    else
      let queue_check =
        match queue_opt with
        | None -> Ok None
        | Some q -> (
            let trimmed = String.trim q in
            try
              Camavel_db.Jobs.validate_queue_name trimmed;
              Ok (Some trimmed)
            with Invalid_argument msg -> Error msg)
      in
      match queue_check with
      | Error msg ->
          make_error_result ~command:name ~code:Exit_code.Usage_error
            ~err_code:"invalid_queue" ~message:msg ()
      | Ok queue -> (
          let selector_res =
            match (id_opt, all_mode) with
            | Some _, true ->
                Error "Specify either a failed job ID or --all, not both."
            | None, false ->
                Error
                  "Specify a failed job ID or pass --all to retry failed jobs."
            | Some raw, false -> (
                match Int64.of_string_opt (String.trim raw) with
                | Some id when id > 0L -> Ok (`Single id)
                | _ ->
                    Error
                      (Printf.sprintf
                         "Invalid failed job ID %S (expected a positive 64-bit \
                          integer)."
                         raw))
            | None, true -> Ok `All
          in
          match selector_res with
          | Error msg ->
              make_error_result ~command:name ~code:Exit_code.Usage_error
                ~err_code:"invalid_retry_selector" ~message:msg ()
          | Ok selector -> (
              match resolve_database_url ~command:name db_url_opt with
              | Error res -> res
              | Ok (_raw, uri) -> (
                  try
                    match selector with
                    | `Single failed_job_id -> (
                        let dialect, res =
                          with_cli_pool ~uri (fun pool ->
                              ( Camavel_db.Pool.dialect pool,
                                Camavel_db.Failed_jobs.retry_one pool
                                  ~max_attempts ~failed_job_id () ))
                        in
                        match res with
                        | Error (`Not_found missing_id) ->
                            make_error_result ~command:name
                              ~code:Exit_code.Validation_failed
                              ~err_code:"failed_job_not_found"
                              ~message:
                                (Printf.sprintf "Failed job #%Ld was not found."
                                   missing_id)
                              ~details:
                                (`Assoc
                                   [
                                     ( "failedJobId",
                                       `String (Int64.to_string missing_id) );
                                   ])
                              ()
                        | Ok item ->
                            let data =
                              `Assoc
                                [
                                  ( "dialect",
                                    `String
                                      (Camavel_db.Dialect.to_string dialect) );
                                  ("mode", `String "single");
                                  ("queueFilter", `Null);
                                  ("retriedCount", `Int 1);
                                  ( "retried",
                                    `List [ retried_item_to_yojson item ] );
                                ]
                            in
                            let envelope =
                              Cli_json.ok_envelope ~command:name ~data
                            in
                            let line =
                              Printf.sprintf
                                "Requeued failed job #%Ld as job #%Ld ([%s] \
                                 %s)."
                                item.failed_job_id item.new_job_id item.queue
                                item.job_name
                            in
                            (Exit_code.Ok, envelope, [ line ]))
                    | `All ->
                        let dialect, items =
                          with_cli_pool ~uri (fun pool ->
                              ( Camavel_db.Pool.dialect pool,
                                Camavel_db.Failed_jobs.retry_all pool ?queue
                                  ~max_attempts () ))
                        in
                        let data =
                          `Assoc
                            [
                              ( "dialect",
                                `String (Camavel_db.Dialect.to_string dialect)
                              );
                              ("mode", `String "all");
                              ( "queueFilter",
                                match queue with
                                | None -> `Null
                                | Some q -> `String q );
                              ("retriedCount", `Int (List.length items));
                              ( "retried",
                                `List (List.map retried_item_to_yojson items) );
                            ]
                        in
                        let envelope =
                          Cli_json.ok_envelope ~command:name ~data
                        in
                        let header =
                          Printf.sprintf "Requeued %d failed job(s) on %s."
                            (List.length items)
                            (Camavel_db.Dialect.to_string dialect)
                        in
                        let lines =
                          List.map
                            (fun (it : Camavel_db.Failed_jobs.retried_item) ->
                              Printf.sprintf "  #%Ld -> #%Ld [%s] %s"
                                it.failed_job_id it.new_job_id it.queue
                                it.job_name)
                            items
                        in
                        (Exit_code.Ok, envelope, header :: lines)
                  with
                  | Eio.Cancel.Cancelled _ as exn -> raise exn
                  | exn ->
                      make_error_result ~command:name
                        ~code:Exit_code.Runtime_io_error
                        ~err_code:"runtime_io_error"
                        ~message:(Printexc.to_string exn) ())))
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ id_arg $ all_flag $ queue_arg
        $ max_attempts_arg $ database_url_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

let register_all reg =
  Subcommand_registry.register_or_replace reg (work_entry ());
  Subcommand_registry.register_or_replace reg (failed_entry ());
  Subcommand_registry.register_or_replace reg (retry_entry ())
