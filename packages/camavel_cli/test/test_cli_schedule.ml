let skip_unless_sqlite_returning () =
  if not (Camavel_db.Pool.sqlite_version_supported ()) then (
    Printf.eprintf
      "SKIP: SQLite %s is older than %s (RETURNING is required)\n%!"
      (Camavel_db.Pool.sqlite_version ())
      Camavel_db.Pool.sqlite_minimum_version;
    Alcotest.skip ())

let find_camavel_bin () =
  let candidates =
    [
      "_build/default/packages/camavel_cli/bin/main.exe";
      "../bin/main.exe";
      "../../camavel_cli/bin/main.exe";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> failwith "Could not locate camavel CLI binary"

let find_app_bin () =
  let candidates =
    [
      "_build/default/starter/bin/main.exe";
      "../../../starter/bin/main.exe";
      "../../starter/bin/main.exe";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> failwith "Could not locate starter/bin/main.exe"

let find_migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../../starter/database/migrations";
      "../../starter/database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate starter/database/migrations"

let read_all ic =
  let buf = Buffer.create 512 in
  (try
     while true do
       Buffer.add_string buf (input_line ic);
       Buffer.add_char buf '\n'
     done
   with End_of_file -> ());
  Buffer.contents buf

let run_cmd bin args =
  let argv = Array.of_list (bin :: args) in
  let ic_out, oc_in, ic_err =
    Unix.open_process_args_full bin argv (Unix.environment ())
  in
  close_out oc_in;
  let out = read_all ic_out in
  let err = read_all ic_err in
  let code =
    match Unix.close_process_full (ic_out, oc_in, ic_err) with
    | Unix.WEXITED c -> c
    | Unix.WSIGNALED s -> 128 + s
    | Unix.WSTOPPED s -> 128 + s
  in
  (code, String.trim out, String.trim err)

let rec waitpid_eintr pid =
  try Unix.waitpid [] pid
  with Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_eintr pid

let read_fd_all fd =
  let ic = Unix.in_channel_of_descr fd in
  let s = read_all ic in
  close_in_noerr ic;
  s

let test_schedule_list_and_run_cli_json () =
  skip_unless_sqlite_returning ();
  let camavel_bin = find_camavel_bin () in
  let app_bin = find_app_bin () in
  let mdir = find_migrations_dir () in

  (* 1. In-process schedule:list and schedule:run *)
  let reg = Starter_app.Console.Schedule_kernel.build () in
  let code_l, env_l, _ =
    Camavel_cli.Cmd_schedule.run_list_in_process ~registry:reg
      ~default_tz:Camavel.Schedule.Timezone.utc ~now_raw:"2026-12-06T00:00:00Z"
      ()
  in
  Alcotest.(check int)
    "in-process schedule:list exit 0" 0
    (Camavel_cli.Exit_code.to_int code_l);
  Alcotest.(check bool) "in-process list ok=true" true env_l.ok;
  Alcotest.(check int) "in-process list schemaVersion=1" 1 env_l.schema_version;

  (* 2. Subprocess camavel schedule:list --json *)
  let rc_list, out_list, err_list =
    run_cmd camavel_bin
      [
        "schedule:list";
        "--now";
        "2026-12-06T00:00:00Z";
        "--app-bin";
        app_bin;
        "--json";
      ]
  in
  Alcotest.(check int) ("schedule:list exit 0: " ^ err_list) 0 rc_list;
  let j_list = Yojson.Safe.from_string out_list in
  let open Yojson.Safe.Util in
  Alcotest.(check int)
    "schedule:list schemaVersion=1" 1
    (member "schemaVersion" j_list |> to_int);
  Alcotest.(check bool)
    "schedule:list ok=true" true
    (member "ok" j_list |> to_bool);
  Alcotest.(check string)
    "schedule:list command" "schedule:list"
    (member "command" j_list |> to_string);
  let tasks = member "data" j_list |> member "tasks" |> to_list in
  Alcotest.(check bool)
    "starter registers >= 5 tasks" true
    (List.length tasks >= 5);
  let names = List.map (fun t -> member "name" t |> to_string) tasks in
  List.iter
    (fun expected ->
      Alcotest.(check bool) ("lists " ^ expected) true (List.mem expected names))
    [
      "framework.cache.prune_expired";
      "framework.rate_limits.prune_expired";
      "framework.sessions.prune_expired";
      "framework.auth_throttles.prune_expired";
      "framework.sanctum.prune_tokens";
    ];

  (* 3. Subprocess camavel schedule:run --now 2026-12-06T00:00:00Z --json against fresh SQLite *)
  let db_path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_cli_sched_%d.sqlite3" (Unix.getpid ()))
  in
  let db_url = "sqlite3://" ^ db_path in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun p -> if Sys.file_exists p then try Sys.remove p with _ -> ())
        [
          db_path; db_path ^ "-wal"; db_path ^ "-shm"; db_path ^ ".migrate.lock";
        ])
    (fun () ->
      let rc_m, _, err_m =
        run_cmd camavel_bin
          [
            "migrate";
            "--database-url";
            db_url;
            "--migrations-dir";
            mdir;
            "--json";
          ]
      in
      Alcotest.(check int) ("migrate exit 0: " ^ err_m) 0 rc_m;

      let rc_run1, out_run1, err_run1 =
        run_cmd camavel_bin
          [
            "schedule:run";
            "--now";
            "2026-12-06T00:00:00Z";
            "--database-url";
            db_url;
            "--app-bin";
            app_bin;
            "--json";
          ]
      in
      Alcotest.(check int) ("schedule:run #1 exit 0: " ^ err_run1) 0 rc_run1;
      let j_r1 = Yojson.Safe.from_string out_run1 in
      Alcotest.(check int)
        "schedule:run schemaVersion=1" 1
        (member "schemaVersion" j_r1 |> to_int);
      Alcotest.(check bool)
        "schedule:run #1 ok=true" true
        (member "ok" j_r1 |> to_bool);
      Alcotest.(check int)
        "schedule:run #1 executedCount=5" 5
        (member "data" j_r1 |> member "executedCount" |> to_int);
      Alcotest.(check int)
        "schedule:run #1 failedCount=0" 0
        (member "data" j_r1 |> member "failedCount" |> to_int);

      (* Second invocation on same UTC minute skips all 5 overlapping tasks *)
      let rc_run2, out_run2, err_run2 =
        run_cmd camavel_bin
          [
            "schedule:run";
            "--now";
            "2026-12-06T00:00:35Z";
            "--database-url";
            db_url;
            "--app-bin";
            app_bin;
            "--json";
          ]
      in
      Alcotest.(check int) ("schedule:run #2 exit 0: " ^ err_run2) 0 rc_run2;
      let j_r2 = Yojson.Safe.from_string out_run2 in
      Alcotest.(check int)
        "schedule:run #2 executedCount=0" 0
        (member "data" j_r2 |> member "executedCount" |> to_int);
      Alcotest.(check int)
        "schedule:run #2 skippedOverlappingCount=5" 5
        (member "data" j_r2 |> member "skippedOverlappingCount" |> to_int))

let test_schedule_work_sigterm_wakeup_and_drain () =
  skip_unless_sqlite_returning ();
  (* 1. In-process Schedule.work graceful SIGTERM wakeup < 100ms + active task drain *)
  Eio_main.run (fun stdenv ->
      Eio.Switch.run (fun sw ->
          let clock = Eio.Stdenv.clock stdenv in
          let started_p, started_r = Eio.Promise.create () in
          let completed = Atomic.make false in
          let ticks = Atomic.make 0 in
          let reg =
            Camavel.Schedule.Registry.of_list_exn
              [
                Camavel.Schedule.Task.inline ~name:"drain.check"
                  ~schedule:Camavel.Schedule.Cron.every_minute (fun e ->
                    Eio.Promise.resolve started_r ();
                    Eio.Time.sleep e.clock 0.08;
                    Atomic.set completed true;
                    Ok ());
              ]
          in
          let cfg = Camavel.Config.make_test () in
          Camavel.Env.with_live ~sw ~stdenv ~config:cfg (fun env ->
              Camavel.Shutdown.with_graceful_shutdown ~sw ~clock
                ~handle_signals:true ~drain_timeout_s:2.0 (fun shutdown ->
                  let wakeup_ms = ref 9999.0 in
                  Eio.Fiber.both
                    (fun () ->
                      Camavel.Schedule.work ~sw ~shutdown ~poll_interval_s:0.5
                        ~on_tick:(fun _ ->
                          ignore (Atomic.fetch_and_add ticks 1))
                        env reg)
                    (fun () ->
                      Eio.Promise.await started_p;
                      let t_sig = Unix.gettimeofday () in
                      Unix.kill (Unix.getpid ()) Sys.sigterm;
                      Eio.Promise.await (Camavel.Shutdown.stop_promise shutdown);
                      wakeup_ms := (Unix.gettimeofday () -. t_sig) *. 1000.0);
                  Alcotest.(check bool)
                    (Printf.sprintf "SIGTERM wakeup < 100ms (got %.2fms)"
                       !wakeup_ms)
                    true (!wakeup_ms < 100.0);
                  Alcotest.(check bool)
                    "active scheduled task drained cleanly before work exited"
                    true (Atomic.get completed);
                  Alcotest.(check int) "exactly 1 tick ran" 1 (Atomic.get ticks)))));

  (* 2. Subprocess camavel schedule:work --json SIGTERM -> exit 0 *)
  let camavel_bin = find_camavel_bin () in
  let app_bin = find_app_bin () in
  let mdir = find_migrations_dir () in
  let db_path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_cli_work_%d.sqlite3" (Unix.getpid ()))
  in
  let ready_file = db_path ^ ".ready" in
  let db_url = "sqlite3://" ^ db_path in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun p -> if Sys.file_exists p then try Sys.remove p with _ -> ())
        [
          db_path;
          db_path ^ "-wal";
          db_path ^ "-shm";
          db_path ^ ".migrate.lock";
          ready_file;
        ])
    (fun () ->
      let rc_m, _, err_m =
        run_cmd camavel_bin
          [
            "migrate";
            "--database-url";
            db_url;
            "--migrations-dir";
            mdir;
            "--json";
          ]
      in
      Alcotest.(check int) ("work migrate exit 0: " ^ err_m) 0 rc_m;

      let out_r, out_w = Unix.pipe ~cloexec:true () in
      let err_r, err_w = Unix.pipe ~cloexec:true () in
      let argv =
        [|
          camavel_bin;
          "schedule:work";
          "--poll-interval-ms";
          "50";
          "--drain-timeout";
          "5.0";
          "--ready-file";
          ready_file;
          "--database-url";
          db_url;
          "--app-bin";
          app_bin;
          "--json";
        |]
      in
      let pid = Unix.create_process camavel_bin argv Unix.stdin out_w err_w in
      Unix.close out_w;
      Unix.close err_w;
      (* Wait up to 5s for ready_file *)
      let deadline = Unix.gettimeofday () +. 5.0 in
      while
        (not (Sys.file_exists ready_file)) && Unix.gettimeofday () < deadline
      do
        Unix.sleepf 0.01
      done;
      Alcotest.(check bool)
        "schedule:work wrote ready-file" true
        (Sys.file_exists ready_file);
      (* Brief settle for first tick, then send SIGTERM *)
      Unix.sleepf 0.05;
      Unix.kill pid Sys.sigterm;
      let out_s = read_fd_all out_r in
      let err_s = read_fd_all err_r in
      let _, status = waitpid_eintr pid in
      let rc =
        match status with
        | Unix.WEXITED c -> c
        | Unix.WSIGNALED s -> 128 + s
        | Unix.WSTOPPED s -> 128 + s
      in
      Alcotest.(check int)
        ("camavel schedule:work SIGTERM exit 0 (out=" ^ out_s ^ " err=" ^ err_s
       ^ ")")
        0 rc;
      let j = Yojson.Safe.from_string (String.trim out_s) in
      let open Yojson.Safe.Util in
      Alcotest.(check int)
        "work schemaVersion=1" 1
        (member "schemaVersion" j |> to_int);
      Alcotest.(check bool) "work ok=true" true (member "ok" j |> to_bool);
      Alcotest.(check string)
        "work command" "schedule:work"
        (member "command" j |> to_string))

let test_schedule_list_in_process_errors () =
  let registry = Starter_app.Console.Schedule_kernel.build () in
  let tz = Camavel.Schedule.Timezone.utc in
  let code_bad, env_bad, _ =
    Camavel_cli.Cmd_schedule.run_list_in_process ~registry ~default_tz:tz
      ~now_raw:"not-a-timestamp" ()
  in
  Alcotest.(check int)
    "schedule:list bad --now exit 2" 2
    (Camavel_cli.Exit_code.to_int code_bad);
  Alcotest.(check bool) "schedule:list bad --now ok=false" false env_bad.ok;
  let code_ok, env_ok, human =
    Camavel_cli.Cmd_schedule.run_list_in_process ~registry ~default_tz:tz
      ~now_raw:"2026-06-01T12:00:00Z" ()
  in
  Alcotest.(check int)
    "schedule:list valid exit 0" 0
    (Camavel_cli.Exit_code.to_int code_ok);
  Alcotest.(check bool) "schedule:list valid ok" true env_ok.ok;
  let open Yojson.Safe.Util in
  Alcotest.(check bool)
    "schedule:list taskCount positive" true
    (env_ok.data |> member "taskCount" |> to_int > 0);
  Alcotest.(check bool)
    "schedule:list tasks array" true
    (match env_ok.data |> member "tasks" with `List _ -> true | _ -> false);
  Alcotest.(check bool)
    "schedule:list human lines" true
    (match human with _ :: _ -> true | [] -> false);
  let empty_registry = Camavel.Schedule.Registry.create () in
  let code_empty, env_empty, _ =
    Camavel_cli.Cmd_schedule.run_list_in_process ~registry:empty_registry
      ~default_tz:tz ~now_raw:"2026-06-01T12:00:00Z" ()
  in
  Alcotest.(check int)
    "empty schedule:list exit 0" 0
    (Camavel_cli.Exit_code.to_int code_empty);
  Alcotest.(check int)
    "empty schedule:list taskCount" 0
    (env_empty.data |> member "taskCount" |> to_int)

let test_schedule_cli_argv_parsing () =
  let empty () = Camavel.Schedule.Registry.create () in
  let tick args =
    let argv = Array.of_list ("app" :: "--camavel-schedule-run" :: args) in
    Camavel.Schedule_cli.run_tick_from_argv ~argv ~build_registry:empty ()
  in
  let work args =
    let argv = Array.of_list ("app" :: "--camavel-schedule-work" :: args) in
    Camavel.Schedule_cli.run_work_from_argv ~argv ~build_registry:empty ()
  in
  let list args =
    let argv = Array.of_list ("app" :: "--camavel-schedule-list" :: args) in
    Camavel.Schedule_cli.run_list_from_argv ~argv ~build_registry:empty ()
  in
  Alcotest.(check int)
    "tick bad concurrency" 2
    (tick [ "--max-concurrency"; "0" ]);
  Alcotest.(check int)
    "tick bad now" 2
    (tick [ "--now"; "not-a-time"; "--json" ]);
  Alcotest.(check int)
    "tick invalid database url" 3
    (tick [ "--database-url"; "mysql://u:p@h/db" ]);
  Alcotest.(check int)
    "work bad poll interval" 2
    (work [ "--poll-interval-ms"; "1"; "--json" ]);
  Alcotest.(check int)
    "work bad drain timeout" 2
    (work [ "--drain-timeout"; "0" ]);
  Alcotest.(check int)
    "work bad max concurrency" 2
    (work [ "--max-concurrency"; "x" ]);
  Alcotest.(check int)
    "work invalid database url" 3
    (work [ "--database-url"; "mysql://u:p@h/db"; "--json" ]);
  Alcotest.(check int)
    "list invalid now" 2
    (list [ "--now"; "2026-13-40T00:00:00Z"; "--json" ]);
  Alcotest.(check int)
    "list empty registry" 0
    (list [ "--now"; "2026-06-01T12:00:00Z"; "--json" ])

let test_schedule_tick_guards () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let clock = stdenv#clock in
  let cfg = Camavel.Config.make_test () in
  let db = Camavel_db.Pool.make_mock ~dialect:Camavel_db.Dialect.Sqlite () in
  let mail = Camavel.Mail.Fake.service (Camavel.Mail.Fake.make ~clock ()) in
  let storage =
    Camavel.Storage.Fake.service (Camavel.Storage.Fake.make ~clock ())
  in
  let env =
    Camavel.Env.make ~config:cfg ~clock ~fs:stdenv#fs
      ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
      ~executor_pool:
        (Eio.Executor_pool.create ~sw ~domain_count:1
           (Eio.Stdenv.domain_mgr stdenv))
      ~db
      ~sessions:(Camavel_http.Session.Store.in_memory ())
      ~mail ~storage
      ~local_cache:(Camavel.Cache.in_memory ~clock ())
      ~cache:(Camavel.Cache.in_memory ~clock ())
      ~rate_limiter:(Camavel_http.Rate_limit.Store.in_memory ~clock ())
      ~telemetry:(Camavel.Telemetry.create ~clock ~config:cfg ())
      ()
  in
  let registry = Camavel.Schedule.Registry.create () in
  let code_bad_now, env_bad_now, _ =
    Camavel_cli.Cmd_schedule.run_tick_in_process ~env ~registry
      ~now_raw:"not-a-time" ()
  in
  Alcotest.(check int)
    "schedule:run bad now exit 2" 2
    (Camavel_cli.Exit_code.to_int code_bad_now);
  Alcotest.(check bool) "schedule:run bad now ok=false" false env_bad_now.ok;
  let code_bad_conc, env_bad_conc, _ =
    Camavel_cli.Cmd_schedule.run_tick_in_process ~env ~registry
      ~max_concurrency:0 ()
  in
  Alcotest.(check int)
    "schedule:run zero concurrency exit 2" 2
    (Camavel_cli.Exit_code.to_int code_bad_conc);
  Alcotest.(check bool)
    "schedule:run zero concurrency ok=false" false env_bad_conc.ok;
  let code_empty, env_empty, human =
    Camavel_cli.Cmd_schedule.run_tick_in_process ~env ~registry
      ~now_raw:"2026-06-01T12:00:00Z" ()
  in
  Alcotest.(check int)
    "schedule:run empty registry exit 0" 0
    (Camavel_cli.Exit_code.to_int code_empty);
  Alcotest.(check bool) "schedule:run empty registry ok" true env_empty.ok;
  Alcotest.(check bool)
    "schedule:run human lines" true
    (match human with _ :: _ -> true | [] -> false)

let () =
  Alcotest.run "test_cli_schedule"
    [
      ( "Schedule_cli_envelopes_and_sigterm",
        [
          Alcotest.test_case
            "schedule:list and schedule:run schemaVersion 1 JSON envelopes"
            `Quick test_schedule_list_and_run_cli_json;
          Alcotest.test_case
            "schedule:work SIGTERM wakeup < 100ms, active task drain, and exit \
             0"
            `Quick test_schedule_work_sigterm_wakeup_and_drain;
          Alcotest.test_case
            "schedule:list in-process errors and empty registry" `Quick
            test_schedule_list_in_process_errors;
          Alcotest.test_case "schedule:run argument guards and empty registry"
            `Quick test_schedule_tick_guards;
          Alcotest.test_case "schedule CLI argv parsing guards" `Quick
            test_schedule_cli_argv_parsing;
        ] );
    ]
