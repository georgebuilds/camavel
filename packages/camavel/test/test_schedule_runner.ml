module Schedule = Camavel.Schedule
module Cron = Schedule.Cron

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

let is_pg_url s =
  let t = String.lowercase_ascii (String.trim s) in
  String.starts_with ~prefix:"postgres://" t
  || String.starts_with ~prefix:"postgresql://" t

let pg_url_opt () =
  let rec pick = function
    | [] -> None
    | k :: rest -> (
        match Sys.getenv_opt k with
        | Some u when is_pg_url u -> Some (String.trim u)
        | _ -> pick rest)
  in
  pick [ "TEST_DATABASE_URL"; "DATABASE_URL"; "CAMAVEL_TEST_PG_URL" ]

let seq_counter = Atomic.make 0

let next_uid () =
  let n = Atomic.fetch_and_add seq_counter 1 + 1 in
  Printf.sprintf "%d_%d_%d" (Unix.getpid ())
    (int_of_float (Unix.gettimeofday () *. 1000.0) mod 1_000_000)
    n

let skip_sqlite_returning label =
  Printf.eprintf
    "SKIP: %s omits SQLite coverage because linked SQLite %s is older than %s \
     (RETURNING is required)\n\
     %!"
    label
    (Camavel_db.Pool.sqlite_version ())
    Camavel_db.Pool.sqlite_minimum_version

let with_migrated_sqlite f =
  let path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_sched_runner_%s.sqlite3" (next_uid ()))
  in
  let url = "sqlite3://" ^ path in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun p -> if Sys.file_exists p then try Sys.remove p with _ -> ())
        [ path; path ^ "-wal"; path ^ "-shm"; path ^ ".migrate.lock" ])
    (fun () ->
      Eio_main.run @@ fun stdenv ->
      Eio.Switch.run @@ fun sw ->
      let mdir = find_migrations_dir () in
      let _ =
        Result.get_ok
          (Camavel_migrations.Runner.up ~sw
             ~env:(stdenv :> Caqti_eio.stdenv)
             ~database_url:(Uri.of_string url)
             ~config:
               {
                 Camavel_migrations.Runner.default_config with
                 migrations_dir = mdir;
               })
      in
      let cfg = Camavel.Config.make_test ~database_url:url () in
      Camavel.Env.with_live ~sw ~stdenv ~config:cfg (fun env ->
          Fun.protect
            ~finally:(fun () -> Camavel_db.Pool.drain env.db ~timeout_s:2.0)
            (fun () -> f ~dialect_name:"sqlite" ~db_url:url env)))

let with_migrated_pg_opt f =
  match pg_url_opt () with
  | None -> ()
  | Some base_url ->
      let base_uri = Uri.of_string base_url in
      let admin_conninfo = Camavel_db.Pool.Admin.pg_conninfo_of_uri base_uri in
      let db_name = "camavel_sched_" ^ next_uid () in
      Result.get_ok
        (Camavel_db.Pool.Admin.pg_exec ~conninfo:admin_conninfo
           (Printf.sprintf "CREATE DATABASE %s" db_name));
      let db_url = Uri.with_path base_uri ("/" ^ db_name) |> Uri.to_string in
      Fun.protect
        ~finally:(fun () ->
          ignore
            (Camavel_db.Pool.Admin.pg_exec ~conninfo:admin_conninfo
               (Printf.sprintf
                  "SELECT pg_terminate_backend(pid) FROM pg_stat_activity \
                   WHERE datname = '%s' AND pid <> pg_backend_pid()"
                  db_name));
          ignore
            (Camavel_db.Pool.Admin.pg_exec ~conninfo:admin_conninfo
               (Printf.sprintf "DROP DATABASE IF EXISTS %s" db_name)))
        (fun () ->
          Eio_main.run @@ fun stdenv ->
          Eio.Switch.run @@ fun sw ->
          let mdir = find_migrations_dir () in
          let _ =
            Result.get_ok
              (Camavel_migrations.Runner.up ~sw
                 ~env:(stdenv :> Caqti_eio.stdenv)
                 ~database_url:(Uri.of_string db_url)
                 ~config:
                   {
                     Camavel_migrations.Runner.default_config with
                     migrations_dir = mdir;
                   })
          in
          let cfg = Camavel.Config.make_test ~database_url:db_url () in
          Camavel.Env.with_live ~sw ~stdenv ~config:cfg (fun env ->
              Fun.protect
                ~finally:(fun () -> Camavel_db.Pool.drain env.db ~timeout_s:2.0)
                (fun () -> f ~dialect_name:"postgres" ~db_url env)))

let run_both_dialects f =
  if Camavel_db.Pool.sqlite_version_supported () then with_migrated_sqlite f
  else skip_sqlite_returning "Schedule runner SQLite coverage";
  with_migrated_pg_opt f

let ptime_of s =
  match Ptime.of_rfc3339 s with
  | Ok (pt, _, _) -> pt
  | Error _ -> failwith ("Bad RFC3339: " ^ s)

let count_jobs pool queue =
  let req =
    Caqti_request.Infix.(
      (Caqti_type.string ->! Caqti_type.int)
      @@ "SELECT COUNT(*) FROM jobs WHERE queue = ?")
  in
  Camavel_db.Query.On_pool.find pool req queue

let make_ping_spec queue =
  Camavel_db.Jobs.make_spec ~name:"sched.test.ping" ~queue
    ~contract:Camavel_shared.Contract.string
    ~encode_json:(fun s -> `String s)
    ~decode_json:(function `String s -> Ok s | _ -> Error "expected string")
    ~handler:(fun _ _ -> Ok ())
    ()

let test_inline_and_job_dispatch () =
  run_both_dialects (fun ~dialect_name ~db_url env ->
      let ran_ok = Atomic.make 0 in
      let ping_spec = make_ping_spec "sched_q" in
      let reg =
        Schedule.Registry.of_list_exn
          [
            Schedule.Task.inline ~name:"task.ok" ~schedule:Cron.every_minute
              (fun _ ->
                ignore (Atomic.fetch_and_add ran_ok 1);
                Ok ());
            Schedule.Task.inline ~name:"task.fail" ~schedule:Cron.every_minute
              (fun _ -> Error "intentional failure");
            Schedule.Task.inline ~name:"task.timeout" ~timeout_s:0.05
              ~schedule:Cron.every_minute (fun e ->
                Eio.Time.sleep e.clock 0.5;
                Ok ());
            Schedule.Task.job ~name:"task.enqueue" ~schedule:Cron.every_minute
              ping_spec (fun ~now -> Ptime.to_rfc3339 ~tz_offset_s:0 now);
          ]
      in
      let now = ptime_of "2026-12-06T12:00:00Z" in
      (* On PostgreSQL 16, verify pg_notify('camavel_jobs', 'sched_q') arrives *)
      let pg_notified = ref false in
      let run_tick () = Schedule.run_due env reg ~now () in
      let report =
        if String.equal dialect_name "postgres" then
          let conninfo =
            Camavel_db.Pool.Admin.pg_conninfo_of_uri (Uri.of_string db_url)
          in
          let conn = new Postgresql.connection ~conninfo () in
          Fun.protect
            ~finally:(fun () -> conn#finish)
            (fun () ->
              ignore (conn#exec "LISTEN camavel_jobs");
              let r = run_tick () in
              let deadline = Unix.gettimeofday () +. 2.0 in
              while (not !pg_notified) && Unix.gettimeofday () < deadline do
                conn#consume_input;
                match conn#notifies with
                | Some n when String.equal n.extra "sched_q" ->
                    pg_notified := true
                | Some _ -> ()
                | None -> Unix.sleepf 0.01
              done;
              r)
        else run_tick ()
      in
      Alcotest.(check int) (dialect_name ^ " ran_ok=1") 1 (Atomic.get ran_ok);
      Alcotest.(check int) (dialect_name ^ " due_count=4") 4 report.due_count;
      Alcotest.(check int)
        (dialect_name ^ " executed_count=1")
        1 report.executed_count;
      Alcotest.(check int)
        (dialect_name ^ " enqueued_count=1")
        1 report.enqueued_count;
      Alcotest.(check int)
        (dialect_name ^ " failed_count=2 (fail+timeout)")
        2 report.failed_count;
      Alcotest.(check int)
        (dialect_name ^ " jobs row inserted")
        1
        (count_jobs env.db "sched_q");
      if String.equal dialect_name "postgres" then
        Alcotest.(check bool)
          "PG pg_notify('camavel_jobs', 'sched_q') received" true !pg_notified;
      let find_status name =
        (List.find
           (fun (o : Schedule.task_outcome) -> String.equal o.task_name name)
           report.outcomes)
          .status
      in
      Alcotest.(check bool)
        "task.timeout produced Timed_out" true
        (match find_status "task.timeout" with
        | Timed_out _ -> true
        | _ -> false);
      Alcotest.(check bool)
        "task.fail produced Failed" true
        (match find_status "task.fail" with Failed _ -> true | _ -> false);
      Alcotest.(check bool)
        "task.enqueue produced Enqueued" true
        (match find_status "task.enqueue" with
        | Enqueued id when id > 0L -> true
        | _ -> false))

let test_multi_instance_overlap_and_recovery () =
  run_both_dialects (fun ~dialect_name ~db_url:_ env ->
      (* 1. Simultaneous race between two scheduler instances on the same minute *)
      let exec_count = Atomic.make 0 in
      let reg =
        Schedule.Registry.of_list_exn
          [
            Schedule.Task.inline ~name:"billing.rollup"
              ~schedule:Cron.every_minute
              ~overlap:(Without_overlapping { lease_s = 300 })
              (fun e ->
                ignore (Atomic.fetch_and_add exec_count 1);
                Eio.Time.sleep e.clock 0.05;
                Ok ());
          ]
      in
      let slot1 = ptime_of "2026-12-06T12:05:00Z" in
      let r_a, r_b =
        Eio.Fiber.pair
          (fun () -> Schedule.run_due env reg ~owner_id:"inst-a" ~now:slot1 ())
          (fun () -> Schedule.run_due env reg ~owner_id:"inst-b" ~now:slot1 ())
      in
      Alcotest.(check int)
        (dialect_name ^ " simultaneous race executes once")
        1 (Atomic.get exec_count);
      Alcotest.(check int)
        (dialect_name ^ " total executed=1")
        1
        (r_a.executed_count + r_b.executed_count);
      Alcotest.(check int)
        (dialect_name ^ " total skipped_overlapping=1")
        1
        (r_a.skipped_overlapping_count + r_b.skipped_overlapping_count);

      (* 2. Staggered same-minute race after fast completion *)
      let r_late =
        Schedule.run_due env reg ~owner_id:"inst-c"
          ~now:(ptime_of "2026-12-06T12:05:45Z")
          ()
      in
      Alcotest.(check int)
        (dialect_name ^ " staggered same-minute does not re-execute")
        1 (Atomic.get exec_count);
      Alcotest.(check int)
        (dialect_name ^ " staggered skipped_overlapping=1")
        1 r_late.skipped_overlapping_count;

      (* 3. Cross-minute overlap prevention while active lease is held *)
      let started_p, started_r = Eio.Promise.create () in
      let release_p, release_r = Eio.Promise.create () in
      let slow_count = Atomic.make 0 in
      let slow_reg =
        Schedule.Registry.of_list_exn
          [
            Schedule.Task.inline ~name:"slow.report" ~schedule:Cron.every_minute
              ~overlap:(Without_overlapping { lease_s = 300 })
              (fun _ ->
                ignore (Atomic.fetch_and_add slow_count 1);
                Eio.Promise.resolve started_r ();
                Eio.Promise.await release_p;
                Ok ());
          ]
      in
      let slow_r1, slow_r2 =
        Eio.Fiber.pair
          (fun () ->
            Schedule.run_due env slow_reg ~owner_id:"slow-a"
              ~now:(ptime_of "2026-12-06T12:10:00Z")
              ())
          (fun () ->
            Eio.Promise.await started_p;
            let r =
              Schedule.run_due env slow_reg ~owner_id:"slow-b"
                ~now:(ptime_of "2026-12-06T12:11:00Z")
                ()
            in
            Eio.Promise.resolve release_r ();
            r)
      in
      Alcotest.(check int)
        (dialect_name ^ " slow task executed once across overlap")
        1 (Atomic.get slow_count);
      Alcotest.(check int)
        (dialect_name ^ " slow_r1 executed=1")
        1 slow_r1.executed_count;
      Alcotest.(check int)
        (dialect_name ^ " slow_r2 skipped_overlapping=1")
        1 slow_r2.skipped_overlapping_count;

      (* 4. Crash recovery after an expired lease *)
      let insert_stale_req =
        match Camavel_db.Pool.dialect env.db with
        | Camavel_db.Dialect.Postgres ->
            Caqti_request.Infix.(
              (Caqti_type.(t4 string string string string) ->. Caqti_type.unit)
              @@ "INSERT INTO scheduler_leases (task_name, owner_id, \
                  leased_until, last_run_at, last_status) VALUES (?, ?, \
                  ?::text::timestamptz, ?::text::timestamptz, 'running')")
        | Camavel_db.Dialect.Sqlite ->
            Caqti_request.Infix.(
              (Caqti_type.(t4 string string string string) ->. Caqti_type.unit)
              @@ "INSERT INTO scheduler_leases (task_name, owner_id, \
                  leased_until, last_run_at, last_status) VALUES (?, ?, ?, ?, \
                  'running')")
      in
      Camavel_db.Query.On_pool.exec env.db insert_stale_req
        ( "crashed.job",
          "dead-host:999:deadbeef",
          "2026-12-06T12:15:30.000000Z",
          "2026-12-06T12:15:00.000000Z" );
      let recovered = Atomic.make 0 in
      let crash_reg =
        Schedule.Registry.of_list_exn
          [
            Schedule.Task.inline ~name:"crashed.job" ~schedule:Cron.every_minute
              ~overlap:(Without_overlapping { lease_s = 30 })
              (fun _ ->
                ignore (Atomic.fetch_and_add recovered 1);
                Ok ());
          ]
      in
      (* Still leased at 12:15:15 -> skipped *)
      let r_still_leased =
        Schedule.run_due env crash_reg ~owner_id:"live-1"
          ~now:(ptime_of "2026-12-06T12:15:15Z")
          ()
      in
      Alcotest.(check int)
        (dialect_name ^ " active lease not stolen")
        1 r_still_leased.skipped_overlapping_count;
      (* After lease expired at 12:16:00 -> recovered! *)
      let r_recovered =
        Schedule.run_due env crash_reg ~owner_id:"live-2"
          ~now:(ptime_of "2026-12-06T12:16:00Z")
          ()
      in
      Alcotest.(check int)
        (dialect_name ^ " expired crash lease recovered")
        1 (Atomic.get recovered);
      Alcotest.(check int)
        (dialect_name ^ " recovery executed_count=1")
        1 r_recovered.executed_count;
      let read_expiry () =
        let req =
          match Camavel_db.Pool.dialect env.db with
          | Postgres ->
              Caqti_request.Infix.(
                (Caqti_type.unit ->! Caqti_type.float)
                @@ "SELECT EXTRACT(EPOCH FROM leased_until)::float8 FROM \
                    scheduler_leases WHERE task_name = 'waiting'")
          | Sqlite ->
              Caqti_request.Infix.(
                (Caqti_type.unit ->! Caqti_type.float)
                @@ "SELECT (julianday(leased_until) - 2440587.5) * 86400.0 \
                    FROM scheduler_leases WHERE task_name = 'waiting'")
        in
        Camavel_db.Query.On_pool.find env.db req ()
      in
      let initial = ref 0. and renewed = ref 0. in
      let queued =
        Schedule.Registry.of_list_exn
          [
            Schedule.Task.inline ~name:"first" ~schedule:Cron.every_minute
              (fun e ->
                Eio.Time.sleep e.clock 0.15;
                Ok ());
            Schedule.Task.inline ~name:"waiting" ~schedule:Cron.every_minute
              ~overlap:(Without_overlapping { lease_s = 5 })
              (fun e ->
                initial := read_expiry ();
                Eio.Time.sleep e.clock 2.1;
                renewed := read_expiry ();
                Ok ());
          ]
      in
      ignore (Schedule.run_due env queued ~max_concurrency:1 ~now:slot1 ());
      let rename source target =
        Caqti_request.Infix.(
          (Caqti_type.unit ->. Caqti_type.unit) ~oneshot:true
          @@ Printf.sprintf "ALTER TABLE %s RENAME TO %s" source target)
      in
      let req = rename "scheduler_leases" "missing_leases" in
      let interrupted =
        Schedule.Registry.of_list_exn
          [
            Schedule.Task.inline ~name:"interrupted" ~schedule:Cron.every_minute
              ~overlap:(Without_overlapping { lease_s = 5 })
              (fun e ->
                (* The first renewal, after 1.7 seconds, fails. *)
                Camavel_db.Query.On_pool.exec e.db req ();
                Eio.Time.sleep e.clock 2.0;
                Camavel_db.Query.On_pool.exec e.db
                  (rename "missing_leases" "scheduler_leases")
                  ();
                Eio.Time.sleep e.clock 0.7;
                Ok ());
          ]
      in
      let kept = Schedule.run_due env interrupted ~now:slot1 () in
      Alcotest.(check (pair int int))
        "one failed renewal does not cancel the task" (1, 0)
        (kept.executed_count, kept.failed_count);
      Camavel_db.Query.On_pool.exec env.db req ();
      let failed = Schedule.run_due env reg ~now:slot1 () in
      Alcotest.(check (triple bool bool int))
        "age, renewal and failed claims" (true, true, 1)
        ( !initial > Ptime.to_float_s slot1 +. 5.1,
          !renewed > !initial,
          failed.failed_count ))

(* A clock that tests can move forward by whole minutes. *)
module Shifted_clock = struct
  type t = { real : float Eio.Time.clock_ty Eio.Resource.t; shift : float ref }
  type time = float

  let now t = Eio.Time.now t.real +. !(t.shift)
  let sleep_until t at = Eio.Time.sleep_until t.real (at -. !(t.shift))
end

let shifted_clock real shift : float Eio.Time.clock_ty Eio.Resource.t =
  Eio.Resource.T
    ({ Shifted_clock.real; shift }, Eio.Time.Pi.clock (module Shifted_clock))

let test_ticks_run_concurrently () =
  run_both_dialects (fun ~dialect_name ~db_url:_ env ->
      let shift = ref 0.0 in
      let env =
        { env with Camavel.Env.clock = shifted_clock env.clock shift }
      in
      let release, resolve_release = Eio.Promise.create () in
      let long_starts = ref 0 and exclusive_starts = ref 0 and quick = ref 0 in
      let inline = Schedule.Task.inline ~schedule:Cron.every_minute in
      let reg =
        Schedule.Registry.of_list_exn
          [
            inline ~name:"long.allowed" ~timeout_s:3600.0 (fun _ ->
                incr long_starts;
                Eio.Promise.await release;
                Ok ());
            inline ~name:"long.exclusive" ~timeout_s:3600.0
              ~overlap:(Schedule.Without_overlapping { lease_s = 7200 })
              (fun _ ->
                incr exclusive_starts;
                Eio.Promise.await release;
                Ok ());
            inline ~name:"quick" (fun _ ->
                incr quick;
                Ok ());
          ]
      in
      let skipped = ref 0 and ticks = ref 0 in
      let wait what pred =
        let rec loop n =
          if not (pred ()) then
            if n = 0 then Alcotest.failf "%s: timed out: %s" dialect_name what
            else (
              Eio.Time.sleep env.clock 0.01;
              loop (n - 1))
        in
        loop 500
      in
      Eio.Switch.run @@ fun sw ->
      Camavel.Shutdown.with_graceful_shutdown ~sw ~clock:env.clock
        ~handle_signals:false ~drain_timeout_s:5.0
      @@ fun shutdown ->
      Eio.Fiber.both
        (fun () ->
          Schedule.work ~sw ~shutdown ~poll_interval_s:0.01 ~max_concurrency:4
            ~on_tick:(fun _ -> incr ticks)
            ~on_task_outcome:(fun o ->
              if o.status = Schedule.Skipped_overlapping then incr skipped)
            env reg)
        (fun () ->
          wait "first tick" (fun () ->
              !quick = 1 && !long_starts = 1 && !exclusive_starts = 1);
          shift := !shift +. 60.0;
          wait "second tick starts while the first one is running" (fun () ->
              !quick = 2 && !long_starts = 2);
          Alcotest.(check int)
            "exclusive task does not overlap" 1 !exclusive_starts;
          Alcotest.(check int) "overlap is reported" 1 !skipped;
          Alcotest.(check int) "no tick finished yet" 0 !ticks;
          Eio.Promise.resolve resolve_release ();
          Camavel.Shutdown.trigger shutdown);
      Alcotest.(check int) "shutdown waits for both ticks" 2 !ticks)

let test_task_and_registry_validation () =
  let task ?(name = "valid.task") ?timeout_s ?overlap () =
    Schedule.Task.inline ~name ?timeout_s ?overlap ~schedule:Cron.every_minute
      (fun _ -> Ok ())
  in
  let raises label f =
    match f () with
    | _ -> Alcotest.fail (label ^ " was accepted")
    | exception Invalid_argument _ -> ()
  in
  raises "empty task name" (fun () -> task ~name:"" ());
  raises "uppercase task name" (fun () -> task ~name:"Valid.Task" ());
  raises "dash-leading task name" (fun () -> task ~name:"-valid" ());
  raises "slash task name" (fun () -> task ~name:"valid/task" ());
  raises "long task name" (fun () -> task ~name:(String.make 129 'a') ());
  raises "zero timeout" (fun () -> task ~timeout_s:0.0 ());
  raises "nan timeout" (fun () -> task ~timeout_s:Float.nan ());
  raises "small lease" (fun () ->
      task ~overlap:(Schedule.Without_overlapping { lease_s = 4 }) ());
  raises "large lease" (fun () ->
      task ~overlap:(Schedule.Without_overlapping { lease_s = 86_401 }) ());
  let base = task () in
  let overlapping = Schedule.Task.without_overlapping ~lease_s:120 base in
  (match overlapping.Schedule.Task.overlap with
  | Schedule.Without_overlapping { lease_s = 120 } -> ()
  | _ -> Alcotest.fail "without_overlapping did not set policy");
  let allowed = Schedule.Task.allow_overlap overlapping in
  (match allowed.Schedule.Task.overlap with
  | Schedule.Allow_overlap -> ()
  | _ -> Alcotest.fail "allow_overlap did not set policy");
  let registry = Schedule.Registry.create () in
  (match Schedule.Registry.register registry base with
  | Ok () -> ()
  | Error _ -> Alcotest.fail "first task registration failed");
  (match Schedule.Registry.register registry base with
  | Error (`Duplicate_task "valid.task") -> ()
  | _ -> Alcotest.fail "duplicate task registration accepted");
  raises "register_exn duplicate" (fun () ->
      Schedule.Registry.register_exn registry base);
  (match Schedule.Registry.list registry with
  | [ t ] -> Alcotest.(check string) "registry task name" "valid.task" t.name
  | _ -> Alcotest.fail "registry list mismatch");
  (match Schedule.Registry.find registry "valid.task" with
  | Some _ -> ()
  | None -> Alcotest.fail "registry find missed task");
  Alcotest.(check bool)
    "registry find missing" true
    (Schedule.Registry.find registry "missing.task" = None)

let () =
  Alcotest.run "test_schedule_runner"
    [
      ( "Inline_and_job_dispatch",
        [
          Alcotest.test_case
            "bounded inline timeout, failure isolation, and transactional \
             Jobs.enqueue + pg_notify"
            `Quick test_inline_and_job_dispatch;
        ] );
      ( "Multi_instance_overlap_and_recovery",
        [
          Alcotest.test_case
            "simultaneous race, same-minute dedup, cross-minute overlap guard, \
             and crash lease recovery"
            `Quick test_multi_instance_overlap_and_recovery;
          Alcotest.test_case "a long task does not delay later minutes" `Quick
            test_ticks_run_concurrently;
          Alcotest.test_case "task and registry validation" `Quick
            test_task_and_registry_validation;
        ] );
    ]
