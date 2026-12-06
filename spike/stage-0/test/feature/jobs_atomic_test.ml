open App.Framework

let pg_url_ref =
  ref "postgresql://postgres:postgres@127.0.0.1:5432/laravel_ml_gate2"

let sqlite_path_ref = ref "/tmp/laravel_ml_gate2.sqlite3"

let author_uuid = "00000000-0000-4000-8000-000000000077"
let post_uuid n = Printf.sprintf "20000000-0000-4000-8000-%012d" n

let must_id f s =
  match f s with
  | Ok v -> v
  | Error msg -> Alcotest.fail msg

let insert_user_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(t3 string string string) ->. Caqti_type.unit)
    ~oneshot:true
    "INSERT INTO users (id, email, password_hash) VALUES (?::uuid, ?, ?) \
     ON CONFLICT (id) DO NOTHING"

let insert_user_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t3 string string string) ->. Caqti_type.unit)
    ~oneshot:true
    "INSERT OR IGNORE INTO users (id, email, password_hash) VALUES (?, ?, ?)"

let insert_post_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(t5 string string string string string) ->. Caqti_type.unit)
    "INSERT INTO posts (id, team_slug, author_id, slug, title, body) \
     VALUES (?::uuid, 'acme', ?::uuid, ?, ?, ?)"

let insert_post_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t5 string string string string string) ->. Caqti_type.unit)
    "INSERT INTO posts (id, team_slug, author_id, slug, title, body) \
     VALUES (?, 'acme', ?, ?, ?, ?)"

let clear_all_req =
  [
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit) "DELETE FROM jobs";
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
      "DELETE FROM failed_jobs";
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
      "DELETE FROM posts";
  ]

let count_posts_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
    "SELECT count(*) FROM posts"

let count_jobs_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
    "SELECT count(*) FROM jobs"

let count_failed_jobs_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
    "SELECT count(*) FROM failed_jobs"

let last_failed_error_req =
  Caqti_request.Infix.(Caqti_type.unit ->? Caqti_type.string)
    "SELECT last_error FROM failed_jobs ORDER BY id DESC LIMIT 1"

let pragma_journal_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.string)
    ~oneshot:true "PRAGMA journal_mode"

let pragma_fk_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
    ~oneshot:true "PRAGMA foreign_keys"

let pragma_busy_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
    ~oneshot:true "PRAGMA busy_timeout"

let seed_and_clear pool =
  ignore
    (Db.transaction pool (fun tx ->
       List.iter (fun r -> Db.exec tx r ()) clear_all_req;
       (match Db.Tx.dialect tx with
        | Db.Postgres ->
            Db.exec tx insert_user_pg_req
              (author_uuid, "jobs@camavel.local", "hash")
        | Db.Sqlite ->
            Db.exec tx insert_user_sqlite_req
              (author_uuid, "jobs@camavel.local", "hash"));
       Ok ()))

let insert_post tx ~id ~slug ~title =
  match Db.Tx.dialect tx with
  | Db.Postgres ->
      Db.exec tx insert_post_pg_req (id, author_uuid, slug, title, "body")
  | Db.Sqlite ->
      Db.exec tx insert_post_sqlite_req (id, author_uuid, slug, title, "body")

let run_four_atomic_paths ~label ~clock pool =
  seed_and_clear pool;
  let author_id = must_id Shared.Ids.User_id.of_string author_uuid in

  (* 1. Ok commits both post and job *)
  let pid1_s = post_uuid 1 in
  let pid1 = must_id Shared.Ids.Post_id.of_string pid1_s in
  let r_ok =
    Db.transaction pool (fun tx ->
      insert_post tx ~id:pid1_s ~slug:"atomic-ok" ~title:"Atomic Ok";
      ignore
        (Jobs.enqueue tx App.Jobs.Notify_post_published.spec
           { post_id = pid1; author_id; version = 1l });
      Ok ())
  in
  Alcotest.(check bool) (label ^ ": Ok commits") true (r_ok = Ok ());
  Alcotest.(check int) (label ^ ": 1 post after Ok") 1
    (Option.value (Db.query_find_opt pool count_posts_req ()) ~default:(-1));
  Alcotest.(check int) (label ^ ": 1 job after Ok") 1
    (Option.value (Db.query_find_opt pool count_jobs_req ()) ~default:(-1));

  (* 2. Domain Error after both writes rolls back both *)
  let pid2_s = post_uuid 2 in
  let pid2 = must_id Shared.Ids.Post_id.of_string pid2_s in
  let r_err =
    Db.transaction pool (fun tx ->
      insert_post tx ~id:pid2_s ~slug:"atomic-err" ~title:"Atomic Err";
      ignore
        (Jobs.enqueue tx App.Jobs.Notify_post_published.spec
           { post_id = pid2; author_id; version = 1l });
      Error `Abort)
  in
  Alcotest.(check bool) (label ^ ": Error returned") true (r_err = Error `Abort);
  Alcotest.(check int) (label ^ ": still 1 post after Error") 1
    (Option.value (Db.query_find_opt pool count_posts_req ()) ~default:(-1));
  Alcotest.(check int) (label ^ ": still 1 job after Error") 1
    (Option.value (Db.query_find_opt pool count_jobs_req ()) ~default:(-1));

  (* 3. Exception after both writes rolls back both *)
  let pid3_s = post_uuid 3 in
  let pid3 = must_id Shared.Ids.Post_id.of_string pid3_s in
  (try
     ignore
       (Db.transaction pool (fun tx ->
          insert_post tx ~id:pid3_s ~slug:"atomic-exn" ~title:"Atomic Exn";
          ignore
            (Jobs.enqueue tx App.Jobs.Notify_post_published.spec
               { post_id = pid3; author_id; version = 1l });
          failwith "rollback_both"))
   with Failure _ -> ());
  Alcotest.(check int) (label ^ ": still 1 post after exception") 1
    (Option.value (Db.query_find_opt pool count_posts_req ()) ~default:(-1));
  Alcotest.(check int) (label ^ ": still 1 job after exception") 1
    (Option.value (Db.query_find_opt pool count_jobs_req ()) ~default:(-1));

  (* 4. Fiber cancellation between post insert and Jobs.enqueue rolls back post *)
  let pid4_s = post_uuid 4 in
  let pid4 = must_id Shared.Ids.Post_id.of_string pid4_s in
  (try
     Eio.Switch.run (fun cancel_sw ->
       let inserted, resolve_inserted = Eio.Promise.create () in
       Eio.Fiber.fork ~sw:cancel_sw (fun () ->
         Eio.Promise.await inserted;
         Eio.Time.sleep clock 0.002;
         Eio.Switch.fail cancel_sw Exit);
       ignore
         (Db.transaction pool (fun tx ->
            insert_post tx ~id:pid4_s ~slug:"atomic-cancel"
              ~title:"Atomic Cancel";
            Eio.Promise.resolve resolve_inserted ();
            Eio.Time.sleep clock 0.05;
            ignore
              (Jobs.enqueue tx App.Jobs.Notify_post_published.spec
                 { post_id = pid4; author_id; version = 1l });
            Ok ())))
   with Exit -> ());
  Alcotest.(check int) (label ^ ": still 1 post after cancellation") 1
    (Option.value (Db.query_find_opt pool count_posts_req ()) ~default:(-1));
  Alcotest.(check int) (label ^ ": still 1 job after cancellation") 1
    (Option.value (Db.query_find_opt pool count_jobs_req ()) ~default:(-1))

let test_g2_8_sqlite_pragmas_atomic_and_concurrent_claims () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let uri = Uri.of_string ("sqlite3://" ^ !sqlite_path_ref) in
  let cfg =
    Db.default_config ~max_size:4 ~application_name:"camavel_sqlite_g2_8" uri
  in
  Db.Pool.with_pool ~sw ~clock ~stdenv:(env :> Eio_unix.Stdenv.base) ~config:cfg
    (fun pool ->
      let jmode =
        Option.value (Db.query_find_opt pool pragma_journal_req ()) ~default:""
      in
      let fk =
        Option.value (Db.query_find_opt pool pragma_fk_req ()) ~default:0
      in
      let busy =
        Option.value (Db.query_find_opt pool pragma_busy_req ()) ~default:0
      in
      Printf.printf
        "[G2-8 SQLite] journal_mode=%s foreign_keys=%d busy_timeout=%d\n%!"
        jmode fk busy;
      Alcotest.(check string) "SQLite journal_mode = wal" "wal"
        (String.lowercase_ascii jmode);
      Alcotest.(check int) "SQLite foreign_keys = 1" 1 fk;
      Alcotest.(check int) "SQLite busy_timeout = 5000" 5000 busy;

      run_four_atomic_paths ~label:"SQLite 3" ~clock pool;

      (* SQLite 3 concurrent BEGIN IMMEDIATE claim test: 20 jobs, 4 concurrent workers *)
      seed_and_clear pool;
      App.Jobs.Notify_post_published.clear_deliveries_for_test ();
      let author_id = must_id Shared.Ids.User_id.of_string author_uuid in
      let seen_tbl : (string, int) Hashtbl.t = Hashtbl.create 32 in
      let seen_mu = Eio.Mutex.create () in
      let sqlite_spec : App.Jobs.Notify_post_published.payload Jobs.spec =
        {
          (App.Jobs.Notify_post_published.make_spec ~lease_s:5.0 ()) with
          name = "sqlite.concurrent_claim_probe";
          handler =
            (fun _pool payload ->
              let key = Shared.Ids.Post_id.to_string payload.post_id in
              Eio.Mutex.use_rw ~protect:true seen_mu (fun () ->
                let prev = Option.value (Hashtbl.find_opt seen_tbl key) ~default:0 in
                Hashtbl.replace seen_tbl key (prev + 1));
              Ok ());
        }
      in
      for i = 1 to 20 do
        let pid_s = post_uuid (100 + i) in
        let pid = must_id Shared.Ids.Post_id.of_string pid_s in
        ignore
          (Db.transaction pool (fun tx ->
             insert_post tx ~id:pid_s ~slug:(Printf.sprintf "sq-job-%d" i)
               ~title:"SQLite Job";
             ignore
               (Jobs.enqueue tx sqlite_spec
                  { post_id = pid; author_id; version = 1l });
             Ok ()))
      done;
      let registry = Jobs.Registry.create () in
      Jobs.Registry.register registry sqlite_spec;
      let wcfg : Jobs.worker_config =
        {
          worker_id = "sqlite-worker-pool";
          queues = [ "default" ];
          concurrency = 4;
          poll_interval_s = 0.05;
          heartbeat_interval_s = 1.0;
          drain_timeout_s = 2.0;
          max_jobs = Some 20;
          enable_pg_listen = false;
        }
      in
      let summary =
        Jobs.run_worker ~sw ~clock ~pool ~listen_uri:None ~registry ~config:wcfg
      in
      let duplicates =
        Hashtbl.fold
          (fun _ count acc -> if count > 1 then acc + (count - 1) else acc)
          seen_tbl 0
      in
      let remaining =
        Option.value (Db.query_find_opt pool count_jobs_req ()) ~default:(-1)
      in
      Printf.printf
        "[G2-9 SQLite] claimed=%d succeeded=%d unique_keys=%d duplicate_claims=%d remaining=%d\n%!"
        summary.claimed summary.succeeded (Hashtbl.length seen_tbl) duplicates
        remaining;
      Alcotest.(check int) "SQLite claimed 20" 20 summary.claimed;
      Alcotest.(check int) "SQLite succeeded 20" 20 summary.succeeded;
      Alcotest.(check int) "SQLite 20 distinct jobs executed" 20
        (Hashtbl.length seen_tbl);
      Alcotest.(check int) "SQLite 0 duplicate claims" 0 duplicates;
      Alcotest.(check int) "SQLite 0 remaining jobs" 0 remaining)

let median floats =
  let arr = Array.of_list floats in
  Array.sort Float.compare arr;
  let n = Array.length arr in
  if n = 0 then 9999.0
  else if n mod 2 = 1 then arr.(n / 2)
  else (arr.((n / 2) - 1) +. arr.(n / 2)) /. 2.0

let test_g2_8_and_g2_9_postgres_listen_heartbeats_reclaim () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let uri = Uri.of_string !pg_url_ref in
  let cfg =
    Db.default_config ~max_size:6 ~application_name:"camavel_pg_g2_8_9" uri
  in
  Db.Pool.with_pool ~sw ~clock ~stdenv:(env :> Eio_unix.Stdenv.base) ~config:cfg
    (fun pool ->
      run_four_atomic_paths ~label:"PostgreSQL 16" ~clock pool;

      (* Drill 1: Dedicated libpq LISTEN wakeup (< 100 ms under 10s poll fallback) *)
      seed_and_clear pool;
      let author_id = must_id Shared.Ids.User_id.of_string author_uuid in
      let enqueue_times : (string, float) Hashtbl.t = Hashtbl.create 16 in
      let latencies_ms : float list ref = ref [] in
      let lat_mu = Eio.Mutex.create () in
      let listen_spec : App.Jobs.Notify_post_published.payload Jobs.spec =
        {
          (App.Jobs.Notify_post_published.make_spec ~lease_s:2.0 ()) with
          name = "pg.listen_latency_probe";
          handler =
            (fun _pool payload ->
              let now_t = Unix.gettimeofday () in
              let key = Shared.Ids.Post_id.to_string payload.post_id in
              Eio.Mutex.use_rw ~protect:true lat_mu (fun () ->
                match Hashtbl.find_opt enqueue_times key with
                | Some t0 -> latencies_ms := ((now_t -. t0) *. 1000.0) :: !latencies_ms
                | None -> ());
              Ok ());
        }
      in
      let reg1 = Jobs.Registry.create () in
      Jobs.Registry.register reg1 listen_spec;
      let wcfg1 : Jobs.worker_config =
        {
          worker_id = "pg-listen-worker";
          queues = [ "default" ];
          concurrency = 2;
          poll_interval_s = 10.0;
          heartbeat_interval_s = 0.6;
          drain_timeout_s = 3.0;
          max_jobs = Some 5;
          enable_pg_listen = true;
        }
      in
      let summary1_ref = ref None in
      Eio.Fiber.both
        (fun () ->
          let s =
            Jobs.run_worker ~sw ~clock ~pool ~listen_uri:(Some uri)
              ~registry:reg1 ~config:wcfg1
          in
          summary1_ref := Some s)
        (fun () ->
          (* Allow listener socket 80 ms to issue LISTEN *)
          Eio.Time.sleep clock 0.08;
          for i = 1 to 5 do
            let pid_s = post_uuid (200 + i) in
            let pid = must_id Shared.Ids.Post_id.of_string pid_s in
            Eio.Mutex.use_rw ~protect:true lat_mu (fun () ->
              Hashtbl.replace enqueue_times pid_s (Unix.gettimeofday ()));
            ignore
              (Db.transaction pool (fun tx ->
                 insert_post tx ~id:pid_s
                   ~slug:(Printf.sprintf "listen-%d" i)
                   ~title:"Listen Job";
                 ignore
                   (Jobs.enqueue tx listen_spec
                      { post_id = pid; author_id; version = 1l });
                 Ok ()));
            if i < 5 then Eio.Time.sleep clock 0.20
          done);
      let s1 = Option.get !summary1_ref in
      let med_ms = median !latencies_ms in
      Printf.printf
        "[G2-9 PG LISTEN] claimed=%d succeeded=%d listen_wakeups=%d poll_wakeups=%d median_latency=%.2f ms\n%!"
        s1.claimed s1.succeeded s1.listen_wakeups s1.poll_wakeups med_ms;
      Alcotest.(check int) "LISTEN claimed 5" 5 s1.claimed;
      Alcotest.(check int) "LISTEN succeeded 5" 5 s1.succeeded;
      Alcotest.(check bool) "listen_wakeups >= 1" true (s1.listen_wakeups >= 1);
      Alcotest.(check int) "0 10s poll wakeups needed" 0 s1.poll_wakeups;
      Alcotest.(check bool) "median LISTEN latency < 100 ms" true
        (med_ms < 100.0);

      (* Drill 2: Lease renewal heartbeat prevents second worker from stealing *)
      seed_and_clear pool;
      let run_count = Atomic.make 0 in
      let slow_spec : string Jobs.spec =
        {
          name = "pg.slow_heartbeat_job";
          queue = "default";
          payload_version = 1;
          contract = Shared.Contract.string;
          max_attempts = 3;
          lease_s = 1.5;
          backoff = Jobs.Fixed 0.5;
          handler =
            (fun _pool _s ->
              Atomic.incr run_count;
              Eio.Time.sleep clock 2.6;
              Ok ());
        }
      in
      ignore
        (Db.transaction pool (fun tx ->
           ignore (Jobs.enqueue tx slow_spec "hold-lease");
           Ok ()));
      let reg2 = Jobs.Registry.create () in
      Jobs.Registry.register reg2 slow_spec;
      let thief_claimed = ref 0 in
      Eio.Fiber.both
        (fun () ->
          ignore
            (Jobs.run_worker ~sw ~clock ~pool ~listen_uri:None ~registry:reg2
               ~config:
                 {
                   worker_id = "holder-worker";
                   queues = [ "default" ];
                   concurrency = 1;
                   poll_interval_s = 0.2;
                   heartbeat_interval_s = 0.4;
                   drain_timeout_s = 2.0;
                   max_jobs = Some 1;
                   enable_pg_listen = false;
                 }))
        (fun () ->
          Eio.Time.sleep clock 1.8;
          (* Lease was 1.5s; without heartbeat, thief would steal at 1.8s *)
          match
            Jobs.claim_next pool ~worker_id:"thief-worker"
              ~queues:[ "default" ] ~lease_s:1.5
          with
          | None -> ()
          | Some _ -> incr thief_claimed);
      Printf.printf
        "[G2-9 PG Heartbeat] handler_runs=%d thief_claimed=%d\n%!"
        (Atomic.get run_count) !thief_claimed;
      Alcotest.(check int) "handler ran once" 1 (Atomic.get run_count);
      Alcotest.(check int) "thief claimed 0" 0 !thief_claimed;

      (* Drill 3: Expired-lease reclaim and terminal failed_jobs archival *)
      seed_and_clear pool;
      let insert_expired_req =
        Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
          ~oneshot:true
          "INSERT INTO jobs (queue, job_name, payload_version, payload, attempts, max_attempts, available_at, leased_until, leased_by) \
           VALUES ('default', 'pg.failing_reclaim_job', 1, '\"boom\"'::jsonb, 1, 2, now() - interval '10 seconds', now() - interval '5 seconds', 'dead-worker-99')"
      in
      ignore
        (Db.transaction pool (fun tx ->
           Db.exec tx insert_expired_req ();
           Ok ()));
      let fail_spec : string Jobs.spec =
        {
          name = "pg.failing_reclaim_job";
          queue = "default";
          payload_version = 1;
          contract = Shared.Contract.string;
          max_attempts = 2;
          lease_s = 2.0;
          backoff = Jobs.Fixed 0.1;
          handler = (fun _pool _ -> Error "simulated failure");
        }
      in
      let reg3 = Jobs.Registry.create () in
      Jobs.Registry.register reg3 fail_spec;
      let s3 =
        Jobs.run_worker ~sw ~clock ~pool ~listen_uri:None ~registry:reg3
          ~config:
            {
              worker_id = "reclaim-worker";
              queues = [ "default" ];
              concurrency = 1;
              poll_interval_s = 0.1;
              heartbeat_interval_s = 0.5;
              drain_timeout_s = 2.0;
              max_jobs = Some 1;
              enable_pg_listen = false;
            }
      in
      let rem_jobs =
        Option.value (Db.query_find_opt pool count_jobs_req ()) ~default:(-1)
      in
      let failed_cnt =
        Option.value
          (Db.query_find_opt pool count_failed_jobs_req ())
          ~default:(-1)
      in
      let last_err = Db.query_find_opt pool last_failed_error_req () in
      Printf.printf
        "[G2-9 PG Reclaim] claimed=%d failed_terminal=%d remaining_jobs=%d failed_jobs=%d last_error=%s\n%!"
        s3.claimed s3.failed_terminal rem_jobs failed_cnt
        (Option.value last_err ~default:"<none>");
      Alcotest.(check int) "reclaimed 1 expired job" 1 s3.claimed;
      Alcotest.(check int) "archived 1 terminal failure" 1 s3.failed_terminal;
      Alcotest.(check int) "0 rows left in jobs" 0 rem_jobs;
      Alcotest.(check int) "1 row in failed_jobs" 1 failed_cnt;
      Alcotest.(check (option string)) "preserved last_error"
        (Some "simulated failure") last_err)

let parse_custom_argv () =
  let argv = Sys.argv in
  let n = Array.length argv in
  let filtered = ref [ argv.(0) ] in
  let i = ref 1 in
  while !i < n do
    if argv.(!i) = "--pg-url" && !i + 1 < n then (
      pg_url_ref := argv.(!i + 1);
      i := !i + 2)
    else if argv.(!i) = "--sqlite-path" && !i + 1 < n then (
      sqlite_path_ref := argv.(!i + 1);
      i := !i + 2)
    else (
      filtered := argv.(!i) :: !filtered;
      incr i)
  done;
  Array.of_list (List.rev !filtered)

let () =
  let alcotest_argv = parse_custom_argv () in
  Alcotest.run ~argv:alcotest_argv "gate2_jobs_atomic"
    [
      ( "G2-8..G2-9",
        [
          Alcotest.test_case
            "G2-8/G2-9 SQLite 3 pragmas, atomic rollback, and concurrent claims"
            `Quick test_g2_8_sqlite_pragmas_atomic_and_concurrent_claims;
          Alcotest.test_case
            "G2-8/G2-9 PostgreSQL 16 atomic rollback, LISTEN (< 100 ms), heartbeats, and reclaim"
            `Quick test_g2_8_and_g2_9_postgres_listen_heartbeats_reclaim;
        ] );
    ]
