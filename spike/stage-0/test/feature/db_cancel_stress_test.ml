open Cmdliner
open App.Framework

type injection_point =
  | Pre_begin
  | Mid_query
  | Between_statements
  | Around_commit

type work_item =
  | Control of int
  | Cancelled of int * injection_point

let author_uuid = "00000000-0000-4000-8000-000000000099"

let post_uuid seq =
  Printf.sprintf "10000000-0000-4000-8000-%012d" seq

let reset_tables_reqs =
  [
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
      ~oneshot:true "TRUNCATE TABLE jobs, failed_jobs, posts RESTART IDENTITY CASCADE";
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
      ~oneshot:true
      (Printf.sprintf
         "INSERT INTO users (id, email, password_hash) VALUES ('%s'::uuid, 'stress@camavel.local', 'h') ON CONFLICT (id) DO NOTHING"
         author_uuid);
  ]

let insert_post_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(t5 string string string string string) ->. Caqti_type.unit)
    "INSERT INTO posts (id, team_slug, author_id, slug, title, body) \
     VALUES (?::uuid, 'stress', ?::uuid, ?, ?, ?)"

let pg_sleep_req =
  Caqti_request.Infix.(Caqti_type.float ->! Caqti_type.unit)
    "SELECT pg_sleep(?)"

let parity_check_req =
  Caqti_request.Infix.(
    Caqti_type.unit ->! Caqti_type.(t4 int int int int))
    "SELECT \
       (SELECT count(*) FROM posts), \
       (SELECT count(*) FROM jobs WHERE job_name = 'posts.notify_published'), \
       (SELECT count(*) FROM posts p WHERE NOT EXISTS ( \
          SELECT 1 FROM jobs j \
          WHERE j.job_name = 'posts.notify_published' \
            AND j.payload->>'post_id' = p.id::text)), \
       (SELECT count(*) FROM jobs j WHERE j.job_name = 'posts.notify_published' \
          AND NOT EXISTS ( \
            SELECT 1 FROM posts p WHERE p.id::text = j.payload->>'post_id'))"

let idle_in_tx_req =
  Caqti_request.Infix.(Caqti_type.string ->! Caqti_type.int)
    "SELECT count(*) FROM pg_stat_activity \
     WHERE application_name = ? AND state LIKE 'idle in transaction%'"

let backend_count_req =
  Caqti_request.Infix.(Caqti_type.string ->! Caqti_type.int)
    "SELECT count(*) FROM pg_stat_activity WHERE application_name = ?"

let shuffle rng arr =
  for i = Array.length arr - 1 downto 1 do
    let j = Random.State.int rng (i + 1) in
    let tmp = arr.(i) in
    arr.(i) <- arr.(j);
    arr.(j) <- tmp
  done

let make_schedule ~seed ~cancellations ~controls =
  let rng = Random.State.make [| seed |] in
  let items = ref [] in
  for i = 0 to cancellations - 1 do
    let pt =
      match i mod 4 with
      | 0 -> Pre_begin
      | 1 -> Mid_query
      | 2 -> Between_statements
      | _ -> Around_commit
    in
    items := Cancelled (i + 1, pt) :: !items
  done;
  for c = 1 to controls do
    items := Control (100_000 + c) :: !items
  done;
  let arr = Array.of_list !items in
  shuffle rng arr;
  arr

let must_id m s =
  match m s with
  | Ok v -> v
  | Error msg -> failwith msg

let run_stress pg_url backend_str max_size cancellations seed json_out =
  let backend =
    match String.lowercase_ascii backend_str with
    | "wrapped-caqti" | "wrapped_caqti" -> Db.Wrapped_caqti
    | "owned-eio" | "owned_eio" -> Db.Owned_eio
    | other -> invalid_arg ("Unknown --backend: " ^ other)
  in
  let uri = Uri.of_string pg_url in
  let app_name = "laravel_ml_gate2_stress" in
  let author_id = must_id Shared.Ids.User_id.of_string author_uuid in
  let uncertain_commits = Atomic.make 0 in
  let control_ok = Atomic.make 0 in
  let acquire_timeouts = Atomic.make 0 in
  let driver_errors = Atomic.make 0 in

  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let stdenv = (env :> Eio_unix.Stdenv.base) in

  (* Observer pool for setup and pg_stat_activity verification *)
  Eio.Switch.run @@ fun obs_sw ->
  let obs_cfg =
    Db.default_config ~max_size:2 ~backend:Db.Owned_eio
      ~application_name:"camavel_gate2_stress_observer" uri
  in
  Db.Pool.with_pool ~sw:obs_sw ~clock ~stdenv ~config:obs_cfg (fun obs_pool ->
    ignore
      (Db.transaction obs_pool (fun tx ->
         List.iter (fun r -> Db.exec tx r ()) reset_tables_reqs;
         Ok ()));

    let t0 = Unix.gettimeofday () in
    let completed = Atomic.make false in
    let poisoned_final = ref 0 in
    let healthy_slots = ref 0 in
    let idle_in_tx_before_drain = ref (-1) in
    let max_backends_observed = ref 0 in
    let drain_elapsed_ms = ref 0 in

    (* OS-level watchdog thread: if a pool backend enters an uninterruptible
       Eio.Cancel.protect mutex deadlock (such as Caqti_platform.Pool.wait_lck
       failing to unlock pool.mutex when Eio.Condition.await is cancelled),
       inspect live PostgreSQL state, emit the failure JSON report, and exit 1. *)
    let _watchdog =
      Thread.create
        (fun () ->
          let ticks = ref 0 in
          while !ticks < 60 && not (Atomic.get completed) do
            Thread.delay 0.1;
            incr ticks
          done;
          if not (Atomic.get completed) then (
            let elapsed_ms =
              int_of_float ((Unix.gettimeofday () -. t0) *. 1000.0)
            in
            let pg_int (conn : Postgresql.connection) sql =
              try
                let r = conn#exec sql in
                if r#ntuples > 0 then int_of_string (r#getvalue 0 0) else -1
              with _ -> -1
            in
            let live_backends, live_idle_tx, posts_c, jobs_c, orph_p, orph_j =
              try
                let conn = new Postgresql.connection ~conninfo:pg_url () in
                let b =
                  pg_int conn
                    (Printf.sprintf
                       "SELECT count(*) FROM pg_stat_activity WHERE application_name = '%s'"
                       app_name)
                in
                let itx =
                  pg_int conn
                    (Printf.sprintf
                       "SELECT count(*) FROM pg_stat_activity WHERE application_name = '%s' AND state LIKE 'idle in transaction%%'"
                       app_name)
                in
                let pc = pg_int conn "SELECT count(*) FROM posts" in
                let jc =
                  pg_int conn
                    "SELECT count(*) FROM jobs WHERE job_name = 'posts.notify_published'"
                in
                let op =
                  pg_int conn
                    "SELECT count(*) FROM posts p WHERE NOT EXISTS (SELECT 1 FROM jobs j WHERE j.job_name = 'posts.notify_published' AND j.payload->>'post_id' = p.id::text)"
                in
                let oj =
                  pg_int conn
                    "SELECT count(*) FROM jobs j WHERE j.job_name = 'posts.notify_published' AND NOT EXISTS (SELECT 1 FROM posts p WHERE p.id::text = j.payload->>'post_id')"
                in
                conn#finish;
                (b, itx, pc, jc, op, oj)
              with _ -> (-1, -1, -1, -1, -1, -1)
            in
            let payload =
              `Assoc
                [
                  "schemaVersion", `Int 1;
                  "ok", `Bool false;
                  "deadlocked", `Bool true;
                  "backend", `String backend_str;
                  "seed", `Int seed;
                  "cancellations", `Int cancellations;
                  "controlsCommitted", `Int (Atomic.get control_ok);
                  "acquireTimeouts", `Int (Atomic.get acquire_timeouts);
                  "driverErrors", `Int (Atomic.get driver_errors);
                  "elapsedMs", `Int elapsed_ms;
                  "drainElapsedMs", `Int (-1);
                  "drainTimedOut", `Bool true;
                  "maxSize", `Int max_size;
                  "healthySlots", `Int 0;
                  "maxBackendsObserved", `Int live_backends;
                  "idleInTransaction", `Int live_idle_tx;
                  "leakedBackends", `Int live_backends;
                  "postsCount", `Int posts_c;
                  "jobsCount", `Int jobs_c;
                  "orphanedPosts", `Int orph_p;
                  "orphanedJobs", `Int orph_j;
                  "poisonedTotal", `Int !poisoned_final;
                  "uncertainCommits", `Int (Atomic.get uncertain_commits);
                ]
            in
            if json_out then
              print_endline (Yojson.Safe.to_string payload)
            else
              print_endline (Yojson.Safe.pretty_to_string payload);
            flush stdout;
            Unix._exit 1))
        ()
    in

    let rec record_exn = function
      | Exit | Eio.Cancel.Cancelled _ -> ()
      | Db.Uncertain_commit _ -> Atomic.incr uncertain_commits
      | Db.Pool_acquire_timeout _ -> Atomic.incr acquire_timeouts
      | Db.Db_error _ | Failure _ -> Atomic.incr driver_errors
      | Eio.Exn.Multiple exns ->
          List.iter (fun (e, _bt) -> record_exn e) exns
      | _ -> Atomic.incr driver_errors
    in

    let drain_timed_out = ref false in
    (try
       Eio.Switch.run @@ fun stress_sw ->
       let base_cfg =
         Db.default_config ~max_size ~backend ~application_name:app_name uri
       in
       let stress_cfg =
         {
           base_cfg with
           acquire_timeout_s = 2.0;
           rollback_timeout_s = 1.0;
           disconnect_timeout_s = 1.0;
         }
       in
       Db.Pool.with_pool ~sw:stress_sw ~clock ~stdenv ~config:stress_cfg
         (fun stress_pool ->
           let schedule = make_schedule ~seed ~cancellations ~controls:200 in
           let next_idx = Atomic.make 0 in
           let total = Array.length schedule in

           (* Execute 12 contending client fibers over the 4 pool slots *)
           Eio.Switch.run (fun clients_sw ->
             for worker_idx = 0 to 11 do
               let fiber_rng = Random.State.make [| seed + 1000 + worker_idx |] in
               Eio.Fiber.fork ~sw:clients_sw (fun () ->
                 let rec loop () =
                   if Atomic.get acquire_timeouts >= 8 then
                     ()
                   else
                     let idx = Atomic.fetch_and_add next_idx 1 in
                     if idx < total then (
                       (match schedule.(idx) with
                        | Control seq -> (
                            let pid_str = post_uuid seq in
                            let pid = must_id Shared.Ids.Post_id.of_string pid_str in
                            let slug = Printf.sprintf "ctrl-%d" seq in
                            try
                              let res =
                                Db.transaction stress_pool (fun tx ->
                                  Db.exec tx insert_post_pg_req
                                    (pid_str, author_uuid, slug, "Control", "Body");
                                  ignore
                                    (Jobs.enqueue tx
                                       App.Jobs.Notify_post_published.spec
                                       {
                                         post_id = pid;
                                         author_id;
                                         version = 1l;
                                       });
                                  Ok ())
                              in
                              if res = Ok () then Atomic.incr control_ok
                            with exn -> record_exn exn)
                        | Cancelled (seq, pt) ->
                            let pid_str = post_uuid seq in
                            let pid = must_id Shared.Ids.Post_id.of_string pid_str in
                            let slug = Printf.sprintf "cancel-%d" seq in
                            (try
                               match pt with
                               | Pre_begin ->
                                   let delay =
                                     Random.State.float fiber_rng 0.0015
                                   in
                                   Eio.Fiber.first
                                     (fun () ->
                                       if delay > 0.0001 then
                                         Eio.Time.sleep clock delay)
                                     (fun () ->
                                       ignore
                                         (Db.transaction stress_pool (fun tx ->
                                            Db.exec tx insert_post_pg_req
                                              ( pid_str,
                                                author_uuid,
                                                slug,
                                                "PreBegin",
                                                "Body" );
                                            Eio.Time.sleep clock 0.01;
                                            Ok ())))
                               | Mid_query ->
                                   let started, resolve_started =
                                     Eio.Promise.create ()
                                   in
                                   let delay =
                                     0.002 +. Random.State.float fiber_rng 0.004
                                   in
                                   Eio.Fiber.first
                                     (fun () ->
                                       Eio.Promise.await started;
                                       Eio.Time.sleep clock delay)
                                     (fun () ->
                                       ignore
                                         (Db.transaction stress_pool (fun tx ->
                                            Db.exec tx insert_post_pg_req
                                              ( pid_str,
                                                author_uuid,
                                                slug,
                                                "MidQuery",
                                                "Body" );
                                            Eio.Promise.resolve resolve_started ();
                                            Db.find tx pg_sleep_req 0.03;
                                            Ok ())))
                               | Between_statements ->
                                   let ready, resolve_ready =
                                     Eio.Promise.create ()
                                   in
                                   Eio.Fiber.first
                                     (fun () ->
                                       Eio.Promise.await ready;
                                       Eio.Time.sleep clock 0.001)
                                     (fun () ->
                                       ignore
                                         (Db.transaction stress_pool (fun tx ->
                                            Db.exec tx insert_post_pg_req
                                              ( pid_str,
                                                author_uuid,
                                                slug,
                                                "Between",
                                                "Body" );
                                            Eio.Promise.resolve resolve_ready ();
                                            Eio.Time.sleep clock 0.02;
                                            ignore
                                              (Jobs.enqueue tx
                                                 App.Jobs.Notify_post_published.spec
                                                 {
                                                   post_id = pid;
                                                   author_id;
                                                   version = 1l;
                                                 });
                                            Ok ())))
                               | Around_commit ->
                                   let pre_commit, resolve_pre =
                                     Eio.Promise.create ()
                                   in
                                   let jitter =
                                     Random.State.float fiber_rng 0.0012
                                   in
                                   Eio.Fiber.first
                                     (fun () ->
                                       Eio.Promise.await pre_commit;
                                       if jitter > 0.00005 then
                                         Eio.Time.sleep clock jitter)
                                     (fun () ->
                                       ignore
                                         (Db.transaction stress_pool (fun tx ->
                                            Db.exec tx insert_post_pg_req
                                              ( pid_str,
                                                author_uuid,
                                                slug,
                                                "AroundCommit",
                                                "Body" );
                                            ignore
                                              (Jobs.enqueue tx
                                                 App.Jobs.Notify_post_published.spec
                                                 {
                                                   post_id = pid;
                                                   author_id;
                                                   version = 1l;
                                                 });
                                            Eio.Promise.resolve resolve_pre ();
                                            Ok ())))
                             with exn -> record_exn exn));
                       loop ())
                 in
                 loop ())
             done);

           (* Allow PostgreSQL postmaster across container port-forwarding to
              reap any backend whose socket just closed on the final item *)
           Eio.Time.sleep clock 0.05;
           idle_in_tx_before_drain :=
             Option.value
               (Db.query_find_opt obs_pool idle_in_tx_req app_name)
               ~default:(-1);
           max_backends_observed :=
             Option.value
               (Db.query_find_opt obs_pool backend_count_req app_name)
               ~default:(-1);

           (* Spawn max_size parallel probes under strict 200 ms deadline *)
           let probe_ok = Atomic.make 0 in
           let probe_res =
             try
               Eio.Time.with_timeout clock 0.200 (fun () ->
                 Eio.Switch.run (fun probe_sw ->
                   for _ = 1 to max_size do
                     Eio.Fiber.fork ~sw:probe_sw (fun () ->
                       try
                         let r =
                           Db.transaction stress_pool (fun tx ->
                             Db.find tx pg_sleep_req 0.02;
                             Ok ())
                         in
                         if r = Ok () then Atomic.incr probe_ok
                       with _ -> ())
                   done);
                 Ok ())
             with _ -> Error `Timeout
           in
           if probe_res = Ok () then healthy_slots := Atomic.get probe_ok;
           poisoned_final := (Db.Pool.stats stress_pool).poisoned_total;
           let drain_t0 = Unix.gettimeofday () in
           Db.Pool.drain stress_pool ~timeout_s:1.5;
           drain_elapsed_ms :=
             int_of_float ((Unix.gettimeofday () -. drain_t0) *. 1000.0);
           if !drain_elapsed_ms >= 1400 then (
             drain_timed_out := true;
             (* Force-cancel any deadlocked background fibers spawned onto
                stress_sw by Caqti_platform.Pool.release so the harness can
                emit its JSON report and exit cleanly. *)
             Eio.Switch.fail stress_sw Exit))
     with Exit | Eio.Exn.Multiple _ -> ());

    Atomic.set completed true;
    let elapsed_ms = int_of_float ((Unix.gettimeofday () -. t0) *. 1000.0) in
    (* Allow PostgreSQL postmaster a brief window to reap closed backend processes *)
    Eio.Time.sleep clock 0.08;
    let leaked_backends =
      Option.value
        (Db.query_find_opt obs_pool backend_count_req app_name)
        ~default:(-1)
    in
    let idle_in_tx_after =
      Option.value
        (Db.query_find_opt obs_pool idle_in_tx_req app_name)
        ~default:(-1)
    in
    let idle_in_tx_total = max !idle_in_tx_before_drain idle_in_tx_after in
    let posts_count, jobs_count, orphaned_posts, orphaned_jobs =
      Option.value
        (Db.query_find_opt obs_pool parity_check_req ())
        ~default:(-1, -2, -1, -1)
    in
    let ok =
      !healthy_slots = max_size
      && Atomic.get acquire_timeouts = 0
      && Atomic.get driver_errors = 0
      && !drain_elapsed_ms < 500
      && idle_in_tx_total = 0
      && leaked_backends = 0
      && posts_count = jobs_count
      && posts_count >= 200
      && orphaned_posts = 0
      && orphaned_jobs = 0
      && !max_backends_observed <= max_size
    in
    let payload =
      `Assoc
        [
          "schemaVersion", `Int 1;
          "ok", `Bool ok;
          "deadlocked", `Bool false;
          "backend", `String backend_str;
          "seed", `Int seed;
          "cancellations", `Int cancellations;
          "controlsCommitted", `Int (Atomic.get control_ok);
          "acquireTimeouts", `Int (Atomic.get acquire_timeouts);
          "driverErrors", `Int (Atomic.get driver_errors);
          "elapsedMs", `Int elapsed_ms;
          "drainElapsedMs", `Int !drain_elapsed_ms;
          "drainTimedOut", `Bool !drain_timed_out;
          "maxSize", `Int max_size;
          "healthySlots", `Int !healthy_slots;
          "maxBackendsObserved", `Int !max_backends_observed;
          "idleInTransaction", `Int idle_in_tx_total;
          "leakedBackends", `Int leaked_backends;
          "postsCount", `Int posts_count;
          "jobsCount", `Int jobs_count;
          "orphanedPosts", `Int orphaned_posts;
          "orphanedJobs", `Int orphaned_jobs;
          "poisonedTotal", `Int !poisoned_final;
          "uncertainCommits", `Int (Atomic.get uncertain_commits);
        ]
    in
    if json_out then
      print_endline (Yojson.Safe.to_string payload)
    else
      print_endline (Yojson.Safe.pretty_to_string payload);
    if not ok then exit 1)

let pg_url_arg =
  Arg.(required & opt (some string) None & info [ "pg-url" ] ~docv:"URI")

let backend_arg =
  Arg.(value & opt string "owned-eio" & info [ "backend" ] ~docv:"BACKEND")

let max_size_arg =
  Arg.(value & opt int 4 & info [ "max-size" ] ~docv:"N")

let cancellations_arg =
  Arg.(value & opt int 1000 & info [ "cancellations" ] ~docv:"N")

let seed_arg =
  Arg.(value & opt int 20261205 & info [ "seed" ] ~docv:"SEED")

let json_arg =
  Arg.(value & flag & info [ "json" ])

let cmd =
  Cmd.v
    (Cmd.info "db_cancel_stress_test")
    Term.(
      const run_stress $ pg_url_arg $ backend_arg $ max_size_arg
      $ cancellations_arg $ seed_arg $ json_arg)

let () = exit (Cmd.eval cmd)
