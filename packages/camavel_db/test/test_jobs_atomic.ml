(* Verifies SQLite 3 BEGIN IMMEDIATE write serialization and transactional
   Camavel_db.Jobs.enqueue atomicity across Ok, Error, exception, and cancel. *)

let migrations_dir () =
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

let test_job_spec : string Camavel_db.Jobs.spec =
  {
    name = "test.post_created";
    queue = "default";
    payload_version = 1;
    upcasters = [];
    contract = Camavel_shared.Contract.string;
    encode_json = (fun s -> `Assoc [ ("slug", `String s) ]);
    decode_json =
      (function
      | `Assoc [ ("slug", `String s) ] -> Ok s
      | _ -> Error "expected slug object");
    max_attempts = 3;
    lease_s = 30.0;
    backoff = Camavel_db.Jobs.Fixed 1.0;
    handler = (fun _pool _payload -> Ok ());
  }

let insert_user_req dialect =
  match dialect with
  | Camavel_db.Dialect.Postgres ->
      Caqti_request.Infix.(
        Caqti_type.(t3 string string string) ->. Caqti_type.unit)
        ~oneshot:true
        "INSERT INTO users (id, email, password_hash) VALUES (?::uuid, ?, ?)"
  | Camavel_db.Dialect.Sqlite ->
      Caqti_request.Infix.(
        Caqti_type.(t3 string string string) ->. Caqti_type.unit)
        ~oneshot:true
        "INSERT INTO users (id, email, password_hash) VALUES (?, ?, ?)"

let insert_post_req dialect =
  match dialect with
  | Camavel_db.Dialect.Postgres ->
      Caqti_request.Infix.(
        Caqti_type.(t6 string string string string string string)
        ->. Caqti_type.unit)
        ~oneshot:true
        "INSERT INTO posts (id, team_slug, author_id, slug, title, body) \
         VALUES (?::uuid, ?, ?::uuid, ?, ?, ?)"
  | Camavel_db.Dialect.Sqlite ->
      Caqti_request.Infix.(
        Caqti_type.(t6 string string string string string string)
        ->. Caqti_type.unit)
        ~oneshot:true
        "INSERT INTO posts (id, team_slug, author_id, slug, title, body) \
         VALUES (?, ?, ?, ?, ?, ?)"

let count_posts_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64)
    ~oneshot:true "SELECT COUNT(*) FROM posts"

let count_jobs_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64)
    ~oneshot:true "SELECT COUNT(*) FROM jobs"

let test_sqlite_begin_immediate_concurrent_writers () =
  let mdir = migrations_dir () in
  Camavel_test.Db_harness.with_sqlite_pool ~max_size:4 ~migrations_dir:mdir
    (fun pool _uri ->
      let author_id = "40000000-0000-4000-8000-000000000001" in
      let _ =
        Camavel_db.Tx.transaction pool (fun tx ->
            Camavel_db.Query.exec ~name:"seed.user" tx
              (insert_user_req Camavel_db.Dialect.Sqlite)
              (author_id, "writer@camavel.test", "hash");
            Ok ())
      in
      let writers = 8 in
      Eio.Fiber.all
        (List.init writers (fun i () ->
             let res =
               Camavel_db.Tx.transaction pool (fun tx ->
                   (* Read-then-write inside default BEGIN IMMEDIATE *)
                   let _cur =
                     Camavel_db.Query.find ~name:"writer.count" tx
                       count_posts_req ()
                   in
                   let post_id =
                     Printf.sprintf "41000000-0000-4000-8000-%012d" (i + 1)
                   in
                   Camavel_db.Query.exec ~name:"writer.insert" tx
                     (insert_post_req Camavel_db.Dialect.Sqlite)
                     ( post_id,
                       "acme",
                       author_id,
                       Printf.sprintf "concurrent-%d" i,
                       Printf.sprintf "Title %d" i,
                       "Body" );
                   ignore
                     (Camavel_db.Jobs.enqueue tx test_job_spec
                        (Printf.sprintf "concurrent-%d" i));
                   Ok ())
             in
             Alcotest.(check bool) "writer succeeded" true (Result.is_ok res)));
      let posts_cnt =
        Camavel_db.Query.On_pool.find ~name:"check.posts" pool count_posts_req
          ()
      in
      let jobs_cnt =
        Camavel_db.Query.On_pool.find ~name:"check.jobs" pool count_jobs_req ()
      in
      Alcotest.(check int64)
        "8 posts committed" (Int64.of_int writers) posts_cnt;
      Alcotest.(check int64) "8 jobs committed" (Int64.of_int writers) jobs_cnt)

let test_jobs_atomicity dialect pool =
  let author_id = "42000000-0000-4000-8000-000000000001" in
  let _ =
    Camavel_db.Tx.transaction pool (fun tx ->
        Camavel_db.Query.exec ~name:"seed.author" tx (insert_user_req dialect)
          (author_id, "atomic@camavel.test", "hash");
        Ok ())
  in
  (* 1. Error rolls back both post and job *)
  let r_err =
    Camavel_db.Tx.transaction pool (fun tx ->
        Camavel_db.Query.exec ~name:"ins.err" tx (insert_post_req dialect)
          ( "43000000-0000-4000-8000-000000000001",
            "acme",
            author_id,
            "slug-err",
            "Err",
            "Body" );
        ignore (Camavel_db.Jobs.enqueue tx test_job_spec "slug-err");
        Error `Domain_abort)
  in
  Alcotest.(check bool) "domain error" true (r_err = Error `Domain_abort);
  Alcotest.(check int64)
    "0 posts after Error" 0L
    (Camavel_db.Query.On_pool.find ~name:"cnt.p1" pool count_posts_req ());
  Alcotest.(check int64)
    "0 jobs after Error" 0L
    (Camavel_db.Query.On_pool.find ~name:"cnt.j1" pool count_jobs_req ());

  (* 2. Exception rolls back both post and job *)
  let exn_seen =
    try
      ignore
        (Camavel_db.Tx.transaction pool (fun tx ->
             Camavel_db.Query.exec ~name:"ins.exn" tx (insert_post_req dialect)
               ( "43000000-0000-4000-8000-000000000002",
                 "acme",
                 author_id,
                 "slug-exn",
                 "Exn",
                 "Body" );
             ignore (Camavel_db.Jobs.enqueue tx test_job_spec "slug-exn");
             failwith "boom"));
      false
    with Failure _ -> true
  in
  Alcotest.(check bool) "exception raised" true exn_seen;
  Alcotest.(check int64)
    "0 posts after exn" 0L
    (Camavel_db.Query.On_pool.find ~name:"cnt.p2" pool count_posts_req ());
  Alcotest.(check int64)
    "0 jobs after exn" 0L
    (Camavel_db.Query.On_pool.find ~name:"cnt.j2" pool count_jobs_req ());

  (* 3. Fiber cancellation rolls back both post and job *)
  let ready_p, ready_r = Eio.Promise.create () in
  Eio.Fiber.first
    (fun () ->
      ignore
        (Camavel_db.Tx.transaction pool (fun tx ->
             Camavel_db.Query.exec ~name:"ins.cancel" tx
               (insert_post_req dialect)
               ( "43000000-0000-4000-8000-000000000003",
                 "acme",
                 author_id,
                 "slug-cancel",
                 "Cancel",
                 "Body" );
             ignore (Camavel_db.Jobs.enqueue tx test_job_spec "slug-cancel");
             Eio.Promise.resolve ready_r ();
             let never_p, _ = Eio.Promise.create () in
             Eio.Promise.await never_p;
             Ok ())))
    (fun () -> Eio.Promise.await ready_p);
  Alcotest.(check int64)
    "0 posts after cancel" 0L
    (Camavel_db.Query.On_pool.find ~name:"cnt.p3" pool count_posts_req ());
  Alcotest.(check int64)
    "0 jobs after cancel" 0L
    (Camavel_db.Query.On_pool.find ~name:"cnt.j3" pool count_jobs_req ());

  (* 4. Ok commits both post and job atomically, and claim_next retrieves it *)
  let job_id =
    match
      Camavel_db.Tx.transaction pool (fun tx ->
          Camavel_db.Query.exec ~name:"ins.ok" tx (insert_post_req dialect)
            ( "43000000-0000-4000-8000-000000000004",
              "acme",
              author_id,
              "slug-ok",
              "Ok",
              "Body" );
          let jid = Camavel_db.Jobs.enqueue tx test_job_spec "slug-ok" in
          Ok jid)
    with
    | Ok id -> id
    | Error () -> Alcotest.fail "Unexpected tx error"
  in
  Alcotest.(check int64)
    "1 post committed" 1L
    (Camavel_db.Query.On_pool.find ~name:"cnt.p4" pool count_posts_req ());
  Alcotest.(check int64)
    "1 job committed" 1L
    (Camavel_db.Query.On_pool.find ~name:"cnt.j4" pool count_jobs_req ());
  match
    Camavel_db.Jobs.claim_next pool ~worker_id:"worker-test"
      ~queues:[ "default" ] ~lease_s:30.0
  with
  | None -> Alcotest.fail "Expected claimed job"
  | Some rec_ ->
      Alcotest.(check int64) "claimed matching job id" job_id rec_.id;
      Alcotest.(check string) "job_name" "test.post_created" rec_.job_name;
      Alcotest.(check int) "attempts = 1" 1 rec_.attempts

let count_failed_jobs_req =
  Caqti_request.Infix.(
    (Caqti_type.unit ->! Caqti_type.int64) @@ "SELECT count(*) FROM failed_jobs")

let expire_lease_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.int64 ->. Caqti_type.unit)
    @@ "UPDATE jobs SET leased_until = now() - interval '10 seconds' WHERE id \
        = ?")

let expire_lease_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.int64 ->. Caqti_type.unit)
    @@ "UPDATE jobs SET leased_until = '2020-01-01T00:00:00.000Z' WHERE id = ?")

let test_jobs_retry_dead_letter_and_queue_validation dialect pool =
  (* 0. Exponential backoff progression *)
  let exp_backoff =
    Camavel_db.Jobs.Exponential { base_s = 1.0; max_s = 10.0; jitter = false }
  in
  Alcotest.(check (float 0.001))
    "backoff attempt 1 = 1s" 1.0
    (Camavel_db.Jobs.backoff_seconds exp_backoff ~attempts:1);
  Alcotest.(check (float 0.001))
    "backoff attempt 2 = 2s" 2.0
    (Camavel_db.Jobs.backoff_seconds exp_backoff ~attempts:2);
  Alcotest.(check (float 0.001))
    "backoff attempt 3 = 4s" 4.0
    (Camavel_db.Jobs.backoff_seconds exp_backoff ~attempts:3);
  Alcotest.(check (float 0.001))
    "backoff capped at max_s" 10.0
    (Camavel_db.Jobs.backoff_seconds exp_backoff ~attempts:6);

  (* 1. Queue name validation rejects commas, empty, uppercase *)
  List.iter
    (fun bad_q ->
      let bad_spec = { test_job_spec with queue = bad_q } in
      (match
         Camavel_db.Tx.transaction pool (fun tx ->
             ignore (Camavel_db.Jobs.enqueue tx bad_spec "x");
             Ok ())
       with
      | exception Invalid_argument _ -> ()
      | _ -> Alcotest.fail ("Expected enqueue to reject queue " ^ bad_q));
      match
        Camavel_db.Jobs.claim_next pool ~worker_id:"w" ~queues:[ bad_q ]
          ~lease_s:10.0
      with
      | exception Invalid_argument _ -> ()
      | _ -> Alcotest.fail ("Expected claim_next to reject queue " ^ bad_q))
    [ ""; "default,mail"; "UPPER"; "-leading-dash"; "bad space" ];

  (* 2. Exhausted lease-expired job is NOT re-claimed forever; transitions to failed_jobs *)
  let max2_spec = { test_job_spec with max_attempts = 2 } in
  let jid =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Ok (Camavel_db.Jobs.enqueue tx max2_spec "crash-payload")))
  in
  let r1 =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"w1" ~queues:[ "default" ]
         ~lease_s:30.0)
  in
  Alcotest.(check int) "attempt 1 claimed" 1 r1.attempts;
  (* Simulate worker crash -> lease expires -> attempt 2 claimed *)
  let expire_req =
    match dialect with
    | Camavel_db.Dialect.Postgres -> expire_lease_pg_req
    | Camavel_db.Dialect.Sqlite -> expire_lease_sqlite_req
  in
  Camavel_db.Query.On_pool.exec ~name:"test.expire1" pool expire_req jid;
  let r2 =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"w2" ~queues:[ "default" ]
         ~lease_s:30.0)
  in
  Alcotest.(check int) "attempt 2 claimed" 2 r2.attempts;
  (* Final attempt crashes -> lease expires -> claim_next must dead-letter, never claim attempt 3 *)
  Camavel_db.Query.On_pool.exec ~name:"test.expire2" pool expire_req jid;
  let r3 =
    Camavel_db.Jobs.claim_next pool ~worker_id:"w3" ~queues:[ "default" ]
      ~lease_s:30.0
  in
  Alcotest.(check bool) "exhausted job is not re-claimed" true (r3 = None);
  Alcotest.(check int64)
    "0 rows left in jobs" 0L
    (Camavel_db.Query.On_pool.find ~name:"cnt.j_after" pool count_jobs_req ());
  Alcotest.(check int64)
    "1 row moved to failed_jobs" 1L
    (Camavel_db.Query.On_pool.find ~name:"cnt.fj_after" pool
       count_failed_jobs_req ());

  (* 3. Jobs.complete and Jobs.fail_or_retry *)
  let jid_ok =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Ok (Camavel_db.Jobs.enqueue tx test_job_spec "complete-me")))
  in
  let rec_ok =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"w1" ~queues:[ "default" ]
         ~lease_s:30.0)
  in
  Alcotest.(check int64) "claimed complete-me" jid_ok rec_ok.id;
  Alcotest.(check bool)
    "complete deleted job" true
    (Camavel_db.Jobs.complete pool ~job_id:rec_ok.id ~worker_id:"w1");
  Alcotest.(check int64)
    "complete deleted job" 0L
    (Camavel_db.Query.On_pool.find ~name:"cnt.j_done" pool count_jobs_req ());

  let jid_retry =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Ok (Camavel_db.Jobs.enqueue tx max2_spec "retry-me")))
  in
  let rec_r1 =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"w1" ~queues:[ "default" ]
         ~lease_s:30.0)
  in
  Alcotest.(check int64) "claimed retry-me" jid_retry rec_r1.id;
  (match
     Camavel_db.Jobs.fail_or_retry pool ~record:rec_r1
       ~backoff:(Camavel_db.Jobs.Fixed 0.0) ~error_msg:"transient"
   with
  | `Retried _ -> ()
  | `Dead_lettered | `Lease_lost ->
      Alcotest.fail "Expected retry on attempt 1 of 2");
  let rec_r2 =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"w1" ~queues:[ "default" ]
         ~lease_s:30.0)
  in
  Alcotest.(check int) "retry-me attempt 2" 2 rec_r2.attempts;
  (match
     Camavel_db.Jobs.fail_or_retry pool ~record:rec_r2
       ~backoff:(Camavel_db.Jobs.Fixed 0.0) ~error_msg:"permanent"
   with
  | `Dead_lettered ->
      Alcotest.(check int64)
        "2 total rows in failed_jobs" 2L
        (Camavel_db.Query.On_pool.find ~name:"cnt.fj2" pool
           count_failed_jobs_req ())
  | `Retried _ | `Lease_lost ->
      Alcotest.fail "Expected dead-letter on final attempt");

  (* 4. A stale worker must not mutate a job reassigned to another worker *)
  let stale_spec = { test_job_spec with name = "test.stale-lease" } in
  let jid_stale =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Ok (Camavel_db.Jobs.enqueue tx stale_spec "stale-payload")))
  in
  let stale_r1 =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"stale-worker"
         ~queues:[ "default" ] ~lease_s:30.0)
  in
  Alcotest.(check int64) "stale job claimed" jid_stale stale_r1.id;
  Alcotest.(check bool)
    "stale worker released its lease" true
    (Camavel_db.Jobs.release_lease pool ~job_id:stale_r1.id
       ~worker_id:"stale-worker" ~decrement_attempt:false);
  let fresh_r =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"fresh-worker"
         ~queues:[ "default" ] ~lease_s:30.0)
  in
  (match
     Camavel_db.Jobs.fail_or_retry pool ~record:stale_r1
       ~backoff:(Camavel_db.Jobs.Fixed 0.0) ~error_msg:"stale failure"
   with
  | `Lease_lost -> ()
  | `Retried _ | `Dead_lettered ->
      Alcotest.fail "Expected lease-lost for a reassigned job");
  Alcotest.(check bool)
    "fresh worker still owns the reassigned job" true
    (Camavel_db.Jobs.complete pool ~job_id:fresh_r.id ~worker_id:"fresh-worker")

let () =
  let mdir = migrations_dir () in
  Alcotest.run "jobs_atomic"
    [
      ( "sqlite_begin_immediate",
        [
          Alcotest.test_case
            "8 concurrent SQLite writers serialize cleanly under BEGIN \
             IMMEDIATE"
            `Quick test_sqlite_begin_immediate_concurrent_writers;
        ] );
      ( "atomic_jobs",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "Jobs.enqueue commits and rolls back atomically across \
           Ok/Error/exn/cancel"
          test_jobs_atomicity );
      ( "jobs_lifecycle_and_validation",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "attempts < max_attempts, expired dead-letter sweep, fail_or_retry, \
           queue validation"
          test_jobs_retry_dead_letter_and_queue_validation );
    ]
