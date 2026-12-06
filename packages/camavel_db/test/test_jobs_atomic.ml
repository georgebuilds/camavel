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
    ]
