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

let pragma_str_req sql =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.string) ~oneshot:true sql

let pragma_int_req sql =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int) ~oneshot:true sql

let pg_show_req sql =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.string) ~oneshot:true sql

let test_sqlite_pragmas () =
  Camavel_test.Db_harness.with_sqlite_pool (fun pool _uri ->
      let jm =
        Camavel_db.Query.On_pool.find ~name:"pragma.journal_mode" pool
          (pragma_str_req "PRAGMA journal_mode")
          ()
      in
      let sync =
        Camavel_db.Query.On_pool.find ~name:"pragma.synchronous" pool
          (pragma_int_req "PRAGMA synchronous")
          ()
      in
      let fk =
        Camavel_db.Query.On_pool.find ~name:"pragma.foreign_keys" pool
          (pragma_int_req "PRAGMA foreign_keys")
          ()
      in
      let bt =
        Camavel_db.Query.On_pool.find ~name:"pragma.busy_timeout" pool
          (pragma_int_req "PRAGMA busy_timeout")
          ()
      in
      Alcotest.(check string)
        "journal_mode = wal" "wal"
        (String.lowercase_ascii jm);
      Alcotest.(check int) "synchronous = 1 (NORMAL)" 1 sync;
      Alcotest.(check int) "foreign_keys = 1" 1 fk;
      Alcotest.(check int) "busy_timeout = 5000" 5000 bt)

let resolve_pg_url () =
  let is_pg s =
    let t = String.lowercase_ascii (String.trim s) in
    String.starts_with ~prefix:"postgres://" t
    || String.starts_with ~prefix:"postgresql://" t
  in
  let rec pick = function
    | [] -> "postgresql://postgres:postgres@127.0.0.1:5432/postgres"
    | k :: rest -> (
        match Sys.getenv_opt k with
        | Some u when is_pg u -> String.trim u
        | _ -> pick rest)
  in
  pick
    [
      "CAMAVEL_TEST_PG_URL";
      "TEST_PG_ADMIN_URL";
      "TEST_DATABASE_URL";
      "DATABASE_URL";
    ]

let test_pg_session_and_drain () =
  let admin_url = resolve_pg_url () in
  Camavel_test.Db_harness.skip_unless_postgres ~admin_url ();
  let app_name =
    Printf.sprintf "camavel_drain_probe_%d_%d" (Unix.getpid ())
      (int_of_float (Unix.gettimeofday () *. 1000.0) mod 100000)
  in
  Camavel_test.Harness.run_eio (fun stdenv ->
      Eio.Switch.run (fun sw ->
          let config =
            Camavel_db.Pool.default_config ~max_size:2
              ~application_name:app_name (Uri.of_string admin_url)
          in
          Camavel_db.Pool.with_pool ~sw ~clock:(Eio.Stdenv.clock stdenv) ~stdenv
            ~config (fun pool ->
              let actual_app =
                Camavel_db.Query.On_pool.find ~name:"pg.show_app" pool
                  (pg_show_req "SHOW application_name")
                  ()
              in
              let actual_tz =
                Camavel_db.Query.On_pool.find ~name:"pg.show_tz" pool
                  (pg_show_req "SHOW TimeZone")
                  ()
              in
              Alcotest.(check string) "application_name" app_name actual_app;
              Alcotest.(check string) "TimeZone = UTC" "UTC" actual_tz;
              let t0 = Unix.gettimeofday () in
              Camavel_db.Pool.drain pool ~timeout_s:1.0;
              let drain_ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
              Alcotest.(check bool)
                (Printf.sprintf "drain < 500ms (got %.1fms)" drain_ms)
                true (drain_ms < 500.0);
              let draining_rejected =
                try
                  ignore
                    (Camavel_db.Query.On_pool.find ~name:"pg.post_drain" pool
                       (pg_show_req "SELECT 'nope'")
                       ());
                  false
                with Camavel_db.Error.Pool_draining -> true
              in
              Alcotest.(check bool)
                "post-drain checkout raises Pool_draining" true
                draining_rejected;
              match
                Camavel_db.Pool.Admin.pg_count_backends ~conninfo:admin_url
                  ~application_name:app_name
              with
              | Error msg ->
                  Alcotest.fail ("pg_stat_activity query error: " ^ msg)
              | Ok count ->
                  Alcotest.(check int)
                    "0 backends remaining in pg_stat_activity" 0 count)))

let test_tx_closed_concurrent_and_nested () =
  Camavel_test.Db_harness.with_postgres_pool ~max_size:1 (fun pool _uri ->
      (* 1. Escaped post-return Tx.t rejected with Tx_closed *)
      let escaped_ref : Camavel_db.Tx.t option ref = ref None in
      let _ =
        Camavel_db.Tx.transaction pool (fun tx ->
            escaped_ref := Some tx;
            Ok ())
      in
      let closed_rejected =
        match !escaped_ref with
        | None -> false
        | Some tx -> (
            try
              ignore
                (Camavel_db.Query.find ~name:"escaped.select" tx
                   (Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
                      ~oneshot:true "SELECT 1")
                   ());
              false
            with Camavel_db.Error.Tx_closed _ -> true)
      in
      Alcotest.(check bool) "escaped Tx.t raises Tx_closed" true closed_rejected;

      (* 2. Concurrent Eio.Fiber.both sharing one Tx.t raises Tx_concurrent_use *)
      let concurrent_rejected = ref false in
      let sleep_req =
        Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.string)
          ~oneshot:true "SELECT pg_sleep(0.15)::text"
      in
      let fast_req =
        Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
          ~oneshot:true "SELECT 1"
      in
      let _ =
        Camavel_db.Tx.transaction pool (fun tx ->
            Eio.Fiber.both
              (fun () ->
                ignore
                  (Camavel_db.Query.find ~name:"slow.sleep" tx sleep_req ()))
              (fun () ->
                Eio.Fiber.yield ();
                try
                  ignore
                    (Camavel_db.Query.find ~name:"fast.race" tx fast_req ())
                with Camavel_db.Error.Tx_concurrent_use _ ->
                  concurrent_rejected := true);
            Ok ())
      in
      Alcotest.(check bool)
        "concurrent fiber on same Tx.t raises Tx_concurrent_use" true
        !concurrent_rejected;

      (* 3. Nested Tx.transaction and Query.On_pool.* raise Nested_pool_checkout in < 1 ms on max_size=1 *)
      let nested_tx_ok = ref false in
      let nested_pool_ok = ref false in
      let _ =
        Camavel_db.Tx.transaction pool (fun _tx ->
            let t0 = Unix.gettimeofday () in
            (try ignore (Camavel_db.Tx.transaction pool (fun _ -> Ok ()))
             with Camavel_db.Error.Nested_pool_checkout _ ->
               let ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
               nested_tx_ok := ms < 1.0);
            let t1 = Unix.gettimeofday () in
            (try
               ignore
                 (Camavel_db.Query.On_pool.find ~name:"nested.on_pool" pool
                    fast_req ())
             with Camavel_db.Error.Nested_pool_checkout _ ->
               let ms = (Unix.gettimeofday () -. t1) *. 1000.0 in
               nested_pool_ok := ms < 1.0);
            Ok ())
      in
      Alcotest.(check bool)
        "nested Tx.transaction raises Nested_pool_checkout < 1ms" true
        !nested_tx_ok;
      Alcotest.(check bool)
        "nested On_pool raises Nested_pool_checkout < 1ms" true !nested_pool_ok)

let test_savepoint_and_on_unique dialect pool =
  let insert_user_req =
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
  in
  let count_users_req =
    Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64)
      ~oneshot:true "SELECT COUNT(*) FROM users"
  in
  let u1 = "30000000-0000-4000-8000-000000000001" in
  let u2 = "30000000-0000-4000-8000-000000000002" in
  let u3 = "30000000-0000-4000-8000-000000000003" in
  let u4 = "30000000-0000-4000-8000-000000000004" in
  if dialect = Camavel_db.Dialect.Postgres then (
    let empty =
      Caqti_request.Infix.(
        (Caqti_type.unit ->! Caqti_type.int) @@ "SELECT 1 WHERE FALSE")
    in
    let recovered =
      Camavel_db.Tx.transaction pool (fun tx ->
          try
            ignore (Camavel_db.Query.find tx empty ());
            Ok false
          with Camavel_db.Error.Db_error _ -> Ok true)
    in
    Alcotest.(check bool)
      "client cardinality error leaves PostgreSQL transaction usable" true
      (Result.get_ok recovered);
    let rejected =
      try
        ignore
          (Camavel_db.Tx.transaction pool (fun tx ->
               let insert () =
                 Camavel_db.Query.exec tx insert_user_req
                   (u1, "rollback@camavel.test", "hash1")
               in
               insert ();
               (try insert () with Camavel_db.Error.Db_error _ -> ());
               Ok ()));
        false
      with Camavel_db.Error.Db_error _ -> true
    in
    Alcotest.(check bool)
      "caught PostgreSQL error prevents successful commit" true rejected);
  let res =
    Camavel_db.Tx.transaction pool (fun tx ->
        Camavel_db.Query.exec ~name:"insert.u1" tx insert_user_req
          (u1, "dup@camavel.test", "hash1");
        (* Savepoint rollback on domain Error preserves u1 *)
        let sp_err =
          Camavel_db.Tx.savepoint tx (fun sp_tx ->
              Camavel_db.Query.exec ~name:"insert.u2" sp_tx insert_user_req
                (u2, "rolledback@camavel.test", "hash2");
              Error `Abort_inner)
        in
        Alcotest.(check bool)
          "inner savepoint returned Error" true
          (sp_err = Error `Abort_inner);
        (* savepoint_on_unique recovers 25P02 on PG and matches sqlite_columns on SQLite *)
        let dup_res =
          Camavel_db.Tx.savepoint_on_unique tx ~sqlite_columns:[ "users.email" ]
            ~constraint_:"users_email_key"
            (fun () -> `Email_taken)
            (fun sp_tx ->
              Camavel_db.Query.exec ~name:"insert.dup" sp_tx insert_user_req
                (u3, "dup@camavel.test", "hash3");
              Ok ())
        in
        Alcotest.(check bool)
          "duplicate email translated" true
          (dup_res = Error `Email_taken);
        (* Subsequent SQL in SAME transaction must succeed (proves 25P02 recovered on PG!) *)
        Camavel_db.Query.exec ~name:"insert.u4" tx insert_user_req
          (u4, "after-recovery@camavel.test", "hash4");
        (* Unrelated constraint error must be re-raised, NOT swallowed *)
        let unrelated_reraised =
          try
            ignore
              (Camavel_db.Tx.savepoint_on_unique tx
                 ~sqlite_columns:[ "posts.slug" ]
                 ~constraint_:"posts_team_slug_key"
                 (fun () -> `Wrong_match)
                 (fun sp_tx ->
                   Camavel_db.Query.exec ~name:"insert.unrelated" sp_tx
                     insert_user_req
                     (u3, "dup@camavel.test", "hash3");
                   Ok ()));
            false
          with Camavel_db.Error.Db_error _ -> true
        in
        Alcotest.(check bool)
          "unrelated constraint error re-raised" true unrelated_reraised;
        Ok (Camavel_db.Query.find ~name:"count.users" tx count_users_req ()))
  in
  match res with
  | Ok count ->
      Alcotest.(check int64) "exactly 2 users committed (u1 + u4)" 2L count
  | Error () -> Alcotest.fail "Unexpected transaction error"

let test_pool_admin_paths_and_mock_state () =
  let module P = Camavel_db.Pool in
  let path uri expected =
    Alcotest.(check string)
      ("sqlite path " ^ uri) expected
      (P.Admin.sqlite_file_path_of_uri (Uri.of_string uri))
  in
  path "sqlite3::memory:" ":memory:";
  path "sqlite::memory:" ":memory:";
  path "sqlite3:///tmp/camavel-test.sqlite3" "/tmp/camavel-test.sqlite3";
  path "sqlite3://relative/app.sqlite3" "relative/app.sqlite3";
  path "sqlite3:///tmp/x.sqlite3?mode=rwc" "/tmp/x.sqlite3";
  path "sqlite3:///tmp/space%20name.sqlite3" "/tmp/space name.sqlite3";
  let mock = P.make_mock ~dialect:Camavel_db.Dialect.Sqlite ~max_size:1 () in
  (match P.ping ~timeout_s:1.0 mock with
  | Error "mock_pool" -> ()
  | _ -> Alcotest.fail "mock pool ping should return mock_pool");
  (match P.ping ~timeout_s:0.0 mock with
  | Error "invalid_timeout" -> ()
  | _ -> Alcotest.fail "invalid ping timeout accepted");
  (match P.ping ~timeout_s:Float.nan mock with
  | Error "invalid_timeout" -> ()
  | _ -> Alcotest.fail "nan ping timeout accepted");
  P.drain mock ~timeout_s:0.05;
  (match P.ping ~timeout_s:1.0 mock with
  | Error "pool_draining" -> ()
  | _ -> Alcotest.fail "draining pool ping should fail");
  P.close mock;
  match P.ping ~timeout_s:1.0 mock with
  | Error "pool_draining" -> ()
  | _ -> Alcotest.fail "closed pool ping should fail"

let test_drain_timeout_no_mutex_poison () =
  let mdir = migrations_dir () in
  Camavel_test.Db_harness.with_sqlite_pool ~max_size:2 ~migrations_dir:mdir
    (fun pool _uri ->
      let clock = Camavel_db.Pool.Internal.clock pool in
      let leased_p, leased_r = Eio.Promise.create () in
      let release_p, release_r = Eio.Promise.create () in
      Eio.Switch.run (fun sw ->
          Eio.Fiber.fork ~sw (fun () ->
              ignore
                (Camavel_db.Tx.transaction pool (fun _tx ->
                     Eio.Promise.resolve leased_r ();
                     Eio.Promise.await release_p;
                     Ok ())));
          Eio.Promise.await leased_p;
          (* Drain times out while a lease is still held; st.mu must not be
             poisoned by the timeout cancellation. *)
          Camavel_db.Pool.drain pool ~timeout_s:0.02;
          Eio.Promise.resolve release_r ();
          Eio.Time.sleep clock 0.02);
      Alcotest.(check int)
        "in_use returns to 0 after drain timeout" 0
        (Camavel_db.Pool.stats pool).in_use)

let () =
  let mdir = migrations_dir () in
  Alcotest.run "pool_and_tx"
    [
      ( "pool_lifecycle",
        [
          Alcotest.test_case
            "drain timeout with active lease does not poison pool mutex" `Quick
            test_drain_timeout_no_mutex_poison;
        ] );
      ( "pool_init_and_drain",
        [
          Alcotest.test_case "SQLite 3 WAL pragmas" `Quick test_sqlite_pragmas;
          Alcotest.test_case "Admin SQLite paths and mock pool state" `Quick
            test_pool_admin_paths_and_mock_state;
          Alcotest.test_case "PostgreSQL 16 session UTC, app_name, and drain"
            `Quick test_pg_session_and_drain;
        ] );
      ( "tx_state_machine",
        [
          Alcotest.test_case
            "Tx_closed, Tx_concurrent_use, and Nested_pool_checkout < 1ms"
            `Quick test_tx_closed_concurrent_and_nested;
        ] );
      ( "savepoint_and_on_unique",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "savepoint rollback, 25P02 recovery, and unrelated error re-raise"
          test_savepoint_and_on_unique );
    ]
