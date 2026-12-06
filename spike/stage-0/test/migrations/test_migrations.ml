module Migrations = App.Framework.Migrations
module Ddl = App.Framework.Ddl

let pg_admin_url () =
  Sys.getenv_opt "MIGRATIONS_TEST_PG_ADMIN_URL"
  |> Option.value
       ~default:"postgresql://postgres:postgres@127.0.0.1:5432/postgres"

let pg_url_for db_name =
  Printf.sprintf "postgresql://postgres:postgres@127.0.0.1:5432/%s" db_name

let migrations_dir = "../../database/migrations"
let nontx_fixtures_dir = "migrations_nontx"
let migrate_exe = "../../bin/migrate_main.exe"

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let write_file path content =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content)

let copy_file src dst = write_file dst (read_file src)

let copy_dir_sql src_dir dst_dir =
  if not (Sys.file_exists dst_dir) then Unix.mkdir dst_dir 0o755;
  Array.iter
    (fun fname ->
      if Filename.check_suffix fname ".sql" then
        copy_file (Filename.concat src_dir fname) (Filename.concat dst_dir fname))
    (Sys.readdir src_dir)

let tmp_seq = Atomic.make 0

let make_temp_dir prefix =
  let id = Atomic.fetch_and_add tmp_seq 1 in
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "laravel_ml_gate4_%s_%d_%d" prefix (Unix.getpid ()) id)
  in
  if not (Sys.file_exists dir) then Unix.mkdir dir 0o755;
  dir

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path);
      try Unix.rmdir path with _ -> ())
    else
      try Unix.unlink path with _ -> ()

let make_sqlite_path tag =
  let id = Atomic.fetch_and_add tmp_seq 1 in
  Printf.sprintf "/tmp/laravel_ml_gate4_%s_%d_%d.sqlite3" tag (Unix.getpid ()) id

let cleanup_sqlite path =
  List.iter
    (fun p -> try Unix.unlink p with _ -> ())
    [ path; path ^ "-wal"; path ^ "-shm"; path ^ ".migrate.lock" ]

let with_fresh_pg_db name f =
  let admin = new Postgresql.connection ~conninfo:(pg_admin_url ()) () in
  let drop_db () =
    ignore
      (admin#exec
         (Printf.sprintf
            "SELECT pg_terminate_backend(pid) FROM pg_stat_activity \
             WHERE datname = '%s' AND pid <> pg_backend_pid()"
            name));
    ignore (admin#exec (Printf.sprintf "DROP DATABASE IF EXISTS %s" name))
  in
  Fun.protect
    ~finally:(fun () ->
      (try drop_db () with _ -> ());
      try admin#finish with _ -> ())
    (fun () ->
      drop_db ();
      ignore
        (admin#exec ~expect:[ Postgresql.Command_ok ]
           (Printf.sprintf "CREATE DATABASE %s" name));
      f (Uri.of_string (pg_url_for name)))

let run_pg_sql uri sql =
  let conn = new Postgresql.connection ~conninfo:(Uri.to_string uri) () in
  Fun.protect
    ~finally:(fun () -> try conn#finish with _ -> ())
    (fun () -> ignore (conn#exec ~expect:[ Postgresql.Command_ok ] sql))

let run_sqlite_sql ~sw ~env uri sql =
  match Caqti_eio_unix.connect ~sw ~stdenv:env uri with
  | Error err -> Alcotest.fail ("sqlite connect failed: " ^ Caqti_error.show err)
  | Ok conn ->
      let (module C : Caqti_eio.CONNECTION) = conn in
      Fun.protect
        ~finally:(fun () -> C.disconnect ())
        (fun () ->
          let req =
            Caqti.Template.Request.create Caqti.Template.Request.Direct
              (Caqti_type.unit, Caqti_type.unit, Caqti.Template.Row_mult.zero)
              (fun _ -> Caqti.Template.Query.lit sql)
          in
          match C.exec req () with
          | Ok () -> ()
          | Error err ->
              Alcotest.fail ("sqlite exec failed: " ^ Caqti_error.show err))

let test_sql_splitter_lexical_safety () =
  let sql =
    {|
    -- leading comment with ; semicolon
    INSERT INTO notes (body) VALUES ('hello; world ''still;quoted''');
    CREATE FUNCTION demo() RETURNS text AS $$
      BEGIN
        RETURN 'a;b';
      END;
    $$ LANGUAGE plpgsql;
    CREATE FUNCTION demo2() RETURNS text AS $fn$
      SELECT 'inner;semi';
    $fn$ LANGUAGE sql;
    /* outer /* nested ; comment */ still ; comment */
    SELECT "col;name", E'escaped\';semi' FROM t;
    -- trailing comment only;
    |}
  in
  let stmts = Migrations.split_sql_statements sql in
  Alcotest.(check int) "exactly 4 top-level statements" 4 (List.length stmts);
  Alcotest.(check bool) "first contains single-quoted semicolon" true
    (String.contains (List.nth stmts 0) ';');
  Alcotest.(check bool) "second contains dollar-quoted block" true
    (String.contains (List.nth stmts 1) ';');
  Alcotest.(check bool) "third contains tagged dollar-quoted block" true
    (String.contains (List.nth stmts 2) ';');
  Alcotest.(check bool) "fourth contains double-quoted and E-string semicolons"
    true
    (String.contains (List.nth stmts 3) ';')

let test_discovery_and_directives () =
  let dir = make_temp_dir "discover" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      (* 1. Valid base + dialect override + both directive prefixes *)
      write_file
        (Filename.concat dir "0001_init.sql")
        "-- laravel-ml: transaction=true\nSELECT 1;\n";
      write_file
        (Filename.concat dir "0001_init.sqlite.sql")
        "-- camavel: transaction=false\nSELECT 2;\n";
      (match Migrations.discover ~dialect:Postgres ~migrations_dir:dir with
       | Error err -> Alcotest.fail (Migrations.error_to_string err)
       | Ok [ mf ] ->
           Alcotest.(check bool) "pg uses Transactional" true
             (mf.tx_mode = Transactional)
       | Ok _ -> Alcotest.fail "expected 1 migration");
      (match Migrations.discover ~dialect:Sqlite ~migrations_dir:dir with
       | Error err -> Alcotest.fail (Migrations.error_to_string err)
       | Ok [ mf ] ->
           Alcotest.(check bool) "sqlite uses Non_transactional" true
             (mf.tx_mode = Non_transactional)
       | Ok _ -> Alcotest.fail "expected 1 migration");

      (* 2. Late directive after SQL token must fail with exit 2 *)
      write_file
        (Filename.concat dir "0002_bad_late.sql")
        "SELECT 1;\n-- laravel-ml: transaction=false\n";
      (match Migrations.discover ~dialect:Postgres ~migrations_dir:dir with
       | Error (Invalid_migration_dir _ as e) ->
           Alcotest.(check int) "late directive exit 2" 2
             (Migrations.exit_code_of_error e)
       | _ -> Alcotest.fail "expected Invalid_migration_dir for late directive");
      Unix.unlink (Filename.concat dir "0002_bad_late.sql");

      (* 3. Orphaned dialect override must fail with exit 2 *)
      write_file
        (Filename.concat dir "0003_orphan.sqlite.sql")
        "SELECT 1;\n";
      (match Migrations.discover ~dialect:Sqlite ~migrations_dir:dir with
       | Error (Invalid_migration_dir _ as e) ->
           Alcotest.(check int) "orphan override exit 2" 2
             (Migrations.exit_code_of_error e)
       | _ -> Alcotest.fail "expected Invalid_migration_dir for orphan override");
      Unix.unlink (Filename.concat dir "0003_orphan.sqlite.sql");

      (* 4. Duplicate version with conflicting slug must fail with exit 2 *)
      write_file
        (Filename.concat dir "0001_conflict.sql")
        "SELECT 1;\n";
      match Migrations.discover ~dialect:Postgres ~migrations_dir:dir with
      | Error (Invalid_migration_dir _ as e) ->
          Alcotest.(check int) "duplicate version exit 2" 2
            (Migrations.exit_code_of_error e)
      | _ -> Alcotest.fail "expected Invalid_migration_dir for duplicate version")

let test_up_idempotency_and_tamper () =
  let work_dir = make_temp_dir "tamper" in
  copy_dir_sql migrations_dir work_dir;
  let sqlite_path = make_sqlite_path "tamper" in
  let sqlite_uri = Uri.of_string ("sqlite3://" ^ sqlite_path) in
  Fun.protect
    ~finally:(fun () ->
      rm_rf work_dir;
      cleanup_sqlite sqlite_path)
    (fun () ->
      with_fresh_pg_db "laravel_ml_gate4_test_tamper" (fun pg_uri ->
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let caqti_env = (env :> Caqti_eio.stdenv) in
        let cfg = { Migrations.default_config with migrations_dir = work_dir } in

        (* Apply 0001..0004 on PG and SQLite *)
        (match Migrations.up ~sw ~env:caqti_env ~database_url:pg_uri ~config:cfg with
         | Error err -> Alcotest.fail (Migrations.error_to_string err)
         | Ok s ->
             Alcotest.(check (list string)) "pg applied 0001..0004"
               [ "0001"; "0002"; "0003"; "0004" ] s.applied_versions);
        (match Migrations.up ~sw ~env:caqti_env ~database_url:pg_uri ~config:cfg with
         | Error err -> Alcotest.fail (Migrations.error_to_string err)
         | Ok s ->
             Alcotest.(check (list string)) "pg re-run applies 0" []
               s.applied_versions;
             Alcotest.(check int) "pg already_applied = 4" 4
               s.already_applied_count);

        (match
           Migrations.up ~sw ~env:caqti_env ~database_url:sqlite_uri ~config:cfg
         with
         | Error err -> Alcotest.fail (Migrations.error_to_string err)
         | Ok s ->
             Alcotest.(check (list string)) "sqlite applied 0001..0004"
               [ "0001"; "0002"; "0003"; "0004" ] s.applied_versions);

        (* Tamper with applied 0002 + add pending 0005 *)
        let p0002_pg = Filename.concat work_dir "0002_create_posts.sql" in
        write_file p0002_pg (read_file p0002_pg ^ "\n-- tampered\n");
        let p0002_sq = Filename.concat work_dir "0002_create_posts.sqlite.sql" in
        write_file p0002_sq (read_file p0002_sq ^ "\n-- tampered\n");
        write_file
          (Filename.concat work_dir "0005_should_not_run.sql")
          "CREATE TABLE should_not_exist (id INTEGER PRIMARY KEY);\n";

        (* PG up rejects with exit code 3 *)
        (match Migrations.up ~sw ~env:caqti_env ~database_url:pg_uri ~config:cfg with
         | Error (Checksum_mismatch { version; expected; actual; _ } as e) ->
             Alcotest.(check string) "pg mismatch version" "0002" version;
             Alcotest.(check int) "pg mismatch exit 3" 3
               (Migrations.exit_code_of_error e);
             Alcotest.(check bool) "digests differ and are 64 hex chars" true
               (expected <> actual
                && String.length expected = 64
                && String.length actual = 64)
         | _ -> Alcotest.fail "expected Checksum_mismatch on PG");

        (* PG status reports Checksum_mismatch for 0002 and Pending for 0005 *)
        (match
           Migrations.status ~sw ~env:caqti_env ~database_url:pg_uri ~config:cfg
         with
         | Error err -> Alcotest.fail (Migrations.error_to_string err)
         | Ok entries ->
             let e0002 =
               List.find
                 (fun (e : Migrations.status_entry) -> e.version = "0002")
                 entries
             in
             let e0005 =
               List.find
                 (fun (e : Migrations.status_entry) -> e.version = "0005")
                 entries
             in
             (match e0002.status with
              | Checksum_mismatch _ -> ()
              | _ -> Alcotest.fail "expected 0002 status = Checksum_mismatch");
             Alcotest.(check bool) "0005 remained Pending (never executed)" true
               (e0005.status = Pending));

        (* SQLite up rejects with exit code 3 *)
        match
          Migrations.up ~sw ~env:caqti_env ~database_url:sqlite_uri ~config:cfg
        with
        | Error (Checksum_mismatch { version; _ } as e) ->
            Alcotest.(check string) "sqlite mismatch version" "0002" version;
            Alcotest.(check int) "sqlite mismatch exit 3" 3
              (Migrations.exit_code_of_error e)
        | _ -> Alcotest.fail "expected Checksum_mismatch on SQLite"))

let test_pg_advisory_lock_contention_and_race () =
  let db_name = "laravel_ml_gate4_test_lock" in
  with_fresh_pg_db db_name (fun pg_uri ->
    let lock_key = Migrations.derive_advisory_lock_key ~database_name:db_name in
    (* 1. Hold advisory lock on connection A; runner must time out with exit 6 *)
    let holder = new Postgresql.connection ~conninfo:(Uri.to_string pg_uri) () in
    Fun.protect
      ~finally:(fun () ->
        (try
           ignore
             (holder#exec
                (Printf.sprintf "SELECT pg_advisory_unlock(%Ld)" lock_key))
         with _ -> ());
        try holder#finish with _ -> ())
      (fun () ->
        let res =
          holder#exec ~expect:[ Postgresql.Tuples_ok ]
            (Printf.sprintf "SELECT pg_advisory_lock(%Ld)" lock_key)
        in
        Alcotest.(check int) "holder acquired lock" 1 res#ntuples;
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let cfg =
          {
            Migrations.default_config with
            migrations_dir;
            lock_timeout_ms = 400;
          }
        in
        let t0 = Unix.gettimeofday () in
        let up_res =
          Migrations.up ~sw ~env:(env :> Caqti_eio.stdenv) ~database_url:pg_uri
            ~config:cfg
        in
        let elapsed_ms = int_of_float ((Unix.gettimeofday () -. t0) *. 1000.0) in
        match up_res with
        | Error (Lock_timeout _ as e) ->
            Alcotest.(check int) "lock timeout exit 6" 6
              (Migrations.exit_code_of_error e);
            Alcotest.(check bool) "elapsed within 350..1200ms" true
              (elapsed_ms >= 350 && elapsed_ms <= 1200)
        | _ -> Alcotest.fail "expected Lock_timeout while advisory lock held");

    (* 2. Two concurrent spike-migrate processes against fresh DB serialize cleanly *)
    let out1 =
      Filename.concat (Filename.get_temp_dir_name ())
        (Printf.sprintf "laravel_ml_gate4_race1_%d.json" (Unix.getpid ()))
    in
    let out2 =
      Filename.concat (Filename.get_temp_dir_name ())
        (Printf.sprintf "laravel_ml_gate4_race2_%d.json" (Unix.getpid ()))
    in
    Fun.protect
      ~finally:(fun () ->
        (try Unix.unlink out1 with _ -> ());
        try Unix.unlink out2 with _ -> ())
      (fun () ->
        let spawn out_path =
          let fd =
            Unix.openfile out_path
              [ Unix.O_CREAT; Unix.O_WRONLY; Unix.O_TRUNC ]
              0o644
          in
          let argv =
            [|
              migrate_exe;
              "up";
              "--database-url";
              Uri.to_string pg_uri;
              "--migrations-dir";
              migrations_dir;
              "--lock-timeout-ms";
              "5000";
              "--json";
            |]
          in
          let pid = Unix.create_process migrate_exe argv Unix.stdin fd Unix.stderr in
          Unix.close fd;
          pid
        in
        let rec waitpid_eintr pid =
          try Unix.waitpid [] pid
          with Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_eintr pid
        in
        let p1 = spawn out1 in
        let p2 = spawn out2 in
        let _, st1 = waitpid_eintr p1 in
        let _, st2 = waitpid_eintr p2 in
        Alcotest.(check bool) "process 1 exited 0" true (st1 = Unix.WEXITED 0);
        Alcotest.(check bool) "process 2 exited 0" true (st2 = Unix.WEXITED 0);
        let j1 = Yojson.Safe.from_string (read_file out1) in
        let j2 = Yojson.Safe.from_string (read_file out2) in
        let c1 =
          Yojson.Safe.Util.(j1 |> member "appliedCount" |> to_int)
        in
        let c2 =
          Yojson.Safe.Util.(j2 |> member "appliedCount" |> to_int)
        in
        Alcotest.(check int) "total applied across both processes = 4" 4 (c1 + c2);
        Alcotest.(check bool) "one process applied 4 and the other applied 0" true
          ((c1 = 4 && c2 = 0) || (c1 = 0 && c2 = 4))))

let test_sqlite_immediate_lock_contention () =
  let sqlite_path = make_sqlite_path "lock" in
  let sqlite_uri = Uri.of_string ("sqlite3://" ^ sqlite_path) in
  Fun.protect
    ~finally:(fun () -> cleanup_sqlite sqlite_path)
    (fun () ->
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let clock = Eio.Stdenv.clock env in
      let caqti_env = (env :> Caqti_eio.stdenv) in
      (* Initialize DB file so WAL mode is established before lock contention *)
      run_sqlite_sql ~sw ~env:caqti_env sqlite_uri
        "PRAGMA journal_mode = WAL; CREATE TABLE _lock_probe (x INTEGER); DROP TABLE _lock_probe;";

      (* 1. Hold BEGIN IMMEDIATE across the 400ms timeout *)
      let conn_a =
        match Caqti_eio_unix.connect ~sw ~stdenv:caqti_env sqlite_uri with
        | Ok c -> c
        | Error err -> Alcotest.fail (Caqti_error.show err)
      in
      let (module CA : Caqti_eio.CONNECTION) = conn_a in
      let exec_a sql =
        let req =
          Caqti.Template.Request.create Caqti.Template.Request.Direct
            (Caqti_type.unit, Caqti_type.unit, Caqti.Template.Row_mult.zero)
            (fun _ -> Caqti.Template.Query.lit sql)
        in
        match CA.exec req () with
        | Ok () -> ()
        | Error err -> Alcotest.fail (Caqti_error.show err)
      in
      Fun.protect
        ~finally:(fun () -> CA.disconnect ())
        (fun () ->
          exec_a "BEGIN IMMEDIATE";
          let cfg_short =
            {
              Migrations.default_config with
              migrations_dir;
              lock_timeout_ms = 400;
            }
          in
          let res_timeout =
            Migrations.up ~sw ~env:caqti_env ~database_url:sqlite_uri
              ~config:cfg_short
          in
          exec_a "ROLLBACK";
          (match res_timeout with
           | Error (Lock_timeout _ as e) ->
               Alcotest.(check int) "sqlite lock timeout exit 6" 6
                 (Migrations.exit_code_of_error e)
           | _ -> Alcotest.fail "expected Lock_timeout on SQLite held lock");

          (* 2. Hold BEGIN IMMEDIATE for 150ms then release; runner must succeed *)
          exec_a "BEGIN IMMEDIATE";
          let cfg_retry =
            {
              Migrations.default_config with
              migrations_dir;
              lock_timeout_ms = 1500;
            }
          in
          let up_res = ref None in
          Eio.Fiber.both
            (fun () ->
              Eio.Time.sleep clock 0.15;
              exec_a "COMMIT")
            (fun () ->
              up_res :=
                Some
                  (Migrations.up ~sw ~env:caqti_env ~database_url:sqlite_uri
                     ~config:cfg_retry));
          match !up_res with
          | Some (Ok summary) ->
              Alcotest.(check (list string)) "applied after lock release"
                [ "0001"; "0002"; "0003"; "0004" ] summary.applied_versions
          | Some (Error err) -> Alcotest.fail (Migrations.error_to_string err)
          | None -> Alcotest.fail "no result"))

let test_nontx_concurrent_index_and_recovery () =
  let work_dir = make_temp_dir "nontx" in
  copy_dir_sql migrations_dir work_dir;
  copy_file
    (Filename.concat nontx_fixtures_dir "0005_concurrent_posts_title_idx.sql")
    (Filename.concat work_dir "0005_concurrent_posts_title_idx.sql");
  copy_file
    (Filename.concat nontx_fixtures_dir
       "0005_concurrent_posts_title_idx.sqlite.sql")
    (Filename.concat work_dir "0005_concurrent_posts_title_idx.sqlite.sql");
  Fun.protect
    ~finally:(fun () -> rm_rf work_dir)
    (fun () ->
      with_fresh_pg_db "laravel_ml_gate4_test_nontx" (fun pg_uri ->
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let caqti_env = (env :> Caqti_eio.stdenv) in
        let cfg = { Migrations.default_config with migrations_dir = work_dir } in

        (* 1. Apply 0001..0005 including CREATE INDEX CONCURRENTLY *)
        (match Migrations.up ~sw ~env:caqti_env ~database_url:pg_uri ~config:cfg with
         | Error err -> Alcotest.fail (Migrations.error_to_string err)
         | Ok s ->
             Alcotest.(check (list string)) "applied 0001..0005"
               [ "0001"; "0002"; "0003"; "0004"; "0005" ] s.applied_versions);

        (* 2. Add broken non-tx 0006 -> fails exit 1 leaving failed_nontx *)
        copy_file
          (Filename.concat nontx_fixtures_dir "0006_broken_nontx.sql")
          (Filename.concat work_dir "0006_broken_nontx.sql");
        (match Migrations.up ~sw ~env:caqti_env ~database_url:pg_uri ~config:cfg with
         | Error
             (Sql_execution_failed
                { version; statement_index; tx_mode = Non_transactional; _ } as e)
           ->
             Alcotest.(check string) "failed version 0006" "0006" version;
             Alcotest.(check int) "failed at statement 2" 2 statement_index;
             Alcotest.(check int) "exit 1" 1 (Migrations.exit_code_of_error e)
         | _ -> Alcotest.fail "expected Sql_execution_failed on 0006");

        (* 3. Subsequent up is blocked with exit 4 *)
        (match Migrations.up ~sw ~env:caqti_env ~database_url:pg_uri ~config:cfg with
         | Error (Blocked_by_failed_nontx { version; _ } as e) ->
             Alcotest.(check string) "blocked by 0006" "0006" version;
             Alcotest.(check int) "blocked exit 4" 4
               (Migrations.exit_code_of_error e)
         | _ -> Alcotest.fail "expected Blocked_by_failed_nontx");

        (* 4. Resolve with --delete-record, fix 0006, and recover cleanly *)
        (match
           Migrations.resolve_failed_nontx ~sw ~env:caqti_env
             ~database_url:pg_uri ~config:cfg ~version:"0006"
             ~action:`Delete_record
         with
         | Error err -> Alcotest.fail (Migrations.error_to_string err)
         | Ok () -> ());
        write_file
          (Filename.concat work_dir "0006_broken_nontx.sql")
          "-- camavel: transaction=false\nDROP TABLE IF EXISTS _nontx_step1_probe;\n";
        match Migrations.up ~sw ~env:caqti_env ~database_url:pg_uri ~config:cfg with
        | Error err -> Alcotest.fail (Migrations.error_to_string err)
        | Ok s ->
            Alcotest.(check (list string)) "recovered 0006" [ "0006" ]
              s.applied_versions))

let test_catalog_drift_pg_and_sqlite () =
  let sqlite_path = make_sqlite_path "drift" in
  let sqlite_uri = Uri.of_string ("sqlite3://" ^ sqlite_path) in
  Fun.protect
    ~finally:(fun () -> cleanup_sqlite sqlite_path)
    (fun () ->
      with_fresh_pg_db "laravel_ml_gate4_test_drift" (fun pg_uri ->
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let caqti_env = (env :> Caqti_eio.stdenv) in
        let cfg = { Migrations.default_config with migrations_dir } in

        (* Clean PG + SQLite drift checks *)
        ignore
          (Migrations.up ~sw ~env:caqti_env ~database_url:pg_uri ~config:cfg
           |> Result.get_ok);
        ignore
          (Migrations.up ~sw ~env:caqti_env ~database_url:sqlite_uri ~config:cfg
           |> Result.get_ok);

        let pg_clean =
          Migrations.check_drift ~sw ~env:caqti_env ~database_url:pg_uri
            ~config:cfg
          |> Result.get_ok
        in
        Alcotest.(check bool) "pg clean matches" true pg_clean.matches;
        Alcotest.(check int) "pg clean 0 diffs" 0 (List.length pg_clean.diffs);

        let sq_clean =
          Migrations.check_drift ~sw ~env:caqti_env ~database_url:sqlite_uri
            ~config:cfg
          |> Result.get_ok
        in
        Alcotest.(check bool) "sqlite clean matches" true sq_clean.matches;
        Alcotest.(check int) "sqlite clean 0 diffs" 0
          (List.length sq_clean.diffs);

        (* Inject out-of-band DDL drift on both engines *)
        run_pg_sql pg_uri "ALTER TABLE posts ADD COLUMN rogue_col TEXT;";
        run_pg_sql pg_uri "DROP INDEX idx_post_attachments_post_id;";
        run_sqlite_sql ~sw ~env:caqti_env sqlite_uri
          "ALTER TABLE posts ADD COLUMN rogue_col TEXT;";
        run_sqlite_sql ~sw ~env:caqti_env sqlite_uri
          "DROP INDEX idx_post_attachments_post_id;";

        let assert_drifted label (r : Migrations.drift_report) =
          Alcotest.(check bool) (label ^ " matches=false") false r.matches;
          Alcotest.(check bool) (label ^ " fingerprints differ") true
            (r.live_fingerprint <> r.expected_fingerprint);
          let has_col =
            List.exists
              (fun (d : Migrations.drift_diff) ->
                d.object_kind = Column
                && d.table_name = "posts"
                && d.object_name = "rogue_col")
              r.diffs
          in
          let has_idx =
            List.exists
              (fun (d : Migrations.drift_diff) ->
                d.object_kind = Index
                && d.table_name = "post_attachments"
                && d.object_name = "idx_post_attachments_post_id")
              r.diffs
          in
          Alcotest.(check bool) (label ^ " reports posts.rogue_col") true
            has_col;
          Alcotest.(check bool)
            (label ^ " reports idx_post_attachments_post_id") true has_idx
        in
        let pg_drifted =
          Migrations.check_drift ~sw ~env:caqti_env ~database_url:pg_uri
            ~config:cfg
          |> Result.get_ok
        in
        let sq_drifted =
          Migrations.check_drift ~sw ~env:caqti_env ~database_url:sqlite_uri
            ~config:cfg
          |> Result.get_ok
        in
        assert_drifted "pg" pg_drifted;
        assert_drifted "sqlite" sq_drifted))

let test_candidate_a_vs_candidate_b_parity () =
  let sq_a = make_sqlite_path "cand_a" in
  let sq_b = make_sqlite_path "cand_b" in
  let sq_a_uri = Uri.of_string ("sqlite3://" ^ sq_a) in
  let sq_b_uri = Uri.of_string ("sqlite3://" ^ sq_b) in
  Fun.protect
    ~finally:(fun () ->
      cleanup_sqlite sq_a;
      cleanup_sqlite sq_b)
    (fun () ->
      with_fresh_pg_db "laravel_ml_gate4_test_canda" (fun pg_a_uri ->
        with_fresh_pg_db "laravel_ml_gate4_test_candb" (fun pg_b_uri ->
          Eio_main.run @@ fun env ->
          Eio.Switch.run @@ fun sw ->
          let caqti_env = (env :> Caqti_eio.stdenv) in
          let cfg = { Migrations.default_config with migrations_dir } in

          (* Discover 0001..0004 (Candidate A) and build 0001..0003 + Candidate B 0004 *)
          let pg_a_migs =
            Migrations.discover ~dialect:Postgres ~migrations_dir |> Result.get_ok
          in
          let pg_0001_0003 =
            List.filter
              (fun (m : Migrations.migration_file) -> m.version <> "0004")
              pg_a_migs
          in
          let pg_b_migs =
            pg_0001_0003
            @ [
                Ddl.to_migration_file ~dialect:Postgres
                  Ddl.m0004_add_post_subtitle_and_attachment_ref;
              ]
          in

          let sq_a_migs =
            Migrations.discover ~dialect:Sqlite ~migrations_dir |> Result.get_ok
          in
          let sq_0001_0003 =
            List.filter
              (fun (m : Migrations.migration_file) -> m.version <> "0004")
              sq_a_migs
          in
          let sq_b_migs =
            sq_0001_0003
            @ [
                Ddl.to_migration_file ~dialect:Sqlite
                  Ddl.m0004_add_post_subtitle_and_attachment_ref;
              ]
          in

          ignore
            (Migrations.up_migrations ~sw ~env:caqti_env ~database_url:pg_a_uri
               ~config:cfg ~migrations:pg_a_migs
             |> Result.get_ok);
          ignore
            (Migrations.up_migrations ~sw ~env:caqti_env ~database_url:pg_b_uri
               ~config:cfg ~migrations:pg_b_migs
             |> Result.get_ok);
          ignore
            (Migrations.up_migrations ~sw ~env:caqti_env ~database_url:sq_a_uri
               ~config:cfg ~migrations:sq_a_migs
             |> Result.get_ok);
          ignore
            (Migrations.up_migrations ~sw ~env:caqti_env ~database_url:sq_b_uri
               ~config:cfg ~migrations:sq_b_migs
             |> Result.get_ok);

          let pg_fp_a =
            Migrations.inspect_catalog_fingerprint ~sw ~env:caqti_env
              ~database_url:pg_a_uri
            |> Result.get_ok
          in
          let pg_fp_b =
            Migrations.inspect_catalog_fingerprint ~sw ~env:caqti_env
              ~database_url:pg_b_uri
            |> Result.get_ok
          in
          let sq_fp_a =
            Migrations.inspect_catalog_fingerprint ~sw ~env:caqti_env
              ~database_url:sq_a_uri
            |> Result.get_ok
          in
          let sq_fp_b =
            Migrations.inspect_catalog_fingerprint ~sw ~env:caqti_env
              ~database_url:sq_b_uri
            |> Result.get_ok
          in

          Alcotest.(check string) "PG Candidate A == Candidate B fingerprint"
            pg_fp_a pg_fp_b;
          Alcotest.(check string) "SQLite Candidate A == Candidate B fingerprint"
            sq_fp_a sq_fp_b;

          (* Also verify cross-candidate drift check passes with zero diffs *)
          let pg_cross =
            Migrations.check_drift_with_migrations ~sw ~env:caqti_env
              ~database_url:pg_b_uri ~config:cfg ~migrations:pg_b_migs
            |> Result.get_ok
          in
          Alcotest.(check bool) "PG Candidate B drift clean" true
            pg_cross.matches;
          Alcotest.(check int) "PG Candidate B 0 diffs" 0
            (List.length pg_cross.diffs);
          let sq_cross =
            Migrations.check_drift_with_migrations ~sw ~env:caqti_env
              ~database_url:sq_b_uri ~config:cfg ~migrations:sq_b_migs
            |> Result.get_ok
          in
          Alcotest.(check bool) "SQLite Candidate B drift clean" true
            sq_cross.matches;
          Alcotest.(check int) "SQLite Candidate B 0 diffs" 0
            (List.length sq_cross.diffs);

          (* Also verify full Ddl.starter_migrations (0001..0004) produces identical catalog fingerprints *)
          let pg_all_ddl =
            List.map (Ddl.to_migration_file ~dialect:Postgres)
              Ddl.starter_migrations
          in
          let sq_all_ddl =
            List.map (Ddl.to_migration_file ~dialect:Sqlite)
              Ddl.starter_migrations
          in
          with_fresh_pg_db "laravel_ml_gate4_test_ddlfull" (fun pg_ddl_uri ->
            ignore
              (Migrations.up_migrations ~sw ~env:caqti_env
                 ~database_url:pg_ddl_uri ~config:cfg ~migrations:pg_all_ddl
               |> Result.get_ok);
            let pg_fp_ddl =
              Migrations.inspect_catalog_fingerprint ~sw ~env:caqti_env
                ~database_url:pg_ddl_uri
              |> Result.get_ok
            in
            Alcotest.(check string) "PG full DDL == Candidate A fingerprint"
              pg_fp_a pg_fp_ddl);
          let sq_ddl = make_sqlite_path "ddl_full" in
          let sq_ddl_uri = Uri.of_string ("sqlite3://" ^ sq_ddl) in
          Fun.protect
            ~finally:(fun () -> cleanup_sqlite sq_ddl)
            (fun () ->
              ignore
                (Migrations.up_migrations ~sw ~env:caqti_env
                   ~database_url:sq_ddl_uri ~config:cfg ~migrations:sq_all_ddl
                 |> Result.get_ok);
              let sq_fp_ddl =
                Migrations.inspect_catalog_fingerprint ~sw ~env:caqti_env
                  ~database_url:sq_ddl_uri
                |> Result.get_ok
              in
              Alcotest.(check string) "SQLite full DDL == Candidate A fingerprint"
                sq_fp_a sq_fp_ddl))))

let test_http_boot_isolation () =
  let main_src = read_file "../../bin/main.ml" in
  let contains needle haystack =
    let hlen = String.length haystack and nlen = String.length needle in
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0
  in
  Alcotest.(check bool) "bin/main.ml does not reference Migrations.up" false
    (contains "Migrations.up" main_src);
  let sqlite_path = make_sqlite_path "boot_isolation" in
  let sqlite_uri = Uri.of_string ("sqlite3://" ^ sqlite_path) in
  Fun.protect
    ~finally:(fun () -> cleanup_sqlite sqlite_path)
    (fun () ->
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let caqti_env = (env :> Caqti_eio.stdenv) in
      let cfg = { Migrations.default_config with migrations_dir } in
      (* On an empty unmigrated DB, read-only status sees all pending and never creates schema_migrations *)
      let entries =
        Migrations.status ~sw ~env:caqti_env ~database_url:sqlite_uri
          ~config:cfg
        |> Result.get_ok
      in
      Alcotest.(check bool) "all migrations remain pending on fresh DB" true
        (List.for_all (fun (e : Migrations.status_entry) -> e.status = Pending)
           entries))

let () =
  Alcotest.run "migrations_suite"
    [
      ( "lexical_and_discovery",
        [
          Alcotest.test_case "SQL splitter lexical quoting safety" `Quick
            test_sql_splitter_lexical_safety;
          Alcotest.test_case "filename discovery and header directives" `Quick
            test_discovery_and_directives;
          Alcotest.test_case "HTTP boot isolation" `Quick
            test_http_boot_isolation;
        ] );
      ( "live_databases",
        [
          Alcotest.test_case "up idempotency and SHA-256 tamper rejection" `Quick
            test_up_idempotency_and_tamper;
          Alcotest.test_case "PG advisory lock timeout and two-process race"
            `Quick test_pg_advisory_lock_contention_and_race;
          Alcotest.test_case "SQLite BEGIN IMMEDIATE lock contention" `Quick
            test_sqlite_immediate_lock_contention;
          Alcotest.test_case
            "non-transactional concurrent index and failed_nontx recovery" `Quick
            test_nontx_concurrent_index_and_recovery;
          Alcotest.test_case "live catalog drift on PG and SQLite" `Quick
            test_catalog_drift_pg_and_sqlite;
          Alcotest.test_case "Candidate A vs Candidate B catalog parity" `Quick
            test_candidate_a_vs_candidate_b_parity;
        ] );
    ]
