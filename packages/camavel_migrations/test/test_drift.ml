module Drift = Camavel_migrations.Drift

let default_pg_admin_url =
  "postgresql://postgres:postgres@127.0.0.1:5432/postgres"

let is_pg_url s =
  let t = String.lowercase_ascii (String.trim s) in
  String.starts_with ~prefix:"postgres://" t
  || String.starts_with ~prefix:"postgresql://" t

let first_pg_env () =
  let rec pick = function
    | [] -> None
    | k :: rest -> (
        match Sys.getenv_opt k with
        | Some u when is_pg_url u -> Some (String.trim u)
        | _ -> pick rest)
  in
  pick
    [
      "TEST_PG_ADMIN_URL";
      "CAMAVEL_TEST_PG_URL";
      "TEST_DATABASE_URL";
      "DATABASE_URL";
    ]

let pg_admin_url () =
  Option.value (first_pg_env ()) ~default:default_pg_admin_url

let skip_unless_pg () =
  if Option.is_none (first_pg_env ()) then
    match
      Camavel_db.Pool.Admin.pg_exec ~conninfo:(pg_admin_url ()) "SELECT 1"
    with
    | Ok () -> ()
    | Error _ -> Alcotest.skip ()

let resolve_existing candidates =
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> List.hd candidates

let starter_migrations_dir =
  resolve_existing
    [ "../../../starter/database/migrations"; "starter/database/migrations" ]

let cli_exe =
  resolve_existing
    [
      "../../camavel_cli/bin/main.exe";
      "_build/default/packages/camavel_cli/bin/main.exe";
    ]

let unique_counter = Atomic.make 0

let next_suffix () =
  let n = Atomic.fetch_and_add unique_counter 1 + 1 in
  Printf.sprintf "%d_%d_%d" (Unix.getpid ())
    (int_of_float (Unix.gettimeofday () *. 1000.0) mod 1_000_000)
    n

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path

let remove_if_exists path =
  if Sys.file_exists path then try Sys.remove path with _ -> ()

let with_temp_dir f =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      ("camavel_drift_" ^ next_suffix ())
  in
  Unix.mkdir dir 0o755;
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () -> f dir)

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let write_file path content =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content)

let copy_files ~src ~dst files =
  List.iter
    (fun fname ->
      write_file
        (Filename.concat dst fname)
        (read_file (Filename.concat src fname)))
    files

let copy_all_starter ~dst =
  Array.iter
    (fun fname ->
      let sp = Filename.concat starter_migrations_dir fname in
      if not (Sys.is_directory sp) then
        write_file (Filename.concat dst fname) (read_file sp))
    (Sys.readdir starter_migrations_dir)

let copy_starter_up_to ~max_prefix ~dst =
  Array.iter
    (fun fname ->
      let sp = Filename.concat starter_migrations_dir fname in
      if
        (not (Sys.is_directory sp))
        && String.length fname >= 4
        && String.sub fname 0 4 <= max_prefix
      then write_file (Filename.concat dst fname) (read_file sp))
    (Sys.readdir starter_migrations_dir)

let with_temp_sqlite f =
  let path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_drift_t_%s.sqlite3" (next_suffix ()))
  in
  let url = "sqlite3://" ^ path in
  Fun.protect
    ~finally:(fun () ->
      remove_if_exists path;
      remove_if_exists (path ^ "-wal");
      remove_if_exists (path ^ "-shm");
      remove_if_exists (path ^ ".migrate.lock"))
    (fun () -> f ~path ~url)

let with_temp_pg_schema f =
  skip_unless_pg ();
  let admin_url = pg_admin_url () in
  let schema = "camavel_drift_test_" ^ next_suffix () in
  let create_sql = Printf.sprintf "CREATE SCHEMA \"%s\"" schema in
  let drop_sql = Printf.sprintf "DROP SCHEMA IF EXISTS \"%s\" CASCADE" schema in
  (match Camavel_db.Pool.Admin.pg_exec ~conninfo:admin_url create_sql with
  | Ok () -> ()
  | Error msg -> Alcotest.failf "Could not create temp PG schema: %s" msg);
  Fun.protect
    ~finally:(fun () ->
      ignore (Camavel_db.Pool.Admin.pg_exec ~conninfo:admin_url drop_sql))
    (fun () -> f ~admin_url ~schema)

let read_all_fd fd =
  let ic = Unix.in_channel_of_descr fd in
  let buf = Buffer.create 512 in
  (try
     while true do
       Buffer.add_string buf (input_line ic);
       Buffer.add_char buf '\n'
     done
   with End_of_file -> ());
  close_in_noerr ic;
  Buffer.contents buf

let rec waitpid_retry pid =
  try Unix.waitpid [] pid
  with Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_retry pid

let run_cli args =
  let out_r, out_w = Unix.pipe () in
  let err_r, err_w = Unix.pipe () in
  let argv = Array.of_list (cli_exe :: args) in
  let pid = Unix.create_process cli_exe argv Unix.stdin out_w err_w in
  Unix.close out_w;
  Unix.close err_w;
  let stdout_s = read_all_fd out_r in
  let stderr_s = read_all_fd err_r in
  let _, status = waitpid_retry pid in
  let code =
    match status with
    | Unix.WEXITED n -> n
    | Unix.WSIGNALED s -> 128 + s
    | Unix.WSTOPPED s -> 128 + s
  in
  (code, stdout_s, stderr_s)

let parse_json stdout_s =
  let lines =
    String.split_on_char '\n' (String.trim stdout_s)
    |> List.filter (fun s -> s <> "")
  in
  Alcotest.(check int) "single-line JSON on stdout" 1 (List.length lines);
  Yojson.Safe.from_string (List.hd lines)

let exec_on_db ~database_url ?schema sql =
  Eio_main.run (fun env ->
      Eio.Switch.run (fun sw ->
          let uri = Uri.of_string database_url in
          let conn =
            Result.get_ok
              (Caqti_eio_unix.connect ~sw ~stdenv:(env :> Caqti_eio.stdenv) uri)
          in
          let (module C : Caqti_eio.CONNECTION) = conn in
          Fun.protect
            ~finally:(fun () -> C.disconnect ())
            (fun () ->
              let exec s =
                let req =
                  Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
                    ~oneshot:true s
                in
                C.exec req ()
              in
              (match schema with
              | Some s ->
                  ignore (exec (Printf.sprintf "SET search_path TO \"%s\"" s))
              | None -> ignore (exec "PRAGMA foreign_keys = ON"));
              exec sql)))

let query_int_on_db ~database_url ?schema sql =
  Eio_main.run (fun env ->
      Eio.Switch.run (fun sw ->
          let uri = Uri.of_string database_url in
          let conn =
            Result.get_ok
              (Caqti_eio_unix.connect ~sw ~stdenv:(env :> Caqti_eio.stdenv) uri)
          in
          let (module C : Caqti_eio.CONNECTION) = conn in
          Fun.protect
            ~finally:(fun () -> C.disconnect ())
            (fun () ->
              (match schema with
              | Some s ->
                  let req =
                    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
                      ~oneshot:true
                      (Printf.sprintf "SET search_path TO \"%s\"" s)
                  in
                  ignore (C.exec req ())
              | None -> ());
              let req =
                Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
                  ~oneshot:true sql
              in
              Result.get_ok (C.find req ()))))

(* -------------------------------------------------------------------------- *)
(* Clean check-drift + zero temp schema/file leftovers                        *)
(* -------------------------------------------------------------------------- *)

let with_temp_pg_db f =
  skip_unless_pg ();
  let base_url = pg_admin_url () in
  let base_uri = Uri.of_string base_url in
  let base_conninfo = Camavel_db.Pool.Admin.pg_conninfo_of_uri base_uri in
  let db_name = "camavel_drift_db_" ^ next_suffix () in
  let create_sql = Printf.sprintf "CREATE DATABASE \"%s\"" db_name in
  let drop_sql = Printf.sprintf "DROP DATABASE IF EXISTS \"%s\"" db_name in
  (match Camavel_db.Pool.Admin.pg_exec ~conninfo:base_conninfo create_sql with
  | Ok () -> ()
  | Error msg -> Alcotest.failf "Could not create temp PG db: %s" msg);
  let db_url = Uri.with_path base_uri ("/" ^ db_name) |> Uri.to_string in
  let schema = "camavel_drift_test_" ^ next_suffix () in
  (match
     Camavel_db.Pool.Admin.pg_exec ~conninfo:db_url
       (Printf.sprintf "CREATE SCHEMA \"%s\"" schema)
   with
  | Ok () -> ()
  | Error msg -> Alcotest.failf "Could not create temp PG schema: %s" msg);
  Fun.protect
    ~finally:(fun () ->
      ignore
        (Camavel_db.Pool.Admin.pg_exec ~conninfo:base_conninfo
           (Printf.sprintf
              "SELECT pg_terminate_backend(pid) FROM pg_stat_activity WHERE \
               datname = '%s' AND pid <> pg_backend_pid()"
              db_name));
      ignore (Camavel_db.Pool.Admin.pg_exec ~conninfo:base_conninfo drop_sql))
    (fun () -> f ~admin_url:db_url ~schema)

let test_clean_drift_and_cleanup () =
  skip_unless_pg ();
  with_temp_pg_db (fun ~admin_url ~schema ->
      let rc_up, _, err_up =
        run_cli
          [
            "migrate";
            "--database-url";
            admin_url;
            "--schema";
            schema;
            "--migrations-dir";
            starter_migrations_dir;
            "--json";
          ]
      in
      Alcotest.(check int) ("PG migrate exit 0: " ^ err_up) 0 rc_up;
      let rc, out_s, err_s =
        run_cli
          [
            "migrate:check-drift";
            "--database-url";
            admin_url;
            "--schema";
            schema;
            "--migrations-dir";
            starter_migrations_dir;
            "--json";
          ]
      in
      Alcotest.(check int) ("PG check-drift exit 0: " ^ err_s) 0 rc;
      let j = parse_json out_s in
      let open Yojson.Safe.Util in
      Alcotest.(check bool) "PG ok=true" true (member "ok" j |> to_bool);
      let d = member "data" j in
      Alcotest.(check bool)
        "PG matches=true" true
        (member "matches" d |> to_bool);
      Alcotest.(check bool)
        "PG liveMatches=true" true
        (member "liveMatches" d |> to_bool);
      Alcotest.(check int)
        "PG diffs=[]" 0
        (member "diffs" d |> to_list |> List.length);
      let dp = member "dialectParity" d in
      Alcotest.(check bool)
        "PG parity checked" true
        (member "checked" dp |> to_bool);
      Alcotest.(check bool)
        "PG parity matches" true
        (member "matches" dp |> to_bool);
      Alcotest.(check string)
        "PG and SQLite logical fingerprints match"
        (member "postgresLogicalFingerprint" dp |> to_string)
        (member "sqliteLogicalFingerprint" dp |> to_string);
      let leftover_pg_schemas =
        query_int_on_db ~database_url:admin_url
          "SELECT count(*)::int FROM information_schema.schemata WHERE \
           schema_name LIKE 'camavel_drift_ref_%'"
      in
      Alcotest.(check int)
        "zero leftover PG drift schemas" 0 leftover_pg_schemas);
  with_temp_sqlite (fun ~path:_ ~url ->
      let rc_up, _, err_up =
        run_cli
          [
            "migrate";
            "--database-url";
            url;
            "--migrations-dir";
            starter_migrations_dir;
            "--json";
          ]
      in
      Alcotest.(check int) ("SQLite migrate exit 0: " ^ err_up) 0 rc_up;
      let rc, out_s, err_s =
        run_cli
          [
            "migrate:check-drift";
            "--database-url";
            url;
            "--postgres-parity-url";
            pg_admin_url ();
            "--migrations-dir";
            starter_migrations_dir;
            "--json";
          ]
      in
      Alcotest.(check int) ("SQLite check-drift exit 0: " ^ err_s) 0 rc;
      let j = parse_json out_s in
      let open Yojson.Safe.Util in
      let d = member "data" j in
      Alcotest.(check bool)
        "SQLite matches=true" true
        (member "matches" d |> to_bool);
      Alcotest.(check bool)
        "SQLite parity checked & matches" true
        (member "dialectParity" d |> member "matches" |> to_bool);
      (* Direct OCaml API verification of inspect_catalog + compare_dialect_parity *)
      Eio_main.run (fun env ->
          Eio.Switch.run (fun sw ->
              let sq_snap =
                Result.get_ok
                  (Drift.inspect_catalog ~sw
                     ~env:(env :> Caqti_eio.stdenv)
                     ~database_url:(Uri.of_string url) ())
              in
              Alcotest.(check int)
                "SQLite catalog has 14 starter tables" 14
                (List.length sq_snap.tables);
              let fp = Drift.catalog_fingerprint sq_snap in
              Alcotest.(check int)
                "64-hex catalog fingerprint" 64 (String.length fp))))

(* -------------------------------------------------------------------------- *)
(* Multi-step incremental upgrade equivalence                                 *)
(* -------------------------------------------------------------------------- *)

let verify_incremental_upgrade ~database_url ?schema ~dialect_name () =
  let schema_args =
    match schema with None -> [] | Some s -> [ "--schema"; s ]
  in
  with_temp_dir (fun mig_dir ->
      (* Step 1: Apply 0001..0002 *)
      copy_files ~src:starter_migrations_dir ~dst:mig_dir
        [
          "0001_create_accounts_and_sessions.sql";
          "0001_create_accounts_and_sessions.sqlite.sql";
          "0002_create_posts.sql";
          "0002_create_posts.sqlite.sql";
        ];
      let rc1, _, err1 =
        run_cli
          ([
             "migrate";
             "--database-url";
             database_url;
             "--migrations-dir";
             mig_dir;
             "--json";
           ]
          @ schema_args)
      in
      Alcotest.(check int) (dialect_name ^ " apply 0001..0002: " ^ err1) 0 rc1;
      (* Step 2: Seed live users, sessions, and posts rows *)
      let uid = "01950000-0000-7000-8000-000000000001" in
      let pid = "01950000-0000-7000-8000-000000000010" in
      let aid = "01950000-0000-7000-8000-000000000099" in
      Result.get_ok
        (exec_on_db ~database_url ?schema
           (Printf.sprintf
              "INSERT INTO users (id, email, password_hash) VALUES ('%s', \
               'seed@example.test', 'hash')"
              uid));
      Result.get_ok
        (exec_on_db ~database_url ?schema
           (Printf.sprintf
              "INSERT INTO sessions (id, user_id, csrf_secret, payload, \
               expires_at) VALUES ('sess_01', '%s', 'csrf_01', '{}', \
               '2030-01-01T00:00:00Z')"
              uid));
      Result.get_ok
        (exec_on_db ~database_url ?schema
           (Printf.sprintf
              "INSERT INTO posts (id, team_slug, author_id, slug, title, body, \
               status, version) VALUES ('%s', 'acme', '%s', 'hello-world', \
               'Hello', 'Body text', 'published', 1)"
              pid uid));
      (* Step 3: Add 0003..0004 and upgrade *)
      copy_files ~src:starter_migrations_dir ~dst:mig_dir
        [
          "0003_create_jobs.sql";
          "0003_create_jobs.sqlite.sql";
          "0004_add_post_subtitle_and_attachment_ref.sql";
          "0004_add_post_subtitle_and_attachment_ref.sqlite.sql";
        ];
      let rc2, _, err2 =
        run_cli
          ([
             "migrate";
             "--database-url";
             database_url;
             "--migrations-dir";
             mig_dir;
             "--json";
           ]
          @ schema_args)
      in
      Alcotest.(check int) (dialect_name ^ " upgrade 0003..0004: " ^ err2) 0 rc2;
      (* Step 4: Drift check proves incremental == fresh 0001..0004 *)
      let rc3, out3, err3 =
        run_cli
          ([
             "migrate:check-drift";
             "--database-url";
             database_url;
             "--migrations-dir";
             mig_dir;
             "--json";
           ]
          @ schema_args)
      in
      Alcotest.(check int)
        (dialect_name ^ " incremental drift exit 0: " ^ err3)
        0 rc3;
      let j3 = parse_json out3 in
      let open Yojson.Safe.Util in
      let d3 = member "data" j3 in
      Alcotest.(check bool)
        (dialect_name ^ " matches=true")
        true
        (member "matches" d3 |> to_bool);
      Alcotest.(check string)
        (dialect_name ^ " liveFingerprint == expectedFingerprint")
        (member "liveFingerprint" d3 |> to_string)
        (member "expectedFingerprint" d3 |> to_string);
      (* Step 5: Seeded rows preserved with posts.subtitle IS NULL *)
      let null_sub_cnt =
        query_int_on_db ~database_url ?schema
          "SELECT count(*) FROM posts WHERE subtitle IS NULL"
      in
      Alcotest.(check int)
        (dialect_name ^ " seeded post subtitle IS NULL")
        1 null_sub_cnt;
      (* Step 6: Enforce <= 180 subtitle CHECK *)
      let long_sub = String.make 181 'a' in
      Alcotest.(check bool)
        (dialect_name ^ " rejects 181-char subtitle")
        true
        (Result.is_error
           (exec_on_db ~database_url ?schema
              (Printf.sprintf "UPDATE posts SET subtitle = '%s' WHERE id = '%s'"
                 long_sub pid)));
      Alcotest.(check bool)
        (dialect_name ^ " rejects blank subtitle")
        true
        (Result.is_error
           (exec_on_db ~database_url ?schema
              (Printf.sprintf
                 "UPDATE posts SET subtitle = '   ' WHERE id = '%s'" pid)));
      let exact_180 = String.make 180 'b' in
      Alcotest.(check bool)
        (dialect_name ^ " accepts 180-char subtitle")
        true
        (Result.is_ok
           (exec_on_db ~database_url ?schema
              (Printf.sprintf "UPDATE posts SET subtitle = '%s' WHERE id = '%s'"
                 exact_180 pid)));
      (* Step 7: Enforce post_attachments byte_size > 0 and ON DELETE CASCADE *)
      Alcotest.(check bool)
        (dialect_name ^ " rejects byte_size=0")
        true
        (Result.is_error
           (exec_on_db ~database_url ?schema
              (Printf.sprintf
                 "INSERT INTO post_attachments (id, post_id, storage_key, \
                  original_filename, mime_type, byte_size) VALUES ('%s', '%s', \
                  'k0', 'a.txt', 'text/plain', 0)"
                 aid pid)));
      Result.get_ok
        (exec_on_db ~database_url ?schema
           (Printf.sprintf
              "INSERT INTO post_attachments (id, post_id, storage_key, \
               original_filename, mime_type, byte_size) VALUES ('%s', '%s', \
               'k1', 'a.txt', 'text/plain', 42)"
              aid pid));
      Result.get_ok
        (exec_on_db ~database_url ?schema
           (Printf.sprintf "DELETE FROM posts WHERE id = '%s'" pid));
      let remaining_att =
        query_int_on_db ~database_url ?schema
          "SELECT count(*) FROM post_attachments"
      in
      Alcotest.(check int)
        (dialect_name ^ " ON DELETE CASCADE removed child attachment")
        0 remaining_att)

let test_incremental_upgrade_both_dialects () =
  with_temp_sqlite (fun ~path:_ ~url ->
      verify_incremental_upgrade ~database_url:url ~dialect_name:"sqlite" ());
  with_temp_pg_schema (fun ~admin_url ~schema ->
      verify_incremental_upgrade ~database_url:admin_url ~schema
        ~dialect_name:"postgres" ())

(* -------------------------------------------------------------------------- *)
(* Out-of-band DDL drift & tamper detection                                   *)
(* -------------------------------------------------------------------------- *)

let assert_drift_detected ~label ~database_url ?schema ~mig_dir ~expect_code
    ~expect_kind ~expect_table ?expect_obj () =
  let schema_args =
    match schema with None -> [] | Some s -> [ "--schema"; s ]
  in
  let rc, out_s, _ =
    run_cli
      ([
         "migrate:check-drift";
         "--database-url";
         database_url;
         "--migrations-dir";
         mig_dir;
         "--skip-dialect-parity";
         "--json";
       ]
      @ schema_args)
  in
  Alcotest.(check int) (label ^ " exits 5") 5 rc;
  let j = parse_json out_s in
  let open Yojson.Safe.Util in
  Alcotest.(check bool) (label ^ " ok=false") false (member "ok" j |> to_bool);
  let err0 = member "errors" j |> to_list |> List.hd in
  Alcotest.(check string)
    (label ^ " error code") expect_code
    (member "code" err0 |> to_string);
  match expect_kind with
  | None -> ()
  | Some kind ->
      let diffs = member "data" j |> member "diffs" |> to_list in
      let matched =
        List.exists
          (fun d ->
            member "objectKind" d |> to_string = kind
            && member "tableName" d |> to_string = expect_table
            &&
            match expect_obj with
            | None -> true
            | Some obj -> member "objectName" d |> to_string = obj)
          diffs
      in
      Alcotest.(check bool)
        (Printf.sprintf "%s diff contains (%s, %s)" label kind expect_table)
        true matched

let test_negative_ddl_mutations_pg () =
  let run_case label mutate_sql ~expect_kind ~expect_table ?expect_obj () =
    with_temp_pg_schema (fun ~admin_url ~schema ->
        let rc, _, _ =
          run_cli
            [
              "migrate";
              "--database-url";
              admin_url;
              "--schema";
              schema;
              "--migrations-dir";
              starter_migrations_dir;
              "--json";
            ]
        in
        Alcotest.(check int) (label ^ " migrate") 0 rc;
        List.iter
          (fun sql ->
            Result.get_ok (exec_on_db ~database_url:admin_url ~schema sql))
          mutate_sql;
        assert_drift_detected ~label ~database_url:admin_url ~schema
          ~mig_dir:starter_migrations_dir ~expect_code:"schema_drift"
          ~expect_kind:(Some expect_kind) ~expect_table ?expect_obj ())
  in
  run_case "PG rogue column"
    [ "ALTER TABLE posts ADD COLUMN rogue_col TEXT" ]
    ~expect_kind:"column" ~expect_table:"posts" ~expect_obj:"rogue_col" ();
  run_case "PG dropped index"
    [ "DROP INDEX idx_posts_author_id" ]
    ~expect_kind:"index" ~expect_table:"posts" ~expect_obj:"idx_posts_author_id"
    ();
  run_case "PG dropped foreign key"
    [
      "ALTER TABLE post_attachments DROP CONSTRAINT \
       post_attachments_post_id_fkey";
    ]
    ~expect_kind:"foreign_key" ~expect_table:"post_attachments" ();
  run_case "PG altered CHECK constraint"
    [
      "ALTER TABLE posts DROP CONSTRAINT posts_subtitle_len_chk";
      "ALTER TABLE posts ADD CONSTRAINT posts_subtitle_len_chk CHECK (subtitle \
       IS NULL OR length(btrim(subtitle)) <= 100)";
    ]
    ~expect_kind:"check_constraint" ~expect_table:"posts"
    ~expect_obj:"posts_subtitle_len_chk" ();
  (* Tampered applied file *)
  with_temp_pg_schema (fun ~admin_url ~schema ->
      with_temp_dir (fun mig_dir ->
          copy_all_starter ~dst:mig_dir;
          let rc, _, _ =
            run_cli
              [
                "migrate";
                "--database-url";
                admin_url;
                "--schema";
                schema;
                "--migrations-dir";
                mig_dir;
                "--json";
              ]
          in
          Alcotest.(check int) "PG tamper setup migrate" 0 rc;
          let p =
            Filename.concat mig_dir "0001_create_accounts_and_sessions.sql"
          in
          write_file p (read_file p ^ "\n-- tampered\n");
          assert_drift_detected ~label:"PG tampered file"
            ~database_url:admin_url ~schema ~mig_dir
            ~expect_code:"checksum_mismatch" ~expect_kind:None ~expect_table:""
            ()))

let test_negative_ddl_mutations_sqlite () =
  let run_case label mutate_sql ~expect_kind ~expect_table ?expect_obj () =
    with_temp_sqlite (fun ~path:_ ~url ->
        let rc, _, _ =
          run_cli
            [
              "migrate";
              "--database-url";
              url;
              "--migrations-dir";
              starter_migrations_dir;
              "--json";
            ]
        in
        Alcotest.(check int) (label ^ " migrate") 0 rc;
        List.iter
          (fun sql -> Result.get_ok (exec_on_db ~database_url:url sql))
          mutate_sql;
        assert_drift_detected ~label ~database_url:url
          ~mig_dir:starter_migrations_dir ~expect_code:"schema_drift"
          ~expect_kind:(Some expect_kind) ~expect_table ?expect_obj ())
  in
  run_case "SQLite rogue column"
    [ "ALTER TABLE posts ADD COLUMN rogue_col TEXT" ]
    ~expect_kind:"column" ~expect_table:"posts" ~expect_obj:"rogue_col" ();
  run_case "SQLite dropped index"
    [ "DROP INDEX idx_posts_author_id" ]
    ~expect_kind:"index" ~expect_table:"posts" ~expect_obj:"idx_posts_author_id"
    ();
  run_case "SQLite dropped foreign key"
    [
      "DROP TABLE post_attachments";
      "CREATE TABLE post_attachments (id TEXT PRIMARY KEY, post_id TEXT NOT \
       NULL, storage_key TEXT NOT NULL CONSTRAINT \
       post_attachments_storage_key_key UNIQUE, original_filename TEXT NOT \
       NULL, mime_type TEXT NOT NULL, byte_size INTEGER NOT NULL CONSTRAINT \
       post_attachments_byte_size_chk CHECK (byte_size > 0), created_at TEXT \
       NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')))";
      "CREATE INDEX idx_post_attachments_post_id ON post_attachments (post_id)";
    ]
    ~expect_kind:"foreign_key" ~expect_table:"post_attachments" ();
  run_case "SQLite altered CHECK constraint"
    [
      "DROP TABLE post_attachments";
      "CREATE TABLE post_attachments (id TEXT PRIMARY KEY, post_id TEXT NOT \
       NULL REFERENCES posts(id) ON DELETE CASCADE, storage_key TEXT NOT NULL \
       CONSTRAINT post_attachments_storage_key_key UNIQUE, original_filename \
       TEXT NOT NULL, mime_type TEXT NOT NULL, byte_size INTEGER NOT NULL \
       CONSTRAINT post_attachments_byte_size_chk CHECK (byte_size > 10), \
       created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', \
       'now')))";
      "CREATE INDEX idx_post_attachments_post_id ON post_attachments (post_id)";
    ]
    ~expect_kind:"check_constraint" ~expect_table:"post_attachments" ();
  (* Tampered applied file *)
  with_temp_sqlite (fun ~path:_ ~url ->
      with_temp_dir (fun mig_dir ->
          copy_all_starter ~dst:mig_dir;
          let rc, _, _ =
            run_cli
              [
                "migrate";
                "--database-url";
                url;
                "--migrations-dir";
                mig_dir;
                "--json";
              ]
          in
          Alcotest.(check int) "SQLite tamper setup migrate" 0 rc;
          let p =
            Filename.concat mig_dir
              "0001_create_accounts_and_sessions.sqlite.sql"
          in
          write_file p (read_file p ^ "\n-- tampered\n");
          assert_drift_detected ~label:"SQLite tampered file" ~database_url:url
            ~mig_dir ~expect_code:"checksum_mismatch" ~expect_kind:None
            ~expect_table:"" ()))

(* -------------------------------------------------------------------------- *)
(* Cross-dialect structural parity (4 negative divergence cases)              *)
(* -------------------------------------------------------------------------- *)

let test_cross_dialect_parity_negative_cases () =
  let assert_parity_divergence ~label ~override_0004 ~expect_kind ~expect_table
      () =
    with_temp_pg_schema (fun ~admin_url ~schema ->
        with_temp_dir (fun mig_dir ->
            copy_starter_up_to ~max_prefix:"0004" ~dst:mig_dir;
            write_file
              (Filename.concat mig_dir
                 "0004_add_post_subtitle_and_attachment_ref.sqlite.sql")
              override_0004;
            let rc_up, _, err_up =
              run_cli
                [
                  "migrate";
                  "--database-url";
                  admin_url;
                  "--schema";
                  schema;
                  "--migrations-dir";
                  mig_dir;
                  "--json";
                ]
            in
            Alcotest.(check int) (label ^ " PG migrate: " ^ err_up) 0 rc_up;
            let rc, out_s, _ =
              run_cli
                [
                  "migrate:check-drift";
                  "--database-url";
                  admin_url;
                  "--schema";
                  schema;
                  "--migrations-dir";
                  mig_dir;
                  "--json";
                ]
            in
            Alcotest.(check int) (label ^ " exits 5") 5 rc;
            let j = parse_json out_s in
            let open Yojson.Safe.Util in
            let err0 = member "errors" j |> to_list |> List.hd in
            Alcotest.(check string)
              (label ^ " code dialect_parity_mismatch")
              "dialect_parity_mismatch"
              (member "code" err0 |> to_string);
            let dp = member "data" j |> member "dialectParity" in
            Alcotest.(check bool)
              (label ^ " dialectParity.matches=false")
              false
              (member "matches" dp |> to_bool);
            let diffs = member "diffs" dp |> to_list in
            let matched =
              List.exists
                (fun d ->
                  member "objectKind" d |> to_string = expect_kind
                  && member "tableName" d |> to_string = expect_table)
                diffs
            in
            Alcotest.(check bool)
              (Printf.sprintf "%s parity diff mentions (%s, %s)" label
                 expect_kind expect_table)
              true matched))
  in
  (* 1. Dropped secondary index in .sqlite.sql *)
  assert_parity_divergence ~label:"dropped index in sqlite override"
    ~override_0004:
      "ALTER TABLE posts ADD COLUMN subtitle TEXT;\n\
       CREATE TABLE post_attachments (\n\
       id TEXT PRIMARY KEY,\n\
       post_id TEXT NOT NULL REFERENCES posts(id) ON DELETE CASCADE,\n\
       storage_key TEXT NOT NULL CONSTRAINT post_attachments_storage_key_key \
       UNIQUE,\n\
       original_filename TEXT NOT NULL,\n\
       mime_type TEXT NOT NULL,\n\
       byte_size INTEGER NOT NULL CHECK (byte_size > 0),\n\
       created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))\n\
       );\n"
    ~expect_kind:"index" ~expect_table:"post_attachments" ();
  (* 2. Flipped column nullability in .sqlite.sql *)
  assert_parity_divergence ~label:"flipped nullability in sqlite override"
    ~override_0004:
      "ALTER TABLE posts ADD COLUMN subtitle TEXT NOT NULL DEFAULT '';\n\
       CREATE TABLE post_attachments (\n\
       id TEXT PRIMARY KEY,\n\
       post_id TEXT NOT NULL REFERENCES posts(id) ON DELETE CASCADE,\n\
       storage_key TEXT NOT NULL CONSTRAINT post_attachments_storage_key_key \
       UNIQUE,\n\
       original_filename TEXT NOT NULL,\n\
       mime_type TEXT NOT NULL,\n\
       byte_size INTEGER NOT NULL CHECK (byte_size > 0),\n\
       created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))\n\
       );\n\
       CREATE INDEX idx_post_attachments_post_id ON post_attachments (post_id);\n"
    ~expect_kind:"column" ~expect_table:"posts" ();
  (* 3. Mismatched portable type family in .sqlite.sql *)
  assert_parity_divergence ~label:"mismatched type family in sqlite override"
    ~override_0004:
      "ALTER TABLE posts ADD COLUMN subtitle TEXT;\n\
       CREATE TABLE post_attachments (\n\
       id TEXT PRIMARY KEY,\n\
       post_id TEXT NOT NULL REFERENCES posts(id) ON DELETE CASCADE,\n\
       storage_key TEXT NOT NULL CONSTRAINT post_attachments_storage_key_key \
       UNIQUE,\n\
       original_filename TEXT NOT NULL,\n\
       mime_type TEXT NOT NULL,\n\
       byte_size TEXT NOT NULL,\n\
       created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))\n\
       );\n\
       CREATE INDEX idx_post_attachments_post_id ON post_attachments (post_id);\n"
    ~expect_kind:"column" ~expect_table:"post_attachments" ();
  (* 4. Altered ON DELETE foreign key action in .sqlite.sql *)
  assert_parity_divergence
    ~label:"altered FK ON DELETE action in sqlite override"
    ~override_0004:
      "ALTER TABLE posts ADD COLUMN subtitle TEXT;\n\
       CREATE TABLE post_attachments (\n\
       id TEXT PRIMARY KEY,\n\
       post_id TEXT NOT NULL REFERENCES posts(id) ON DELETE RESTRICT,\n\
       storage_key TEXT NOT NULL CONSTRAINT post_attachments_storage_key_key \
       UNIQUE,\n\
       original_filename TEXT NOT NULL,\n\
       mime_type TEXT NOT NULL,\n\
       byte_size INTEGER NOT NULL CHECK (byte_size > 0),\n\
       created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))\n\
       );\n\
       CREATE INDEX idx_post_attachments_post_id ON post_attachments (post_id);\n"
    ~expect_kind:"foreign_key" ~expect_table:"post_attachments" ()

let test_pure_catalog_diff_and_parity () =
  let col ?pk ?default ?(nullable = false) name physical_type :
      Drift.column_snapshot =
    { name; physical_type; nullable; pk_ordinal = pk; default_expr = default }
  in
  let idx ?(unique = false) ?(primary = false) ?(partial = false) name columns
      definition : Drift.index_snapshot =
    {
      name;
      columns;
      is_unique = unique;
      is_primary = primary;
      is_partial = partial;
      definition;
    }
  in
  let fk ?(on_delete = Drift.No_action) ?(on_update = Drift.No_action) name
      from_columns ref_table to_columns : Drift.fk_snapshot =
    { name; from_columns; ref_table; to_columns; on_delete; on_update }
  in
  let table name columns indexes foreign_keys checks : Drift.table_snapshot =
    { name; columns; indexes; foreign_keys; checks }
  in
  let snapshot dialect tables : Drift.catalog_snapshot = { dialect; tables } in
  let pg_users =
    table "users"
      [
        col "id" "uuid" ~pk:1;
        col "email" "text";
        col "active" "bool" ~default:"true";
      ]
      [
        idx "users_pkey" [ ("id", Drift.Asc) ] ~primary:true "PRIMARY KEY (id)";
        idx "users_email_key"
          [ ("email", Drift.Asc) ]
          ~unique:true "UNIQUE (email)";
        idx "users_email_idx" [ ("email", Drift.Asc) ] "CREATE INDEX ...";
      ]
      [
        fk "users_team_fk" [ "team_id" ] "teams" [ "id" ]
          ~on_delete:Drift.Cascade;
      ]
      [ { Drift.name = "users_email_check"; expression = "email <> ''" } ]
  in
  let sqlite_users =
    table "users"
      [
        col "id" "TEXT" ~pk:1;
        col "email" "TEXT";
        col "active" "INTEGER" ~default:"1";
      ]
      [
        idx "users_pkey" [ ("id", Drift.Asc) ] ~primary:true "PRIMARY KEY (id)";
        idx "users_email_key"
          [ ("email", Drift.Asc) ]
          ~unique:true "UNIQUE (email)";
        idx "users_email_idx" [ ("email", Drift.Asc) ] "CREATE INDEX ...";
      ]
      [
        fk "users_team_fk" [ "team_id" ] "teams" [ "id" ]
          ~on_delete:Drift.Cascade;
      ]
      []
  in
  let pg = snapshot Camavel_db.Dialect.Postgres [ pg_users ] in
  let sqlite = snapshot Camavel_db.Dialect.Sqlite [ sqlite_users ] in

  Alcotest.(check (list string))
    "identical catalogs have no diffs" []
    (Drift.diff_catalogs ~live:pg ~expected:pg
    |> List.map (fun d -> d.Drift.detail));
  Alcotest.(check string)
    "fingerprint is stable"
    (Drift.catalog_fingerprint pg)
    (Drift.catalog_fingerprint pg);
  Alcotest.(check bool)
    "fingerprint changes with schema" true
    (Drift.catalog_fingerprint pg
    <> Drift.catalog_fingerprint (snapshot Camavel_db.Dialect.Postgres []));

  let extra_table =
    snapshot Camavel_db.Dialect.Postgres [ pg_users; table "extra" [] [] [] [] ]
  in
  let missing_table = snapshot Camavel_db.Dialect.Postgres [] in
  Alcotest.(check int)
    "unexpected table diff" 1
    (List.length (Drift.diff_catalogs ~live:extra_table ~expected:pg));
  Alcotest.(check int)
    "missing table diff" 1
    (List.length (Drift.diff_catalogs ~live:missing_table ~expected:pg));

  let changed_column =
    snapshot Camavel_db.Dialect.Postgres
      [
        table "users"
          [ col "id" "uuid" ~pk:1; col "email" "text" ~nullable:true ]
          [] [] [];
      ]
  in
  let changed_diffs = Drift.diff_catalogs ~live:changed_column ~expected:pg in
  Alcotest.(check bool)
    "column diff reported" true
    (List.exists (fun d -> d.Drift.object_kind = Drift.Column) changed_diffs);

  let changed_index =
    snapshot Camavel_db.Dialect.Postgres
      [
        table "users"
          [ col "id" "uuid" ~pk:1; col "email" "text"; col "active" "bool" ]
          [ idx "users_pkey" [ ("id", Drift.Asc) ] ~primary:true "different" ]
          [] [];
      ]
  in
  let index_diffs = Drift.diff_catalogs ~live:changed_index ~expected:pg in
  Alcotest.(check bool)
    "index diff reported" true
    (List.exists (fun d -> d.Drift.object_kind = Drift.Index) index_diffs);

  let changed_fk =
    snapshot Camavel_db.Dialect.Postgres
      [
        table "users"
          [ col "id" "uuid" ~pk:1; col "email" "text"; col "active" "bool" ]
          []
          [
            fk "users_team_fk" [ "team_id" ] "teams" [ "id" ]
              ~on_delete:Drift.Restrict;
          ]
          [ { Drift.name = "users_email_check"; expression = "email <> ''" } ];
      ]
  in
  let fk_diffs = Drift.diff_catalogs ~live:changed_fk ~expected:pg in
  Alcotest.(check bool)
    "foreign key diff reported" true
    (List.exists (fun d -> d.Drift.object_kind = Drift.Foreign_key) fk_diffs);

  let changed_check =
    snapshot Camavel_db.Dialect.Postgres
      [
        table "users"
          [ col "id" "uuid" ~pk:1; col "email" "text"; col "active" "bool" ]
          []
          [
            fk "users_team_fk" [ "team_id" ] "teams" [ "id" ]
              ~on_delete:Drift.Cascade;
          ]
          [ { Drift.name = "users_email_check"; expression = "email <> 'x'" } ];
      ]
  in
  let check_diffs = Drift.diff_catalogs ~live:changed_check ~expected:pg in
  Alcotest.(check bool)
    "check constraint diff reported" true
    (List.exists
       (fun d -> d.Drift.object_kind = Drift.Check_constraint)
       check_diffs);

  (* Cross-dialect logical parity: PG and SQLite shapes match despite physical
     type spellings; then mutate each logical family to prove diffs surface. *)
  let parity = Drift.compare_dialect_parity ~postgres:pg ~sqlite in
  Alcotest.(check bool) "PG/SQLite logical parity" true parity.matches;
  Alcotest.(check int) "PG/SQLite parity diffs" 0 (List.length parity.diffs);
  Alcotest.(check bool) "parity checked" true parity.checked;

  let sqlite_missing = snapshot Camavel_db.Dialect.Sqlite [] in
  let parity_missing =
    Drift.compare_dialect_parity ~postgres:pg ~sqlite:sqlite_missing
  in
  Alcotest.(check bool)
    "missing SQLite table parity diff" false parity_missing.matches;
  Alcotest.(check bool)
    "missing table parity detail" true
    (List.exists
       (fun d -> d.Drift.object_kind = Drift.Table)
       parity_missing.diffs);

  let sqlite_type_mismatch =
    snapshot Camavel_db.Dialect.Sqlite
      [
        table "users"
          [ col "id" "BLOB" ~pk:1; col "email" "TEXT"; col "active" "INTEGER" ]
          [] [] [];
      ]
  in
  let parity_type =
    Drift.compare_dialect_parity ~postgres:pg ~sqlite:sqlite_type_mismatch
  in
  Alcotest.(check bool) "type mismatch parity" false parity_type.matches;
  Alcotest.(check bool)
    "type mismatch column detail" true
    (List.exists
       (fun d -> d.Drift.object_kind = Drift.Column)
       parity_type.diffs);

  let sqlite_pk_mismatch =
    snapshot Camavel_db.Dialect.Sqlite
      [
        table "users"
          [ col "id" "TEXT"; col "email" "TEXT"; col "active" "INTEGER" ]
          [] [] [];
      ]
  in
  let parity_pk =
    Drift.compare_dialect_parity ~postgres:pg ~sqlite:sqlite_pk_mismatch
  in
  Alcotest.(check bool) "primary key mismatch parity" false parity_pk.matches;
  Alcotest.(check bool)
    "primary key parity detail" true
    (List.exists
       (fun d -> d.Drift.object_kind = Drift.Primary_key)
       parity_pk.diffs);

  let report : Drift.report =
    {
      dialect = Camavel_db.Dialect.Postgres;
      matches = false;
      live_matches = false;
      live_fingerprint = Drift.catalog_fingerprint pg;
      expected_fingerprint = "deadbeef";
      diffs = List.map (fun d -> d) check_diffs;
      dialect_parity = parity_missing;
    }
  in
  let json = Drift.report_data_to_yojson report in
  let open Yojson.Safe.Util in
  Alcotest.(check string)
    "report dialect" "postgres"
    (json |> member "dialect" |> to_string);
  Alcotest.(check bool)
    "report matches" false
    (json |> member "matches" |> to_bool);
  Alcotest.(check int)
    "report diffs" (List.length check_diffs)
    (json |> member "diffs" |> to_list |> List.length);
  Alcotest.(check bool)
    "report parity object" true
    (match json |> member "dialectParity" with `Assoc _ -> true | _ -> false)

let test_inspect_custom_sqlite_catalog () =
  with_temp_dir @@ fun dir ->
  let migrations = Filename.concat dir "migrations" in
  Unix.mkdir migrations 0o755;
  let sql =
    "CREATE TABLE parents (\n\
     id INTEGER PRIMARY KEY,\n\
     code TEXT NOT NULL UNIQUE,\n\
     score INTEGER DEFAULT 5 CHECK (score >= 0)\n\
     );\n\
     CREATE TABLE children (\n\
     id INTEGER PRIMARY KEY,\n\
     parent_id INTEGER NOT NULL REFERENCES parents(id) ON DELETE CASCADE ON \
     UPDATE SET NULL,\n\
     label TEXT,\n\
     UNIQUE (parent_id, label)\n\
     );\n\
     CREATE INDEX idx_children_label_desc ON children(label DESC);\n\
     CREATE INDEX idx_children_partial ON children(label) WHERE label IS NOT \
     NULL;\n\
     CREATE TABLE composite (\n\
     a INTEGER NOT NULL,\n\
     b TEXT NOT NULL,\n\
     PRIMARY KEY (a, b)\n\
     );\n\
     CREATE VIRTUAL TABLE docs_fts USING fts5(title, body);\n\
     CREATE TABLE docs_fts_node (id INTEGER PRIMARY KEY);\n\
     CREATE VIRTUAL TABLE boxes_rtree USING rtree(id, minx, maxx, miny, maxy);\n\
     CREATE TABLE boxes_rtree_config (id INTEGER PRIMARY KEY);\n"
  in
  let oc = open_out_bin (Filename.concat migrations "0001_custom.sql") in
  output_string oc sql;
  close_out oc;
  let db_path = Filename.concat dir "custom.sqlite3" in
  let uri = Uri.of_string ("sqlite3://" ^ db_path) in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let stdenv = (env :> Caqti_eio.stdenv) in
  let config =
    {
      Camavel_migrations.Runner.default_config with
      migrations_dir = migrations;
    }
  in
  (match
     Camavel_migrations.Runner.up ~sw ~env:stdenv ~database_url:uri ~config
   with
  | Error e ->
      Alcotest.fail
        ("custom sqlite migration failed: "
        ^ Camavel_migrations.Runner.error_to_string e)
  | Ok _ -> ());
  match
    Camavel_migrations.Drift.inspect_catalog ~sw ~env:stdenv ~database_url:uri
      ()
  with
  | Error e ->
      Alcotest.fail
        ("custom sqlite inspection failed: "
        ^ Camavel_migrations.Runner.error_to_string e)
  | Ok snap ->
      Alcotest.(check string)
        "inspect dialect" "sqlite"
        (Camavel_db.Dialect.to_string snap.Drift.dialect);
      Alcotest.(check (list string))
        "virtual and shadow tables excluded"
        [
          "boxes_rtree_config";
          "children";
          "composite";
          "docs_fts_node";
          "parents";
        ]
        (List.map
           (fun (t : Camavel_migrations.Drift.table_snapshot) -> t.name)
           snap.tables);
      let table name =
        match
          List.find_opt
            (fun (t : Camavel_migrations.Drift.table_snapshot) -> t.name = name)
            snap.tables
        with
        | Some t -> t
        | None -> Alcotest.fail ("missing inspected table " ^ name)
      in
      let parents = table "parents" in
      Alcotest.(check int) "parents columns" 3 (List.length parents.columns);
      Alcotest.(check bool)
        "parents unique index" true
        (List.exists
           (fun (i : Camavel_migrations.Drift.index_snapshot) ->
             i.is_unique && not i.is_primary)
           parents.indexes);
      Alcotest.(check int) "parents checks" 1 (List.length parents.checks);
      let children = table "children" in
      Alcotest.(check int)
        "children foreign keys" 1
        (List.length children.foreign_keys);
      (match children.foreign_keys with
      | [ fk ] ->
          Alcotest.(check string) "children fk table" "parents" fk.ref_table;
          Alcotest.(check bool)
            "children fk cascade" true
            (fk.on_delete = Camavel_migrations.Drift.Cascade);
          Alcotest.(check bool)
            "children fk set null" true
            (fk.on_update = Camavel_migrations.Drift.Set_null)
      | _ -> Alcotest.fail "expected one children foreign key");
      Alcotest.(check bool)
        "children descending index" true
        (List.exists
           (fun (i : Camavel_migrations.Drift.index_snapshot) ->
             i.name = "idx_children_label_desc"
             && List.mem ("label", Camavel_migrations.Drift.Desc) i.columns)
           children.indexes);
      Alcotest.(check bool)
        "children partial index" true
        (List.exists
           (fun (i : Camavel_migrations.Drift.index_snapshot) ->
             i.name = "idx_children_partial" && i.is_partial)
           children.indexes);
      let composite = table "composite" in
      let pk_columns =
        composite.columns
        |> List.filter_map
             (fun (c : Camavel_migrations.Drift.column_snapshot) ->
               Option.map (fun ord -> (ord, c.name)) c.pk_ordinal)
        |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
        |> List.map snd
      in
      Alcotest.(check (list string))
        "composite primary key" [ "a"; "b" ] pk_columns

let test_inspect_custom_postgres_catalog () =
  skip_unless_pg ();
  let conninfo =
    Camavel_db.Pool.Admin.pg_conninfo_of_uri (Uri.of_string (pg_admin_url ()))
  in
  let schema = "cov_drift_custom" in
  let exec sql =
    match Camavel_db.Pool.Admin.pg_exec ~conninfo sql with
    | Ok () -> ()
    | Error msg -> Alcotest.fail ("custom PG setup failed: " ^ msg)
  in
  exec (Printf.sprintf "DROP SCHEMA IF EXISTS %s CASCADE" schema);
  exec (Printf.sprintf "CREATE SCHEMA %s" schema);
  Fun.protect
    ~finally:(fun () ->
      ignore
        (Camavel_db.Pool.Admin.pg_exec ~conninfo
           (Printf.sprintf "DROP SCHEMA IF EXISTS %s CASCADE" schema)))
    (fun () ->
      exec
        (Printf.sprintf
           "CREATE TABLE %s.parents (id BIGSERIAL PRIMARY KEY, code TEXT NOT \
            NULL UNIQUE, score INT DEFAULT 5 CHECK (score >= 0))"
           schema);
      exec
        (Printf.sprintf
           "CREATE TABLE %s.children (id BIGSERIAL PRIMARY KEY, parent_id \
            BIGINT NOT NULL REFERENCES %s.parents(id) ON DELETE CASCADE ON \
            UPDATE SET NULL, label TEXT, UNIQUE (parent_id, label))"
           schema schema);
      exec
        (Printf.sprintf "CREATE INDEX child_desc ON %s.children (label DESC)"
           schema);
      exec
        (Printf.sprintf
           "CREATE INDEX child_partial ON %s.children (label) WHERE label IS \
            NOT NULL"
           schema);
      exec
        (Printf.sprintf "CREATE TYPE %s.mood AS ENUM ('happy', 'sad')" schema);
      exec
        (Printf.sprintf
           "CREATE TABLE %s.with_enum (id BIGSERIAL PRIMARY KEY, feeling \
            %s.mood NOT NULL DEFAULT 'happy')"
           schema schema);
      exec
        (Printf.sprintf
           "CREATE TABLE %s.composite (a INT NOT NULL, b TEXT NOT NULL, \
            PRIMARY KEY (a, b))"
           schema);
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let stdenv = (env :> Caqti_eio.stdenv) in
      match
        Camavel_migrations.Drift.inspect_catalog ~sw ~env:stdenv
          ~database_url:(Uri.of_string (pg_admin_url ()))
          ~target_schema:schema ()
      with
      | Error e ->
          Alcotest.fail
            ("custom PG inspection failed: "
            ^ Camavel_migrations.Runner.error_to_string e)
      | Ok snap ->
          let table name =
            match
              List.find_opt
                (fun (t : Camavel_migrations.Drift.table_snapshot) ->
                  t.name = name)
                snap.tables
            with
            | Some t -> t
            | None -> Alcotest.fail ("missing PG table " ^ name)
          in
          let parents = table "parents" in
          Alcotest.(check int)
            "PG parents checks" 1
            (List.length parents.checks);
          Alcotest.(check bool)
            "PG parents unique index" true
            (List.exists
               (fun (i : Camavel_migrations.Drift.index_snapshot) ->
                 i.is_unique && not i.is_primary)
               parents.indexes);
          let children = table "children" in
          (match children.foreign_keys with
          | [ fk ] ->
              Alcotest.(check string) "PG fk ref table" "parents" fk.ref_table;
              Alcotest.(check bool)
                "PG fk cascade" true
                (fk.on_delete = Camavel_migrations.Drift.Cascade);
              Alcotest.(check bool)
                "PG fk set null" true
                (fk.on_update = Camavel_migrations.Drift.Set_null)
          | _ -> Alcotest.fail "expected one PG foreign key");
          Alcotest.(check bool)
            "PG descending index" true
            (List.exists
               (fun (i : Camavel_migrations.Drift.index_snapshot) ->
                 i.name = "child_desc"
                 && List.mem ("label", Camavel_migrations.Drift.Desc) i.columns)
               children.indexes);
          Alcotest.(check bool)
            "PG partial index" true
            (List.exists
               (fun (i : Camavel_migrations.Drift.index_snapshot) ->
                 i.name = "child_partial" && i.is_partial)
               children.indexes);
          let enum_table = table "with_enum" in
          Alcotest.(check bool)
            "PG enum column present" true
            (List.exists
               (fun (c : Camavel_migrations.Drift.column_snapshot) ->
                 c.name = "feeling" && String.equal c.physical_type "mood")
               enum_table.columns);
          let composite = table "composite" in
          let pk_columns =
            composite.columns
            |> List.filter_map
                 (fun (c : Camavel_migrations.Drift.column_snapshot) ->
                   Option.map (fun ord -> (ord, c.name)) c.pk_ordinal)
            |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
            |> List.map snd
          in
          Alcotest.(check (list string))
            "PG composite PK" [ "a"; "b" ] pk_columns)

let test_sqlite_check_parser_and_fk_actions () =
  with_temp_dir @@ fun dir ->
  let migrations = Filename.concat dir "migrations" in
  Unix.mkdir migrations 0o755;
  let sql =
    "CREATE TABLE guards (\n\
     id INTEGER PRIMARY KEY,\n\
     note TEXT NOT NULL CHECK (note <> 'CHECK (fake)' AND length(note) > 0),\n\
     amount INTEGER CHECK ((amount >= 0) AND (amount < 100)),\n\
     comment TEXT DEFAULT '/* CHECK (fake) */'\n\
     );\n\
     CREATE TABLE commented (\n\
     id INTEGER PRIMARY KEY,\n\
     -- CHECK (id > 0)\n\
     val INTEGER CHECK (val IN (1,2,3)) /* CHECK (val > 100) */\n\
     );\n\
     CREATE TABLE fk_actions (\n\
     id INTEGER PRIMARY KEY,\n\
     a INTEGER REFERENCES guards(id) ON DELETE SET DEFAULT ON UPDATE RESTRICT\n\
     );\n"
  in
  let oc = open_out_bin (Filename.concat migrations "0001_checks.sql") in
  output_string oc sql;
  close_out oc;
  let uri =
    Uri.of_string ("sqlite3://" ^ Filename.concat dir "checks.sqlite3")
  in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let stdenv = (env :> Caqti_eio.stdenv) in
  let config =
    {
      Camavel_migrations.Runner.default_config with
      migrations_dir = migrations;
    }
  in
  (match
     Camavel_migrations.Runner.up ~sw ~env:stdenv ~database_url:uri ~config
   with
  | Ok _ -> ()
  | Error e ->
      Alcotest.fail
        ("check parser migration failed: "
        ^ Camavel_migrations.Runner.error_to_string e));
  match
    Camavel_migrations.Drift.inspect_catalog ~sw ~env:stdenv ~database_url:uri
      ()
  with
  | Error e ->
      Alcotest.fail
        ("check parser inspection failed: "
        ^ Camavel_migrations.Runner.error_to_string e)
  | Ok snap -> (
      let table name =
        match
          List.find_opt
            (fun (t : Camavel_migrations.Drift.table_snapshot) -> t.name = name)
            snap.tables
        with
        | Some t -> t
        | None -> Alcotest.fail ("missing inspected table " ^ name)
      in
      let guards = table "guards" in
      Alcotest.(check int) "guards checks" 2 (List.length guards.checks);
      Alcotest.(check bool)
        "string literal CHECK ignored" true
        (List.exists
           (fun (c : Camavel_migrations.Drift.check_snapshot) ->
             String.length c.expression > 0
             && not (String.equal c.expression "'CHECK (fake)'"))
           guards.checks);
      let commented = table "commented" in
      Alcotest.(check int)
        "comments do not add checks" 1
        (List.length commented.checks);
      let fk_actions = table "fk_actions" in
      match fk_actions.foreign_keys with
      | [ fk ] ->
          Alcotest.(check bool)
            "set default on delete" true
            (fk.on_delete = Camavel_migrations.Drift.Set_default);
          Alcotest.(check bool)
            "restrict on update" true
            (fk.on_update = Camavel_migrations.Drift.Restrict)
      | _ -> Alcotest.fail "expected one fk_actions foreign key")

let () =
  Alcotest.run "camavel_migrations_drift"
    [
      ( "drift_and_parity",
        [
          Alcotest.test_case "clean 0001..0004 drift, parity, and temp cleanup"
            `Quick test_clean_drift_and_cleanup;
          Alcotest.test_case
            "multi-step 0001..0002 -> seed -> 0003..0004 upgrade equivalence"
            `Quick test_incremental_upgrade_both_dialects;
          Alcotest.test_case "PostgreSQL 16 out-of-band DDL mutations & tamper"
            `Quick test_negative_ddl_mutations_pg;
          Alcotest.test_case "SQLite 3 out-of-band DDL mutations & tamper"
            `Quick test_negative_ddl_mutations_sqlite;
          Alcotest.test_case "4-case cross-dialect SQLite override divergence"
            `Quick test_cross_dialect_parity_negative_cases;
          Alcotest.test_case "pure catalog diff, fingerprint, and parity" `Quick
            test_pure_catalog_diff_and_parity;
          Alcotest.test_case "custom SQLite catalog introspection" `Quick
            test_inspect_custom_sqlite_catalog;
          Alcotest.test_case "SQLite CHECK parser and FK actions" `Quick
            test_sqlite_check_parser_and_fk_actions;
          Alcotest.test_case "custom PostgreSQL catalog introspection" `Quick
            test_inspect_custom_postgres_catalog;
        ] );
    ]
