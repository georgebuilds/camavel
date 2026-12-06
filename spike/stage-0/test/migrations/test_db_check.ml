module Db = App.Framework.Db
module Db_check = App.Framework.Db_check
module Migrations = App.Framework.Migrations

let pg_admin_url () =
  Sys.getenv_opt "MIGRATIONS_TEST_PG_ADMIN_URL"
  |> Option.value
       ~default:"postgresql://postgres:postgres@127.0.0.1:5432/postgres"

let migrations_dir = "../../database/migrations"

let with_migrated_dbs f =
  let db_name =
    Printf.sprintf "laravel_ml_gate4_test_dbcheck_%d" (Unix.getpid ())
  in
  let sqlite_path =
    Printf.sprintf "/tmp/laravel_ml_gate4_dbcheck_%d.sqlite3" (Unix.getpid ())
  in
  let pg_uri =
    Uri.of_string
      (Printf.sprintf "postgresql://postgres:postgres@127.0.0.1:5432/%s" db_name)
  in
  let sqlite_uri = Uri.of_string ("sqlite3://" ^ sqlite_path) in
  let admin = new Postgresql.connection ~conninfo:(pg_admin_url ()) () in
  let drop_db () =
    ignore
      (admin#exec
         (Printf.sprintf
            "SELECT pg_terminate_backend(pid) FROM pg_stat_activity \
             WHERE datname = '%s' AND pid <> pg_backend_pid()"
            db_name));
    ignore (admin#exec (Printf.sprintf "DROP DATABASE IF EXISTS %s" db_name))
  in
  Fun.protect
    ~finally:(fun () ->
      (try drop_db () with _ -> ());
      (try admin#finish with _ -> ());
      List.iter
        (fun p -> try Unix.unlink p with _ -> ())
        [
          sqlite_path;
          sqlite_path ^ "-wal";
          sqlite_path ^ "-shm";
          sqlite_path ^ ".migrate.lock";
        ])
    (fun () ->
      drop_db ();
      ignore
        (admin#exec ~expect:[ Postgresql.Command_ok ]
           (Printf.sprintf "CREATE DATABASE %s" db_name));
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let caqti_env = (env :> Caqti_eio.stdenv) in
      let cfg = { Migrations.default_config with migrations_dir } in
      ignore
        (Migrations.up ~sw ~env:caqti_env ~database_url:pg_uri ~config:cfg
         |> Result.get_ok);
      ignore
        (Migrations.up ~sw ~env:caqti_env ~database_url:sqlite_uri ~config:cfg
         |> Result.get_ok);
      f ~sw ~env:caqti_env ~pg_uri ~sqlite_uri)

let contains needle haystack =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec loop i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  loop 0

let test_registered_queries_pass () =
  (* Ensure framework and job modules have initialized their query registrations. *)
  let _ = App.Framework.Jobs.Registry.create in
  let _ = App.Jobs.Notify_post_published.spec in
  with_migrated_dbs (fun ~sw ~env ~pg_uri ~sqlite_uri ->
    let entries = Db.Query_registry.all () in
    Alcotest.(check bool) "registered queries non-empty" true
      (List.length entries >= 13);
    let report =
      Db_check.run ~sw ~env ~database_url:pg_uri ~sqlite_url:sqlite_uri ~entries
        ()
      |> Result.get_ok
    in
    Alcotest.(check bool) "all registered queries pass" true report.passed;
    Alcotest.(check int) "zero failures" 0 report.failed_count;
    Alcotest.(check bool) "checked PG queries" true (report.checked_count >= 10);
    Alcotest.(check bool) "checked SQLite queries" true
      (report.sqlite_checked_count >= 8))

let test_negative_mutations () =
  with_migrated_dbs (fun ~sw ~env ~pg_uri ~sqlite_uri ->
    (* N1: missing/renamed column posts.sub_title *)
    let n1_req =
      Caqti_request.Infix.(
        Caqti_type.string ->? Caqti_type.(option string)
        @@ "SELECT posts.sub_title FROM posts WHERE id = ?::uuid")
    in
    let n1_entry =
      Db.Query_registry.Entry
        {
          name = "Test.Neg.missing_column";
          module_path = "test/migrations/test_db_check.ml";
          dialects = `Postgres_only;
          request = n1_req;
        }
    in
    let r1 =
      Db_check.run ~sw ~env ~database_url:pg_uri ~entries:[ n1_entry ] ()
      |> Result.get_ok
    in
    Alcotest.(check bool) "N1 failed" false r1.passed;
    Alcotest.(check int) "N1 failed_count=1" 1 r1.failed_count;
    let q1 = List.hd r1.results in
    Alcotest.(check string) "N1 name" "Test.Neg.missing_column" q1.name;
    Alcotest.(check string) "N1 module_path" "test/migrations/test_db_check.ml"
      q1.module_path;
    let i1 = List.hd q1.issues in
    Alcotest.(check bool) "N1 kind = Prepare_failed" true
      (i1.kind = Db_check.Prepare_failed);
    Alcotest.(check bool) "N1 reports SQLSTATE 42703" true
      (contains "42703" i1.actual);

    (* N2: result column count mismatch (3 vs 4) *)
    let n2_req =
      Caqti_request.Infix.(
        Caqti_type.unit ->* Caqti_type.(t3 string string string)
        @@ "SELECT id::text, title, status, version FROM posts")
    in
    let n2_entry =
      Db.Query_registry.Entry
        {
          name = "Test.Neg.column_count_mismatch";
          module_path = "test/migrations/test_db_check.ml";
          dialects = `Postgres_only;
          request = n2_req;
        }
    in
    let r2 =
      Db_check.run ~sw ~env ~database_url:pg_uri ~entries:[ n2_entry ] ()
      |> Result.get_ok
    in
    Alcotest.(check bool) "N2 failed" false r2.passed;
    let i2 = List.hd (List.hd r2.results).issues in
    Alcotest.(check bool) "N2 kind = Column_count_mismatch" true
      (i2.kind = Db_check.Column_count_mismatch);
    Alcotest.(check string) "N2 expected 3" "3" i2.expected;
    Alcotest.(check string) "N2 actual 4" "4" i2.actual;

    (* N3: parameter OID mismatch (Int32 bound to uuid posts.id) *)
    let n3_req =
      Caqti_request.Infix.(
        Caqti_type.int32 ->? Caqti_type.string
        @@ "SELECT title FROM posts WHERE id = ?")
    in
    let n3_entry =
      Db.Query_registry.Entry
        {
          name = "Test.Neg.param_oid_mismatch";
          module_path = "test/migrations/test_db_check.ml";
          dialects = `Postgres_only;
          request = n3_req;
        }
    in
    let r3 =
      Db_check.run ~sw ~env ~database_url:pg_uri ~entries:[ n3_entry ] ()
      |> Result.get_ok
    in
    Alcotest.(check bool) "N3 failed" false r3.passed;
    let i3 = List.hd (List.hd r3.results).issues in
    Alcotest.(check bool) "N3 kind = Param_type_mismatch" true
      (i3.kind = Db_check.Param_type_mismatch);
    Alcotest.(check (option int)) "N3 position 1" (Some 1) i3.position;
    Alcotest.(check bool) "N3 actual mentions uuid (OID 2950)" true
      (contains "uuid (OID 2950)" i3.actual);

    (* N4: result column OID mismatch (Int64 decoding text posts.title) *)
    let n4_req =
      Caqti_request.Infix.(
        Caqti_type.string ->? Caqti_type.int64
        @@ "SELECT title FROM posts WHERE id = ?::uuid")
    in
    let n4_entry =
      Db.Query_registry.Entry
        {
          name = "Test.Neg.column_oid_mismatch";
          module_path = "test/migrations/test_db_check.ml";
          dialects = `Postgres_only;
          request = n4_req;
        }
    in
    let r4 =
      Db_check.run ~sw ~env ~database_url:pg_uri ~entries:[ n4_entry ] ()
      |> Result.get_ok
    in
    Alcotest.(check bool) "N4 failed" false r4.passed;
    let i4 = List.hd (List.hd r4.results).issues in
    Alcotest.(check bool) "N4 kind = Column_type_mismatch" true
      (i4.kind = Db_check.Column_type_mismatch);
    Alcotest.(check (option int)) "N4 position 1" (Some 1) i4.position;
    Alcotest.(check bool) "N4 expected mentions Int64 (OID 20)" true
      (contains "Int64 (OID 20)" i4.expected);
    Alcotest.(check bool) "N4 actual mentions text (OID 25)" true
      (contains "text (OID 25)" i4.actual);

    (* N5: SQLite syntax/column validation catches invalid SQLite column *)
    let n5_req =
      Caqti_request.Infix.(
        Caqti_type.string ->? Caqti_type.string
        @@ "SELECT no_such_col FROM posts WHERE id = ?")
    in
    let n5_entry =
      Db.Query_registry.Entry
        {
          name = "Test.Neg.sqlite_missing_col";
          module_path = "test/migrations/test_db_check.ml";
          dialects = `Sqlite_only;
          request = n5_req;
        }
    in
    let r5 =
      Db_check.run ~sw ~env ~database_url:pg_uri ~sqlite_url:sqlite_uri
        ~entries:[ n5_entry ] ()
      |> Result.get_ok
    in
    Alcotest.(check bool) "N5 failed" false r5.passed;
    let i5 = List.hd (List.hd r5.results).issues in
    Alcotest.(check bool) "N5 kind = Sqlite_prepare_failed" true
      (i5.kind = Db_check.Sqlite_prepare_failed))

let () =
  Alcotest.run "db_check_suite"
    [
      ( "query_verification",
        [
          Alcotest.test_case "all registered queries pass PG and SQLite" `Quick
            test_registered_queries_pass;
          Alcotest.test_case "negative mutations catch schema and OID errors"
            `Quick test_negative_mutations;
        ] );
    ]
