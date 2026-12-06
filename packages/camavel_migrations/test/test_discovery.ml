module Runner = Camavel_migrations.Runner
module Splitter = Camavel_migrations.Splitter

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path

let with_temp_dir f =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_disc_%d_%d" (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1_000_000.0)))
  in
  Unix.mkdir dir 0o755;
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () -> f dir)

let write_file dir name content =
  let p = Filename.concat dir name in
  let oc = open_out_bin p in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content)

let test_ordering_and_dialect_overrides () =
  with_temp_dir (fun dir ->
      write_file dir "20261205220000_add_tags.sql"
        "-- camavel: transaction=false\n\
         CREATE INDEX CONCURRENTLY idx_tags ON t(a);\n";
      write_file dir "0002_create_posts.sql" "CREATE TABLE posts (id UUID);\n";
      write_file dir "0002_create_posts.sqlite.sql"
        "CREATE TABLE posts (id TEXT);\n";
      write_file dir "0001_create_users.sql" "CREATE TABLE users (id UUID);\n";
      write_file dir "0001_create_users.postgres.sql"
        "CREATE TABLE users (id UUID PRIMARY KEY);\n";
      write_file dir ".gitkeep" "";
      match
        Runner.discover ~dialect:Camavel_db.Dialect.Postgres ~migrations_dir:dir
      with
      | Error err -> Alcotest.fail (Runner.error_to_string err)
      | Ok pg_files -> (
          Alcotest.(check (list string))
            "4-digit versions sort before 14-digit timestamps"
            [ "0001"; "0002"; "20261205220000" ]
            (List.map (fun (m : Runner.migration_file) -> m.version) pg_files);
          let m0 = List.nth pg_files 0 in
          Alcotest.(check bool)
            "0001 selects .postgres.sql override" true
            (m0.dialect_override = Some Camavel_db.Dialect.Postgres
            && String.ends_with ~suffix:"0001_create_users.postgres.sql" m0.path
            );
          let m1 = List.nth pg_files 1 in
          Alcotest.(check bool)
            "0002 falls back to base .sql on PG" true
            (m1.dialect_override = None
            && String.ends_with ~suffix:"0002_create_posts.sql" m1.path);
          let m2 = List.nth pg_files 2 in
          Alcotest.(check bool)
            "20261205220000 parsed as Non_transactional" true
            (m2.tx_mode = Splitter.Non_transactional);
          match
            Runner.discover ~dialect:Camavel_db.Dialect.Sqlite
              ~migrations_dir:dir
          with
          | Error err -> Alcotest.fail (Runner.error_to_string err)
          | Ok sq_files ->
              let s0 = List.nth sq_files 0 in
              let s1 = List.nth sq_files 1 in
              Alcotest.(check bool)
                "0001 falls back to base .sql on SQLite" true
                (s0.dialect_override = None);
              Alcotest.(check bool)
                "0002 selects .sqlite.sql override" true
                (s1.dialect_override = Some Camavel_db.Dialect.Sqlite
                && String.ends_with ~suffix:"0002_create_posts.sqlite.sql"
                     s1.path)))

let assert_invalid_dir ~label f =
  with_temp_dir (fun dir ->
      f dir;
      match
        Runner.discover ~dialect:Camavel_db.Dialect.Postgres ~migrations_dir:dir
      with
      | Error (Runner.Invalid_migration_dir _) -> ()
      | Error other ->
          Alcotest.failf "%s: expected Invalid_migration_dir, got %s" label
            (Runner.error_to_string other)
      | Ok _ ->
          Alcotest.failf "%s: expected Invalid_migration_dir, got Ok" label)

let test_negative_fixtures () =
  assert_invalid_dir ~label:"orphaned sqlite override" (fun dir ->
      write_file dir "0001_orphan.sqlite.sql" "SELECT 1;\n");
  assert_invalid_dir ~label:"orphaned postgres override" (fun dir ->
      write_file dir "0001_orphan.postgres.sql" "SELECT 1;\n");
  assert_invalid_dir ~label:"duplicate version with conflicting names"
    (fun dir ->
      write_file dir "0001_users.sql" "SELECT 1;\n";
      write_file dir "0001_accounts.sql" "SELECT 1;\n");
  assert_invalid_dir ~label:"unknown camavel directive key" (fun dir ->
      write_file dir "0001_bad_key.sql"
        "-- camavel: transactions=false\nSELECT 1;\n");
  assert_invalid_dir ~label:"late camavel directive after SQL" (fun dir ->
      write_file dir "0001_late.sql"
        "CREATE TABLE t (id INT);\n-- camavel: transaction=false\n");
  assert_invalid_dir ~label:"legacy laravel-ml directive" (fun dir ->
      write_file dir "0001_legacy.sql"
        "-- laravel-ml: transaction=false\nSELECT 1;\n");
  assert_invalid_dir ~label:"unexpected subdirectory" (fun dir ->
      Unix.mkdir (Filename.concat dir "nested") 0o755);
  assert_invalid_dir ~label:"invalid filename format" (fun dir ->
      write_file dir "01_short_prefix.sql" "SELECT 1;\n")

let () =
  Alcotest.run "camavel_migrations_discovery"
    [
      ( "discovery",
        [
          Alcotest.test_case "ordering, dialect overrides, and directives"
            `Quick test_ordering_and_dialect_overrides;
          Alcotest.test_case "negative directory and directive fixtures" `Quick
            test_negative_fixtures;
        ] );
    ]
