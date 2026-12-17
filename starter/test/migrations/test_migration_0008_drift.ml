let find_migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../database/migrations";
      "../database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate starter/database/migrations"

let find_camavel_bin () =
  let candidates =
    [
      "_build/default/packages/camavel_cli/bin/main.exe";
      "../../../packages/camavel_cli/bin/main.exe";
      "../../packages/camavel_cli/bin/main.exe";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> "camavel"

let find_app_bin () =
  let candidates =
    [
      "_build/default/starter/bin/main.exe";
      "../../bin/main.exe";
      "../bin/main.exe";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> failwith "Could not locate starter/bin/main.exe"

let read_all ic =
  let buf = Buffer.create 512 in
  (try
     while true do
       Buffer.add_string buf (input_line ic);
       Buffer.add_char buf '\n'
     done
   with End_of_file -> ());
  Buffer.contents buf

let run_cmd bin args =
  let argv = Array.of_list (bin :: args) in
  let ic_out, oc_in, ic_err =
    Unix.open_process_args_full bin argv (Unix.environment ())
  in
  close_out oc_in;
  let out = read_all ic_out in
  let err = read_all ic_err in
  let code =
    match Unix.close_process_full (ic_out, oc_in, ic_err) with
    | Unix.WEXITED c -> c
    | Unix.WSIGNALED s -> 128 + s
    | Unix.WSTOPPED s -> 128 + s
  in
  (code, String.trim out, String.trim err)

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
      "CAMAVEL_TEST_PG_URL";
      "TEST_PG_ADMIN_URL";
      "TEST_DATABASE_URL";
      "DATABASE_URL";
    ]

let pg_admin_url () =
  Option.value (first_pg_env ())
    ~default:"postgresql://postgres:postgres@127.0.0.1:5432/postgres"

let skip_unless_pg () =
  if Option.is_none (first_pg_env ()) then
    let conninfo =
      Camavel_db.Pool.Admin.pg_conninfo_of_uri (Uri.of_string (pg_admin_url ()))
    in
    match Camavel_db.Pool.Admin.pg_exec ~conninfo "SELECT 1" with
    | Ok () -> ()
    | Error _ -> Alcotest.skip ()

let sqlite_db_check_supported () = Camavel_db.Pool.sqlite_version_supported ()

let log_sqlite_db_check_skip () =
  Printf.eprintf
    "SKIP: db:check SQLite coverage requires SQLite %s (RETURNING); linked \
     SQLite is %s\n\
     %!"
    Camavel_db.Pool.sqlite_minimum_version
    (Camavel_db.Pool.sqlite_version ())

let test_migration_0008_drift_and_db_check () =
  let mdir = find_migrations_dir () in
  let camavel_bin = find_camavel_bin () in
  let app_bin = find_app_bin () in
  let sqlite_path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_0008_drift_%d.sqlite3" (Unix.getpid ()))
  in
  let sqlite_url = "sqlite3://" ^ sqlite_path in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun p -> if Sys.file_exists p then try Sys.remove p with _ -> ())
        [
          sqlite_path;
          sqlite_path ^ "-wal";
          sqlite_path ^ "-shm";
          sqlite_path ^ ".migrate.lock";
        ])
    (fun () ->
      let rc_sq_up, out_sq_up, err_sq_up =
        run_cmd camavel_bin
          [
            "migrate";
            "--database-url";
            sqlite_url;
            "--migrations-dir";
            mdir;
            "--json";
          ]
      in
      Alcotest.(check int) ("sqlite migrate exit 0: " ^ err_sq_up) 0 rc_sq_up;
      let j_sq_up = Yojson.Safe.from_string out_sq_up in
      Alcotest.(check bool)
        "sqlite migrate ok=true" true
        Yojson.Safe.Util.(member "ok" j_sq_up |> to_bool);
      Alcotest.(check bool)
        "sqlite appliedCount >= 8" true
        (Yojson.Safe.Util.(
           member "data" j_sq_up |> member "appliedCount" |> to_int)
        >= 8);

      let rc_sq_dr, out_sq_dr, err_sq_dr =
        run_cmd camavel_bin
          [
            "migrate:check-drift";
            "--database-url";
            sqlite_url;
            "--migrations-dir";
            mdir;
            "--json";
          ]
      in
      Alcotest.(check int) ("sqlite drift exit 0: " ^ err_sq_dr) 0 rc_sq_dr;
      let j_sq_dr = Yojson.Safe.from_string out_sq_dr in
      Alcotest.(check bool)
        "sqlite drift ok=true" true
        Yojson.Safe.Util.(member "ok" j_sq_dr |> to_bool);
      Alcotest.(check bool)
        "sqlite drift matches=true" true
        Yojson.Safe.Util.(member "data" j_sq_dr |> member "matches" |> to_bool);

      skip_unless_pg ();
      let admin_uri = Uri.of_string (pg_admin_url ()) in
      let admin_conninfo = Camavel_db.Pool.Admin.pg_conninfo_of_uri admin_uri in
      let db_name =
        Printf.sprintf "camavel_test_0008_%d_%d" (Unix.getpid ())
          (int_of_float (Unix.gettimeofday () *. 1_000_000.0) mod 1_000_000)
      in
      Result.get_ok
        (Camavel_db.Pool.Admin.pg_exec ~conninfo:admin_conninfo
           (Printf.sprintf "CREATE DATABASE %s" db_name));
      let pg_db_url =
        Uri.with_path admin_uri ("/" ^ db_name) |> Uri.to_string
      in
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
          let rc_pg_up, out_pg_up, err_pg_up =
            run_cmd camavel_bin
              [
                "migrate";
                "--database-url";
                pg_db_url;
                "--migrations-dir";
                mdir;
                "--json";
              ]
          in
          Alcotest.(check int) ("pg migrate exit 0: " ^ err_pg_up) 0 rc_pg_up;
          let j_pg_up = Yojson.Safe.from_string out_pg_up in
          Alcotest.(check bool)
            "pg appliedCount >= 8" true
            (Yojson.Safe.Util.(
               member "data" j_pg_up |> member "appliedCount" |> to_int)
            >= 8);

          let rc_pg_dr, out_pg_dr, err_pg_dr =
            run_cmd camavel_bin
              [
                "migrate:check-drift";
                "--database-url";
                pg_db_url;
                "--migrations-dir";
                mdir;
                "--json";
              ]
          in
          Alcotest.(check int) ("pg drift exit 0: " ^ err_pg_dr) 0 rc_pg_dr;
          let j_pg_dr = Yojson.Safe.from_string out_pg_dr in
          Alcotest.(check bool)
            "pg drift matches=true" true
            Yojson.Safe.Util.(
              member "data" j_pg_dr |> member "matches" |> to_bool);
          let parity =
            Yojson.Safe.Util.(member "data" j_pg_dr |> member "dialectParity")
          in
          Alcotest.(check bool)
            "dialectParity checked=true" true
            Yojson.Safe.Util.(member "checked" parity |> to_bool);
          Alcotest.(check bool)
            "dialectParity matches=true" true
            Yojson.Safe.Util.(member "matches" parity |> to_bool);
          Alcotest.(check string)
            "PG 16 and SQLite 3 logical fingerprints match"
            Yojson.Safe.Util.(
              member "postgresLogicalFingerprint" parity |> to_string)
            Yojson.Safe.Util.(
              member "sqliteLogicalFingerprint" parity |> to_string);

          let rc_dbc, out_dbc, err_dbc =
            run_cmd camavel_bin
              ([ "db:check"; "--app-bin"; app_bin; "--database-url"; pg_db_url ]
              @ (if sqlite_db_check_supported () then
                   [ "--sqlite-url"; sqlite_url ]
                 else (
                   log_sqlite_db_check_skip ();
                   []))
              @ [ "--json" ])
          in
          Alcotest.(check int)
            ("camavel db:check exit 0 (out=" ^ out_dbc ^ " err=" ^ err_dbc ^ ")")
            0 rc_dbc;
          let j_dbc = Yojson.Safe.from_string out_dbc in
          Alcotest.(check bool)
            "db:check ok=true" true
            Yojson.Safe.Util.(member "ok" j_dbc |> to_bool);
          Alcotest.(check bool)
            "db:check passed=true" true
            Yojson.Safe.Util.(member "data" j_dbc |> member "passed" |> to_bool);
          let results =
            Yojson.Safe.Util.(
              member "data" j_dbc |> member "results" |> to_list)
          in
          let names =
            List.map
              (fun r -> Yojson.Safe.Util.(member "name" r |> to_string))
              results
          in
          List.iter
            (fun expected_query ->
              Alcotest.(check bool)
                ("db:check verified " ^ expected_query)
                true
                (List.mem expected_query names))
            [
              "Camavel.Cache.Sql.get_pg";
              "Camavel.Cache.Sql.put_pg";
              "Camavel.Cache.Sql.increment_pg";
              "Camavel.Cache.Sql.prune_pg";
              "Camavel_http.Rate_limit.Store.hit_pg";
              "Camavel_http.Rate_limit.prune_pg";
              "Camavel.Schedule.pg_advisory_xact_lock";
              "Camavel.Schedule.claim_lease_pg";
              "Camavel.Schedule.complete_lease";
            ]))

let () =
  Alcotest.run "test_migration_0008_drift"
    [
      ( "Migration_0008_drift_and_db_check",
        [
          Alcotest.test_case
            "0001..0009 PG 16 + SQLite 3 parity and db:check for cache, rate \
             limit, and scheduler queries"
            `Quick test_migration_0008_drift_and_db_check;
        ] );
    ]
