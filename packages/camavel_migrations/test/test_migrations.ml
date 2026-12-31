module Runner = Camavel_migrations.Runner
module Ledger = Camavel_migrations.Ledger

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
      ("camavel_mig_" ^ next_suffix ())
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

let copy_dir ~src ~dst =
  Array.iter
    (fun fname ->
      let sp = Filename.concat src fname in
      if not (Sys.is_directory sp) then
        write_file (Filename.concat dst fname) (read_file sp))
    (Sys.readdir src)

let with_temp_sqlite f =
  let path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_mig_%s.sqlite3" (next_suffix ()))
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
  let schema = "camavel_mig_test_" ^ next_suffix () in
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

let spawn_cli args =
  let out_r, out_w = Unix.pipe () in
  let err_r, err_w = Unix.pipe () in
  let argv = Array.of_list (cli_exe :: args) in
  let pid = Unix.create_process cli_exe argv Unix.stdin out_w err_w in
  Unix.close out_w;
  Unix.close err_w;
  (pid, out_r, err_r)

let wait_cli (pid, out_r, err_r) =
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

let contains_sub ~needle haystack =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then true
  else if nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let parse_single_line_json stdout_s =
  let lines =
    String.split_on_char '\n' (String.trim stdout_s)
    |> List.filter (fun s -> s <> "")
  in
  Alcotest.(check int) "single-line JSON on stdout" 1 (List.length lines);
  Yojson.Safe.from_string (List.hd lines)

let verify_fresh_and_idempotent ~database_url ?schema ~dialect_name () =
  let schema_args =
    match schema with None -> [] | Some s -> [ "--schema"; s ]
  in
  (* 1. Status before migrate: 4 pending, does NOT create schema_migrations *)
  let rc0, out0, _err0 =
    run_cli
      ([
         "migrate:status";
         "--database-url";
         database_url;
         "--migrations-dir";
         starter_migrations_dir;
         "--json";
       ]
      @ schema_args)
  in
  Alcotest.(check int) (dialect_name ^ " initial status exit 0") 0 rc0;
  let j0 = parse_single_line_json out0 in
  let open Yojson.Safe.Util in
  Alcotest.(check int) "schemaVersion 1" 1 (member "schemaVersion" j0 |> to_int);
  Alcotest.(check bool) "initial status ok" true (member "ok" j0 |> to_bool);
  Alcotest.(check int)
    "initial pendingCount=9" 9
    (member "data" j0 |> member "pendingCount" |> to_int);
  (* Verify schema_migrations was NOT created by status *)
  Eio_main.run (fun env ->
      Eio.Switch.run (fun sw ->
          let uri = Uri.of_string database_url in
          let dialect = Result.get_ok (Runner.dialect_of_uri uri) in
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
              let exists = Result.get_ok (Ledger.exists ~dialect conn) in
              Alcotest.(check bool)
                (dialect_name ^ " status did not create schema_migrations")
                false exists)));
  (* 2. Fresh apply -> 4 applied *)
  let rc1, out1, _err1 =
    run_cli
      ([
         "migrate";
         "--database-url";
         database_url;
         "--migrations-dir";
         starter_migrations_dir;
         "--json";
       ]
      @ schema_args)
  in
  Alcotest.(check int) (dialect_name ^ " fresh migrate exit 0") 0 rc1;
  let j1 = parse_single_line_json out1 in
  Alcotest.(check bool) "fresh migrate ok" true (member "ok" j1 |> to_bool);
  let d1 = member "data" j1 in
  Alcotest.(check int) "appliedCount=9" 9 (member "appliedCount" d1 |> to_int);
  Alcotest.(check int)
    "alreadyAppliedCount=0" 0
    (member "alreadyAppliedCount" d1 |> to_int);
  Alcotest.(check (list string))
    "appliedVersions 0001..0009"
    [ "0001"; "0002"; "0003"; "0004"; "0005"; "0006"; "0007"; "0008"; "0009" ]
    (member "appliedVersions" d1 |> to_list |> List.map to_string);
  (* 3. Idempotent re-run -> 0 applied, 5 already applied *)
  let rc2, out2, _err2 =
    run_cli
      ([
         "migrate";
         "--database-url";
         database_url;
         "--migrations-dir";
         starter_migrations_dir;
         "--json";
       ]
      @ schema_args)
  in
  Alcotest.(check int) (dialect_name ^ " rerun migrate exit 0") 0 rc2;
  let j2 = parse_single_line_json out2 in
  let d2 = member "data" j2 in
  Alcotest.(check int)
    "rerun appliedCount=0" 0
    (member "appliedCount" d2 |> to_int);
  Alcotest.(check int)
    "rerun alreadyAppliedCount=9" 9
    (member "alreadyAppliedCount" d2 |> to_int);
  (* 4. Verify 6-column schema_migrations ledger rows directly *)
  Eio_main.run (fun env ->
      Eio.Switch.run (fun sw ->
          let uri = Uri.of_string database_url in
          let dialect = Result.get_ok (Runner.dialect_of_uri uri) in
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
              let rows = Result.get_ok (Ledger.list_rows ~dialect conn) in
              Alcotest.(check int) "9 ledger rows" 9 (List.length rows);
              List.iter
                (fun (r : Ledger.row) ->
                  Alcotest.(check int)
                    "64-hex sha256" 64
                    (String.length r.checksum_sha256);
                  Alcotest.(check bool)
                    "state=applied" true (r.state = Ledger.Applied);
                  Alcotest.(check bool)
                    "execution_ms >= 0" true (r.execution_ms >= 0);
                  Alcotest.(check bool)
                    "applied_at UTC ends with Z" true
                    (String.ends_with ~suffix:"Z" r.applied_at))
                rows)));
  (* 5. migrate:pretend offline JSON *)
  let rc3, out3, _ =
    run_cli
      [
        "migrate:pretend";
        "--dialect";
        dialect_name;
        "--migrations-dir";
        starter_migrations_dir;
        "--json";
      ]
  in
  Alcotest.(check int) (dialect_name ^ " pretend exit 0") 0 rc3;
  let j3 = parse_single_line_json out3 in
  Alcotest.(check int)
    "pretend migrationCount=9" 9
    (member "data" j3 |> member "migrationCount" |> to_int)

let test_fresh_apply_both_dialects () =
  with_temp_sqlite (fun ~path:_ ~url ->
      verify_fresh_and_idempotent ~database_url:url ~dialect_name:"sqlite" ());
  with_temp_pg_schema (fun ~admin_url ~schema ->
      verify_fresh_and_idempotent ~database_url:admin_url ~schema
        ~dialect_name:"postgres" ())

let verify_tamper ~database_url ?schema ~dialect_name () =
  let schema_args =
    match schema with None -> [] | Some s -> [ "--schema"; s ]
  in
  with_temp_dir (fun mig_dir ->
      copy_dir ~src:starter_migrations_dir ~dst:mig_dir;
      let rc, _, _ =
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
      Alcotest.(check int) (dialect_name ^ " initial migrate") 0 rc;
      (* Add pending 0010 that must NOT run after tamper *)
      write_file
        (Filename.concat mig_dir "0010_should_not_run.sql")
        "CREATE TABLE should_not_exist (id INT);\n";
      (* Tamper single byte in 0002 *)
      let target_file =
        if dialect_name = "sqlite" then "0002_create_posts.sqlite.sql"
        else "0002_create_posts.sql"
      in
      let p = Filename.concat mig_dir target_file in
      write_file p (read_file p ^ " ");
      let rc_st, out_st, _ =
        run_cli
          ([
             "migrate:status";
             "--database-url";
             database_url;
             "--migrations-dir";
             mig_dir;
             "--json";
           ]
          @ schema_args)
      in
      Alcotest.(check int) (dialect_name ^ " tamper status exit 5") 5 rc_st;
      let j_st = parse_single_line_json out_st in
      let open Yojson.Safe.Util in
      Alcotest.(check bool) "status ok=false" false (member "ok" j_st |> to_bool);
      let err0 = member "errors" j_st |> to_list |> List.hd in
      Alcotest.(check string)
        "status error code" "checksum_mismatch"
        (member "code" err0 |> to_string);
      let det = member "details" err0 in
      Alcotest.(check bool)
        "expected != actual" true
        (member "expectedChecksumSha256" det
        |> to_string
        <> (member "actualChecksumSha256" det |> to_string));
      let rc_up, out_up, _ =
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
      Alcotest.(check int) (dialect_name ^ " tamper migrate exit 5") 5 rc_up;
      let j_up = parse_single_line_json out_up in
      Alcotest.(check string)
        "migrate error code" "checksum_mismatch"
        (member "errors" j_up |> to_list |> List.hd |> member "code"
       |> to_string);
      (* Verify 0005_should_not_run did NOT execute *)
      Eio_main.run (fun env ->
          Eio.Switch.run (fun sw ->
              let uri = Uri.of_string database_url in
              let dialect = Result.get_ok (Runner.dialect_of_uri uri) in
              let conn =
                Result.get_ok
                  (Caqti_eio_unix.connect ~sw
                     ~stdenv:(env :> Caqti_eio.stdenv)
                     uri)
              in
              let (module C : Caqti_eio.CONNECTION) = conn in
              Fun.protect
                ~finally:(fun () -> C.disconnect ())
                (fun () ->
                  (match schema with
                  | Some s ->
                      let req =
                        Caqti_request.Infix.(
                          Caqti_type.unit ->. Caqti_type.unit)
                          ~oneshot:true
                          (Printf.sprintf "SET search_path TO \"%s\"" s)
                      in
                      ignore (C.exec req ())
                  | None -> ());
                  let rows = Result.get_ok (Ledger.list_rows ~dialect conn) in
                  Alcotest.(check int)
                    "pending 0010 was not applied" 9 (List.length rows)))))

let test_checksum_tamper_both_dialects () =
  with_temp_sqlite (fun ~path:_ ~url ->
      verify_tamper ~database_url:url ~dialect_name:"sqlite" ());
  with_temp_pg_schema (fun ~admin_url ~schema ->
      verify_tamper ~database_url:admin_url ~schema ~dialect_name:"postgres" ())

let test_pg_advisory_lock () =
  with_temp_pg_schema (fun ~admin_url ~schema ->
      (* 1. Held lock timeout reporting classId=1819436652, objId, timeoutMs *)
      Eio_main.run (fun env ->
          Eio.Switch.run (fun sw ->
              let uri = Uri.of_string admin_url in
              let conn =
                Result.get_ok
                  (Caqti_eio_unix.connect ~sw
                     ~stdenv:(env :> Caqti_eio.stdenv)
                     uri)
              in
              let (module C : Caqti_eio.CONNECTION) = conn in
              Fun.protect
                ~finally:(fun () -> C.disconnect ())
                (fun () ->
                  let hash_req =
                    Caqti_request.Infix.(Caqti_type.string ->! Caqti_type.int32)
                      ~oneshot:true "SELECT hashtext($1)::int4"
                  in
                  let obj_id = Result.get_ok (C.find hash_req schema) in
                  let lock_req =
                    Caqti_request.Infix.(
                      Caqti_type.(t2 int32 int32) ->! Caqti_type.bool)
                      ~oneshot:true "SELECT pg_try_advisory_lock($1, $2)"
                  in
                  let acquired =
                    Result.get_ok
                      (C.find lock_req
                         (Runner.pg_advisory_lock_class_id, obj_id))
                  in
                  Alcotest.(check bool)
                    "test holder acquired lock" true acquired;
                  Fun.protect
                    ~finally:(fun () ->
                      let unlock_req =
                        Caqti_request.Infix.(
                          Caqti_type.(t2 int32 int32) ->! Caqti_type.bool)
                          ~oneshot:true "SELECT pg_advisory_unlock($1, $2)"
                      in
                      ignore
                        (C.find unlock_req
                           (Runner.pg_advisory_lock_class_id, obj_id)))
                    (fun () ->
                      let rc, out_s, _ =
                        run_cli
                          [
                            "migrate";
                            "--database-url";
                            admin_url;
                            "--schema";
                            schema;
                            "--migrations-dir";
                            starter_migrations_dir;
                            "--lock-timeout-ms";
                            "250";
                            "--json";
                          ]
                      in
                      Alcotest.(check int) "held lock exit 4" 4 rc;
                      let j = parse_single_line_json out_s in
                      let open Yojson.Safe.Util in
                      let err0 = member "errors" j |> to_list |> List.hd in
                      Alcotest.(check string)
                        "lock_timeout code" "lock_timeout"
                        (member "code" err0 |> to_string);
                      let det = member "details" err0 in
                      Alcotest.(check int)
                        "classId = 1819436652" 1819436652
                        (member "classId" det |> to_int);
                      Alcotest.(check int)
                        "objId matches hashtext(schema)" (Int32.to_int obj_id)
                        (member "objId" det |> to_int);
                      Alcotest.(check int)
                        "timeoutMs = 250" 250
                        (member "timeoutMs" det |> to_int);
                      (* Also verify fiber cancellation while waiting does not wedge *)
                      let cancelled = ref false in
                      (try
                         Eio.Time.with_timeout_exn env#clock 0.15 (fun () ->
                             let cfg =
                               {
                                 Runner.default_config with
                                 migrations_dir = starter_migrations_dir;
                                 target_schema = Some schema;
                                 lock_timeout_ms = 5000;
                               }
                             in
                             ignore
                               (Runner.up ~sw
                                  ~env:(env :> Caqti_eio.stdenv)
                                  ~database_url:uri ~config:cfg))
                       with Eio.Time.Timeout -> cancelled := true);
                      Alcotest.(check bool)
                        "waiting fiber cancelled promptly" true !cancelled))));
      (* 2. Two concurrent OS processes racing on fresh schema -> 4 + 0, both exit 0 *)
      let args =
        [
          "migrate";
          "--database-url";
          admin_url;
          "--schema";
          schema;
          "--migrations-dir";
          starter_migrations_dir;
          "--lock-timeout-ms";
          "10000";
          "--json";
        ]
      in
      let p1 = spawn_cli args in
      let p2 = spawn_cli args in
      let rc1, out1, err1 = wait_cli p1 in
      let rc2, out2, err2 = wait_cli p2 in
      Alcotest.(check int) ("race p1 exit 0: " ^ err1) 0 rc1;
      Alcotest.(check int) ("race p2 exit 0: " ^ err2) 0 rc2;
      let j1 = parse_single_line_json out1 in
      let j2 = parse_single_line_json out2 in
      let open Yojson.Safe.Util in
      let c1 = member "data" j1 |> member "appliedCount" |> to_int in
      let c2 = member "data" j2 |> member "appliedCount" |> to_int in
      Alcotest.(check (list int))
        "two-process race applies 9 + 0" [ 0; 9 ]
        (List.sort Int.compare [ c1; c2 ]))

let test_sqlite_wal_concurrency () =
  (* 1. Two concurrent processes racing on empty SQLite file *)
  with_temp_sqlite (fun ~path:_ ~url ->
      let args =
        [
          "migrate";
          "--database-url";
          url;
          "--migrations-dir";
          starter_migrations_dir;
          "--lock-timeout-ms";
          "10000";
          "--json";
        ]
      in
      let p1 = spawn_cli args in
      let p2 = spawn_cli args in
      let rc1, out1, err1 = wait_cli p1 in
      let rc2, out2, err2 = wait_cli p2 in
      Alcotest.(check int) ("sqlite race p1 exit 0: " ^ err1) 0 rc1;
      Alcotest.(check int) ("sqlite race p2 exit 0: " ^ err2) 0 rc2;
      let j1 = parse_single_line_json out1 in
      let j2 = parse_single_line_json out2 in
      let open Yojson.Safe.Util in
      let c1 = member "data" j1 |> member "appliedCount" |> to_int in
      let c2 = member "data" j2 |> member "appliedCount" |> to_int in
      Alcotest.(check (list int))
        "sqlite two-process race applies 9 + 0" [ 0; 9 ]
        (List.sort Int.compare [ c1; c2 ]));
  (* 2. Competing BEGIN IMMEDIATE writer exceeding timeout -> exit 4 lock_timeout *)
  with_temp_sqlite (fun ~path:_ ~url ->
      Eio_main.run (fun env ->
          Eio.Switch.run (fun sw ->
              let uri = Uri.of_string url in
              let conn =
                Result.get_ok
                  (Caqti_eio_unix.connect ~sw
                     ~stdenv:(env :> Caqti_eio.stdenv)
                     uri)
              in
              let (module C : Caqti_eio.CONNECTION) = conn in
              let exec sql =
                let req =
                  Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
                    ~oneshot:true sql
                in
                Result.get_ok (C.exec req ())
              in
              let wal_req =
                Caqti_request.Infix.(Caqti_type.unit ->* Caqti_type.string)
                  ~oneshot:true "PRAGMA journal_mode = WAL"
              in
              ignore (C.collect_list wal_req ());
              Fun.protect
                ~finally:(fun () ->
                  ignore (try exec "ROLLBACK" with _ -> ());
                  C.disconnect ())
                (fun () ->
                  exec "BEGIN IMMEDIATE";
                  exec "CREATE TABLE IF NOT EXISTS _blocker (id INT)";
                  let rc, out_s, _ =
                    run_cli
                      [
                        "migrate";
                        "--database-url";
                        url;
                        "--migrations-dir";
                        starter_migrations_dir;
                        "--lock-timeout-ms";
                        "250";
                        "--json";
                      ]
                  in
                  Alcotest.(check int) "sqlite busy lock exit 4" 4 rc;
                  let j = parse_single_line_json out_s in
                  let open Yojson.Safe.Util in
                  Alcotest.(check string)
                    "sqlite lock_timeout code" "lock_timeout"
                    (member "errors" j |> to_list |> List.hd |> member "code"
                   |> to_string)))));
  (* 3. Competing BEGIN IMMEDIATE releases within timeout -> succeeds (exit 0) *)
  with_temp_sqlite (fun ~path:_ ~url ->
      Eio_main.run (fun env ->
          Eio.Switch.run (fun sw ->
              let uri = Uri.of_string url in
              let conn =
                Result.get_ok
                  (Caqti_eio_unix.connect ~sw
                     ~stdenv:(env :> Caqti_eio.stdenv)
                     uri)
              in
              let (module C : Caqti_eio.CONNECTION) = conn in
              let exec sql =
                let req =
                  Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
                    ~oneshot:true sql
                in
                Result.get_ok (C.exec req ())
              in
              let wal_req =
                Caqti_request.Infix.(Caqti_type.unit ->* Caqti_type.string)
                  ~oneshot:true "PRAGMA journal_mode = WAL"
              in
              ignore (C.collect_list wal_req ());
              exec "BEGIN IMMEDIATE";
              exec "CREATE TABLE IF NOT EXISTS _delayed_blocker (id INT)";
              Eio.Fiber.both
                (fun () ->
                  Eio.Time.sleep env#clock 0.2;
                  exec "COMMIT";
                  C.disconnect ())
                (fun () ->
                  let cfg =
                    {
                      Runner.default_config with
                      migrations_dir = starter_migrations_dir;
                      lock_timeout_ms = 3000;
                    }
                  in
                  match
                    Runner.up ~sw
                      ~env:(env :> Caqti_eio.stdenv)
                      ~database_url:uri ~config:cfg
                  with
                  | Error err -> Alcotest.fail (Runner.error_to_string err)
                  | Ok summary ->
                      Alcotest.(check int)
                        "delayed release applied 9" 9
                        (List.length summary.applied)))))

let test_nontx_concurrently_and_recovery () =
  with_temp_pg_schema (fun ~admin_url ~schema ->
      with_temp_dir (fun mig_dir ->
          copy_dir ~src:starter_migrations_dir ~dst:mig_dir;
          (* Add 0010 with CREATE INDEX CONCURRENTLY *)
          write_file
            (Filename.concat mig_dir "0010_concurrent_posts_idx.sql")
            "-- camavel: transaction=false\n\
             CREATE INDEX CONCURRENTLY idx_posts_title_conc ON posts (title);\n";
          let rc1, out1, err1 =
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
          Alcotest.(check int)
            ("CREATE INDEX CONCURRENTLY exit 0: " ^ err1)
            0 rc1;
          let j1 = parse_single_line_json out1 in
          let open Yojson.Safe.Util in
          Alcotest.(check int)
            "applied 10 including nontx" 10
            (member "data" j1 |> member "appliedCount" |> to_int);
          (* Add 0011 broken non-transactional migration failing at statement 2 *)
          let p9_broken = Filename.concat mig_dir "0011_broken_nontx.sql" in
          write_file p9_broken
            "-- camavel: transaction=false\n\
             CREATE TABLE nontx_partial (id INT);\n\
             SELECT * FROM definitely_missing_table_xyz;\n";
          let rc2, out2, err2 =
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
          Alcotest.(check int) "broken nontx exit 4" 4 rc2;
          let j2 = parse_single_line_json out2 in
          let e2 = member "errors" j2 |> to_list |> List.hd in
          Alcotest.(check string)
            "sql_execution_failed code" "sql_execution_failed"
            (member "code" e2 |> to_string);
          let d2 = member "details" e2 in
          Alcotest.(check int)
            "statementIndex=2" 2
            (member "statementIndex" d2 |> to_int);
          Alcotest.(check string)
            "stateRecorded=failed_nontx" "failed_nontx"
            (member "stateRecorded" d2 |> to_string);
          let rec_cmds =
            member "recoveryCommands" d2 |> to_list |> List.map to_string
          in
          Alcotest.(check (list string))
            "exact recovery commands in JSON"
            [
              "camavel migrate --resolve-failed-nontx 0011 --mark-applied";
              "camavel migrate --resolve-failed-nontx 0011 --delete-record";
            ]
            rec_cmds;
          Alcotest.(check bool)
            "recovery command in stderr" true
            (contains_sub ~needle:"--resolve-failed-nontx 0011 --delete-record"
               err2);
          (* Subsequent migrate run is blocked with exit 4 blocked_by_failed_nontx *)
          let rc3, out3, err3 =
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
          Alcotest.(check int) "blocked_by_failed_nontx exit 4" 4 rc3;
          let j3 = parse_single_line_json out3 in
          let e3 = member "errors" j3 |> to_list |> List.hd in
          Alcotest.(check string)
            "blocked code" "blocked_by_failed_nontx"
            (member "code" e3 |> to_string);
          Alcotest.(check bool)
            "blocked stderr includes --mark-applied" true
            (contains_sub ~needle:"--resolve-failed-nontx 0011 --mark-applied"
               err3);
          (* Recover via --delete-record, fix migration, and re-run *)
          ignore
            (Camavel_db.Pool.Admin.pg_exec ~conninfo:admin_url
               (Printf.sprintf "DROP TABLE IF EXISTS \"%s\".nontx_partial"
                  schema));
          let rc4, out4, err4 =
            run_cli
              [
                "migrate";
                "--database-url";
                admin_url;
                "--schema";
                schema;
                "--resolve-failed-nontx";
                "0011";
                "--delete-record";
                "--json";
              ]
          in
          Alcotest.(check int) ("resolve --delete-record exit 0: " ^ err4) 0 rc4;
          ignore (parse_single_line_json out4);
          write_file p9_broken
            "-- camavel: transaction=false\n\
             CREATE TABLE nontx_partial (id INT);\n";
          let rc5, out5, err5 =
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
          Alcotest.(check int) ("re-run fixed 0011 exit 0: " ^ err5) 0 rc5;
          let j5 = parse_single_line_json out5 in
          Alcotest.(check int)
            "fixed 0011 applied" 1
            (member "data" j5 |> member "appliedCount" |> to_int);
          (* Now test --mark-applied recovery on 0012 *)
          let p10 = Filename.concat mig_dir "0012_mark_applied_nontx.sql" in
          write_file p10
            "-- camavel: transaction=false\n\
             CREATE TABLE nontx_mark_tbl (id INT);\n\
             SELECT * FROM missing_second_stmt_xyz;\n";
          let rc6, _, _ =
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
          Alcotest.(check int) "0012 fails nontx exit 4" 4 rc6;
          let rc7, out7, err7 =
            run_cli
              [
                "migrate";
                "--database-url";
                admin_url;
                "--schema";
                schema;
                "--resolve-failed-nontx";
                "0012";
                "--mark-applied";
                "--json";
              ]
          in
          Alcotest.(check int) ("resolve --mark-applied exit 0: " ^ err7) 0 rc7;
          ignore (parse_single_line_json out7);
          let rc8, out8, err8 =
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
          Alcotest.(check int)
            ("post mark-applied migrate exit 0: " ^ err8)
            0 rc8;
          let j8 = parse_single_line_json out8 in
          Alcotest.(check int)
            "post mark-applied appliedCount=0" 0
            (member "data" j8 |> member "appliedCount" |> to_int)))

let test_credential_redaction () =
  let secret_pw = "ultra_secret_db_pw_98765" in
  let bad_scheme_url =
    Printf.sprintf "mysql://alice:%s@127.0.0.1:3306/app" secret_pw
  in
  let redacted = Runner.redact_uri (Uri.of_string bad_scheme_url) in
  Alcotest.(check bool)
    "redact_uri scrubs password" false
    (contains_sub ~needle:secret_pw redacted);
  Alcotest.(check bool)
    "redact_uri includes <REDACTED>" true
    (contains_sub ~needle:"<REDACTED>" redacted);
  let rc1, out1, err1 =
    run_cli
      [
        "migrate";
        "--database-url";
        bad_scheme_url;
        "--migrations-dir";
        starter_migrations_dir;
        "--json";
      ]
  in
  Alcotest.(check int) "invalid scheme exit 3" 3 rc1;
  Alcotest.(check bool)
    "invalid scheme stdout does not leak password" false
    (contains_sub ~needle:secret_pw out1);
  Alcotest.(check bool)
    "invalid scheme stderr does not leak password" false
    (contains_sub ~needle:secret_pw err1);
  Alcotest.(check bool)
    "invalid scheme includes <REDACTED>" true
    (contains_sub ~needle:"<REDACTED>" out1);
  let unreachable_url =
    Printf.sprintf "postgresql://bob:%s@127.0.0.1:1/nonexistent" secret_pw
  in
  let rc2, out2, err2 =
    run_cli
      [
        "migrate";
        "--database-url";
        unreachable_url;
        "--migrations-dir";
        starter_migrations_dir;
        "--json";
      ]
  in
  Alcotest.(check int) "unreachable PG exit 4" 4 rc2;
  Alcotest.(check bool)
    "unreachable stdout does not leak password" false
    (contains_sub ~needle:secret_pw out2);
  Alcotest.(check bool)
    "unreachable stderr does not leak password" false
    (contains_sub ~needle:secret_pw err2)

let test_runner_serializers_and_errors () =
  let module R = Camavel_migrations.Runner in
  let check_dialect label uri expected =
    match R.dialect_of_uri (Uri.of_string uri) with
    | Ok d ->
        Alcotest.(check string) label expected (Camavel_db.Dialect.to_string d)
    | Error _ -> Alcotest.fail (label ^ " rejected")
  in
  check_dialect "postgres url" "postgresql://u:p@h/db" "postgres";
  check_dialect "postgres scheme" "postgres://u:p@h/db" "postgres";
  check_dialect "sqlite url" "sqlite3:///tmp/db.sqlite3" "sqlite";
  check_dialect "sqlite scheme" "sqlite:///tmp/db.sqlite3" "sqlite";
  List.iter
    (fun uri ->
      match R.dialect_of_uri (Uri.of_string uri) with
      | Error _ -> ()
      | Ok _ -> Alcotest.fail ("accepted unsupported URI " ^ uri))
    [ "mysql://u:p@h/db"; "not a uri" ];
  let redacted = R.redact_uri (Uri.of_string "postgresql://user:secret@h/db") in
  Alcotest.(check bool)
    "redact_uri hides password" false
    (let n = "secret" in
     let rec scan i =
       i + String.length n <= String.length redacted
       && (String.sub redacted i (String.length n) = n || scan (i + 1))
     in
     scan 0);
  Alcotest.(check bool)
    "recovery commands available" true
    (List.length (R.recovery_commands_for ~version:"0004") > 0);

  let errors : R.error list =
    [
      R.Invalid_database_url "bad";
      R.Invalid_migration_dir "missing";
      R.Connection_failed "down";
      R.Lock_timeout
        {
          dialect = Camavel_db.Dialect.Postgres;
          class_id = Some 1l;
          obj_id = None;
          schema = Some "public";
          timeout_ms = 1000;
        };
      R.Checksum_mismatch
        { version = "0001"; name = "init"; expected = "a"; actual = "b" };
      R.Missing_applied_file
        { version = "0001"; name = "init"; recorded_checksum = "a" };
      R.Blocked_by_failed_nontx
        {
          version = "0002";
          name = "idx";
          applied_at = "2026-01-01T00:00:00Z";
          recovery_commands = [ "camavel migrate:resolve" ];
        };
      R.Sql_execution_failed
        {
          version = "0003";
          name = "update";
          statement_index = 2;
          tx_mode = Camavel_migrations.Splitter.Transactional;
          state_recorded = Some Camavel_migrations.Ledger.Applied;
          recovery_commands = [ "fix" ];
          message = "boom secret";
        };
      R.Resolution_failed { version = "0004"; message = "nope" };
    ]
  in
  List.iter
    (fun err ->
      Alcotest.(check bool)
        "error code nonempty" true
        (String.length (R.error_code err) > 0);
      Alcotest.(check bool)
        "error string nonempty" true
        (String.length (R.error_to_string err) > 0);
      Alcotest.(check bool)
        "error details JSON" true
        (match R.error_details_to_yojson err with
        | Some (`Assoc _) | None -> true
        | Some _ -> false))
    errors;

  let summary : R.apply_summary =
    {
      dialect = Camavel_db.Dialect.Postgres;
      applied =
        [
          {
            version = "0001";
            name = "init";
            tx_mode = Camavel_migrations.Splitter.Transactional;
            execution_ms = 12;
            checksum_sha256 = "abc";
          };
          {
            version = "0002";
            name = "nontx";
            tx_mode = Camavel_migrations.Splitter.Non_transactional;
            execution_ms = 5;
            checksum_sha256 = "def";
          };
        ];
      already_applied_count = 1;
      elapsed_ms = 42;
    }
  in
  let summary_json = R.apply_summary_data_to_yojson summary in
  let open Yojson.Safe.Util in
  Alcotest.(check int)
    "apply summary appliedCount" 2
    (summary_json |> member "appliedCount" |> to_int);
  Alcotest.(check int)
    "apply summary alreadyApplied" 1
    (summary_json |> member "alreadyAppliedCount" |> to_int);

  let status_entries : R.status_entry list =
    [
      {
        version = "0001";
        name = "init";
        path = Some "migrations/0001_init.sql";
        dialect_override = None;
        status = R.Applied;
        tx_mode = Some Camavel_migrations.Splitter.Transactional;
        execution_ms = Some 3;
        applied_at = Some "2026-01-01T00:00:00Z";
        checksum_sha256 = "abc";
      };
      {
        version = "0002";
        name = "idx";
        path = None;
        dialect_override = Some Camavel_db.Dialect.Sqlite;
        status = R.Pending;
        tx_mode = None;
        execution_ms = None;
        applied_at = None;
        checksum_sha256 = "";
      };
      {
        version = "0003";
        name = "bad";
        path = Some "x";
        dialect_override = None;
        status = R.Failed_nontx;
        tx_mode = Some Camavel_migrations.Splitter.Non_transactional;
        execution_ms = Some 1;
        applied_at = None;
        checksum_sha256 = "z";
      };
      {
        version = "0004";
        name = "drift";
        path = Some "y";
        dialect_override = None;
        status = R.Checksum_mismatch { recorded = "a"; current = "b" };
        tx_mode = None;
        execution_ms = None;
        applied_at = None;
        checksum_sha256 = "b";
      };
      {
        version = "0005";
        name = "missing";
        path = None;
        dialect_override = None;
        status = R.Missing_file;
        tx_mode = None;
        execution_ms = None;
        applied_at = None;
        checksum_sha256 = "";
      };
    ]
  in
  let status_json =
    R.status_data_to_yojson ~dialect:Camavel_db.Dialect.Sqlite status_entries
  in
  Alcotest.(check int)
    "status appliedCount" 1
    (status_json |> member "appliedCount" |> to_int);
  Alcotest.(check int)
    "status pendingCount" 1
    (status_json |> member "pendingCount" |> to_int);
  Alcotest.(check int)
    "status checksumMismatchCount" 1
    (status_json |> member "checksumMismatchCount" |> to_int);
  Alcotest.(check int)
    "status missingFileCount" 1
    (status_json |> member "missingFileCount" |> to_int);
  Alcotest.(check bool)
    "status migrations array" true
    (match status_json |> member "migrations" with
    | `List xs -> List.length xs = 5
    | _ -> false);

  let pretend_items : (R.migration_file * string list) list =
    [
      ( {
          version = "0001";
          name = "init";
          path = "migrations/0001_init.sql";
          dialect_override = Some Camavel_db.Dialect.Postgres;
          tx_mode = Camavel_migrations.Splitter.Transactional;
          sql = "CREATE TABLE t (id INT);";
          checksum_sha256 = "abc";
        },
        [ "CREATE TABLE t (id INT)" ] );
    ]
  in
  let pretend_json =
    R.pretend_data_to_yojson ~dialect:Camavel_db.Dialect.Postgres pretend_items
  in
  Alcotest.(check bool)
    "pretend migrations array" true
    (match pretend_json |> member "migrations" with
    | `List [ _ ] -> true
    | _ -> false)

let test_runner_missing_dir_and_url_errors () =
  let module R = Camavel_migrations.Runner in
  let missing =
    Filename.concat
      (Filename.get_temp_dir_name ())
      "camavel_missing_migrations_dir"
  in
  let rec rm_rf p =
    if Sys.file_exists p then
      if Sys.is_directory p then (
        Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
        Unix.rmdir p)
      else Unix.unlink p
  in
  rm_rf missing;
  (match
     R.discover ~dialect:Camavel_db.Dialect.Sqlite ~migrations_dir:missing
   with
  | Error (R.Invalid_migration_dir _) -> ()
  | _ -> Alcotest.fail "discover missing dir expected Invalid_migration_dir");
  (match
     R.pretend ~dialect:Camavel_db.Dialect.Sqlite ~migrations_dir:missing
   with
  | Error (R.Invalid_migration_dir _) -> ()
  | _ -> Alcotest.fail "pretend missing dir expected Invalid_migration_dir");
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let stdenv = (env :> Caqti_eio.stdenv) in
  let config = { R.default_config with migrations_dir = missing } in
  (match
     R.up ~sw ~env:stdenv
       ~database_url:(Uri.of_string "sqlite3::memory:")
       ~config
   with
  | Error (R.Invalid_migration_dir _) -> ()
  | _ -> Alcotest.fail "up missing dir expected Invalid_migration_dir");
  let url = Uri.of_string "mysql://user:pass@example.test/db" in
  match R.up ~sw ~env:stdenv ~database_url:url ~config:R.default_config with
  | Error (R.Invalid_database_url _) -> ()
  | _ -> Alcotest.fail "up invalid URL expected Invalid_database_url"

let test_runner_bad_sql_error () =
  let module R = Camavel_migrations.Runner in
  with_temp_dir @@ fun dir ->
  let migrations = Filename.concat dir "migrations" in
  Unix.mkdir migrations 0o755;
  let oc = open_out_bin (Filename.concat migrations "0001_bad.sql") in
  output_string oc "CREATE TABLE ok (id INTEGER);\nTHIS IS NOT SQL;\n";
  close_out oc;
  let db = Filename.concat dir "bad.sqlite3" in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let stdenv = (env :> Caqti_eio.stdenv) in
  let config = { R.default_config with migrations_dir = migrations } in
  match
    R.up ~sw ~env:stdenv
      ~database_url:(Uri.of_string ("sqlite3://" ^ db))
      ~config
  with
  | Ok _ -> Alcotest.fail "bad SQL migration unexpectedly succeeded"
  | Error (R.Sql_execution_failed { version; statement_index; message; _ }) ->
      Alcotest.(check string) "bad SQL version" "0001" version;
      Alcotest.(check int) "bad SQL statement index" 2 statement_index;
      Alcotest.(check bool) "bad SQL message" true (String.length message > 0)
  | Error err ->
      Alcotest.fail ("bad SQL returned wrong error: " ^ R.error_to_string err)

(* F-031: replacing a parent table must not cascade into its children. *)
let test_sqlite_rebuild () =
  let module R = Camavel_migrations.Runner in
  with_temp_dir @@ fun dir ->
  let migrations = Filename.concat dir "migrations" in
  Unix.mkdir migrations 0o755;
  let add name sql = write_file (Filename.concat migrations name) sql in
  add "0001_create.sql"
    "CREATE TABLE parents (id INTEGER PRIMARY KEY, name TEXT);\n\
     CREATE TABLE children (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL \
     REFERENCES parents(id) ON DELETE CASCADE);\n\
     INSERT INTO parents VALUES (1, 'a'), (2, 'b');\n\
     INSERT INTO children VALUES (10, 1), (20, 2);\n";
  let rebuild ~where =
    "-- camavel: sqlite-rebuild=true\n\
     CREATE TABLE parents_new (id INTEGER PRIMARY KEY, name TEXT NOT NULL);\n\
     INSERT INTO parents_new SELECT id, name FROM parents" ^ where
    ^ ";\nDROP TABLE parents;\nALTER TABLE parents_new RENAME TO parents;\n"
  in
  add "0002_rebuild.sql" (rebuild ~where:"");
  let url = Uri.of_string ("sqlite3://" ^ Filename.concat dir "r.sqlite3") in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let stdenv = (env :> Caqti_eio.stdenv) in
  let up () =
    R.up ~sw ~env:stdenv ~database_url:url
      ~config:{ R.default_config with migrations_dir = migrations }
  in
  let count sql =
    match Caqti_eio_unix.connect ~sw ~stdenv url with
    | Error e -> Alcotest.fail (Caqti_error.show e)
    | Ok (module C : Caqti_eio.CONNECTION) -> (
        let req =
          Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
            ~oneshot:true sql
        in
        match C.find req () with
        | Ok n ->
            C.disconnect ();
            n
        | Error e -> Alcotest.fail (Caqti_error.show e))
  in
  let children = "SELECT count(*) FROM children" in
  (match up () with
  | Ok _ -> ()
  | Error e -> Alcotest.fail (R.error_to_string e));
  Alcotest.(check int) "children survive the rebuild" 2 (count children);
  (* Dropping a parent row that a child needs must roll the rebuild back. *)
  add "0003_lossy.sql" (rebuild ~where:" WHERE id = 1");
  (match up () with
  | Ok _ -> Alcotest.fail "a rebuild that orphans rows was committed"
  | Error e ->
      let msg = R.error_to_string e in
      if not (Astring.String.is_infix ~affix:"children -> parents" msg) then
        Alcotest.fail ("unexpected error: " ^ msg));
  Alcotest.(check int)
    "parents restored" 2
    (count "SELECT count(*) FROM parents");
  Alcotest.(check int) "children restored" 2 (count children);
  (* Foreign keys are back on for the next migration of the same run. *)
  add "0003_lossy.sql" (rebuild ~where:"");
  add "0004_delete.sql" "DELETE FROM parents WHERE id = 1;\n";
  (match up () with
  | Ok _ -> ()
  | Error e -> Alcotest.fail (R.error_to_string e));
  Alcotest.(check int) "cascade works after a rebuild" 1 (count children)

let () =
  Alcotest.run "camavel_migrations"
    [
      ( "apply_and_ledger",
        [
          Alcotest.test_case
            "fresh 0001..0004 apply, idempotency, status, pretend" `Quick
            test_fresh_apply_both_dialects;
          Alcotest.test_case "SHA-256 tamper detection (exit 5)" `Quick
            test_checksum_tamper_both_dialects;
        ] );
      ( "concurrency",
        [
          Alcotest.test_case "PostgreSQL 16 advisory lock 1819436652" `Quick
            test_pg_advisory_lock;
          Alcotest.test_case "SQLite 3 WAL lockfile + BEGIN IMMEDIATE" `Quick
            test_sqlite_wal_concurrency;
        ] );
      ( "nontx_and_security",
        [
          Alcotest.test_case
            "CREATE INDEX CONCURRENTLY, failed_nontx block, and recovery" `Quick
            test_nontx_concurrently_and_recovery;
          Alcotest.test_case "database URL credential redaction" `Quick
            test_credential_redaction;
          Alcotest.test_case "runner errors, dialect parsing, and JSON" `Quick
            test_runner_serializers_and_errors;
          Alcotest.test_case "runner missing dir and invalid URL errors" `Quick
            test_runner_missing_dir_and_url_errors;
          Alcotest.test_case "runner bad SQL statement error" `Quick
            test_runner_bad_sql_error;
          Alcotest.test_case "SQLite table rebuild keeps child rows" `Quick
            test_sqlite_rebuild;
        ] );
    ]
