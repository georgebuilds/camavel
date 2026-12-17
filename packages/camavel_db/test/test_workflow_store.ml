(* Dual-dialect tests for Camavel_db.Workflow_store, opt-in 0010 migration,
   migrate:check-drift, and Db_check query verification. *)

module Ws = Camavel_db.Workflow_store

let skip_unless_sqlite_returning () =
  if not (Camavel_db.Pool.sqlite_version_supported ()) then (
    Printf.eprintf
      "SKIP: SQLite %s is older than %s (RETURNING is required)\n%!"
      (Camavel_db.Pool.sqlite_version ())
      Camavel_db.Pool.sqlite_minimum_version;
    Alcotest.skip ())

let starter_migrations_dir () =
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

let workflow_migrations_dir () =
  let candidates =
    [
      "packages/camavel_db/migrations/workflows";
      "../migrations/workflows";
      "../../camavel_db/migrations/workflows";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate packages/camavel_db/migrations/workflows"

let mk_temp_dir prefix =
  let base =
    Printf.sprintf "%s_%d_%06x" prefix (Unix.getpid ())
      (Random.bits () land 0xFFFFFF)
  in
  let dir = Filename.concat (Filename.get_temp_dir_name ()) base in
  Unix.mkdir dir 0o755;
  dir

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter
        (fun entry -> rm_rf (Filename.concat path entry))
        (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path

let copy_file src dst =
  let data = In_channel.with_open_bin src In_channel.input_all in
  Out_channel.with_open_bin dst (fun oc -> Out_channel.output_string oc data)

let build_combined_migrations_dir () =
  let dir = mk_temp_dir "camavel_wf_mig" in
  let starter_dir = starter_migrations_dir () in
  Array.iter
    (fun name ->
      let src = Filename.concat starter_dir name in
      if not (Sys.is_directory src) then
        copy_file src (Filename.concat dir name))
    (Sys.readdir starter_dir);
  (match Ws.Migration.write_to_dir ~migrations_dir:dir () with
  | Ok _ -> ()
  | Error msg -> failwith ("write_to_dir failed: " ^ msg));
  dir

let pg_url_opt () =
  let rec pick = function
    | [] -> None
    | k :: rest -> (
        match Sys.getenv_opt k with
        | Some v when String.length (String.trim v) > 0 -> Some (String.trim v)
        | _ -> pick rest)
  in
  pick [ "TEST_DATABASE_URL"; "DATABASE_URL"; "CAMAVEL_TEST_PG_URL" ]

let test_migration_files_match_embedded () =
  let wf_dir = workflow_migrations_dir () in
  let pg_disk =
    In_channel.with_open_bin
      (Filename.concat wf_dir "0010_create_workflows.sql")
      In_channel.input_all
  in
  let sq_disk =
    In_channel.with_open_bin
      (Filename.concat wf_dir "0010_create_workflows.sqlite.sql")
      In_channel.input_all
  in
  Alcotest.(check string)
    "pg sql matches disk" Ws.Migration.sql_postgres pg_disk;
  Alcotest.(check string)
    "sqlite sql matches disk" Ws.Migration.sql_sqlite sq_disk;
  let tmp = mk_temp_dir "camavel_wf_write" in
  Fun.protect
    ~finally:(fun () -> rm_rf tmp)
    (fun () ->
      (match Ws.Migration.write_to_dir ~migrations_dir:tmp () with
      | Ok paths -> Alcotest.(check int) "wrote 2 files" 2 (List.length paths)
      | Error e -> Alcotest.fail ("write_to_dir unexpected error: " ^ e));
      match Ws.Migration.write_to_dir ~migrations_dir:tmp () with
      | Ok _ -> Alcotest.fail "Expected write_to_dir to refuse overwrite"
      | Error _ -> ())

let test_opt_in_query_registration () =
  let saved = Camavel_db.Query_registry.all () in
  Fun.protect
    ~finally:(fun () -> Camavel_db.Query_registry.restore_for_test saved)
    (fun () ->
      Camavel_db.Query_registry.clear_for_test ();
      let before =
        List.filter
          (fun (Camavel_db.Query_registry.Entry e) ->
            String.starts_with ~prefix:"Camavel_db.Workflow_store." e.name)
          (Camavel_db.Query_registry.all ())
      in
      Alcotest.(check int)
        "0 workflow queries before opt-in" 0 (List.length before);
      Ws.ensure_registered ();
      let after =
        List.filter
          (fun (Camavel_db.Query_registry.Entry e) ->
            String.starts_with ~prefix:"Camavel_db.Workflow_store." e.name)
          (Camavel_db.Query_registry.all ())
      in
      Alcotest.(check bool)
        "registered workflow queries after opt-in" true
        (List.length after >= 30))

let run_crud_suite ~label pool =
  let now = Ptime_clock.now () in
  let tc =
    {
      Camavel_db.Trace_context.correlation_id = "corr-" ^ label;
      trace_id = "0123456789abcdef0123456789abcdef";
      span_id = "0123456789abcdef";
      parent_span_id = None;
      sampled = true;
    }
  in
  let run_id = "wfr_" ^ label ^ "_001" in
  (* 1. Create + idempotent dedup inside one tx *)
  let created_run =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           let r1 =
             Ws.create_run tx ~id:run_id ~workflow_name:"order.fulfill"
               ~workflow_version:1 ~idempotency_key:("idem-" ^ label)
               ~queue:"default" ~input_json:{|{"orderId":42}|}
               ~trace_context:(Some tc)
           in
           let r2 =
             Ws.create_run tx ~id:(run_id ^ "_dup")
               ~workflow_name:"order.fulfill" ~workflow_version:1
               ~idempotency_key:("idem-" ^ label) ~queue:"default"
               ~input_json:{|{"orderId":42}|} ~trace_context:None
           in
           match (r1, r2) with
           | Ws.Created a, Ws.Existing b ->
               Alcotest.(check string) "dedup returns original id" a.id b.id;
               Alcotest.(check (option string))
                 "correlation preserved"
                 (Some ("corr-" ^ label))
                 a.correlation_id;
               Ok a
           | _ -> Alcotest.fail "Expected Created then Existing"))
  in
  Alcotest.(check string)
    "initial status pending" "pending"
    (Ws.run_status_to_string created_run.status);

  (* 2. Running + steps + compensation tracking *)
  Result.get_ok
    (Camavel_db.Tx.transaction pool (fun tx ->
         let ok_run = Ws.mark_run_running_tx tx ~run_id ~now in
         Alcotest.(check bool) "mark running succeeded" true ok_run;
         let s1 =
           Ws.upsert_step_started_tx tx ~run_id ~step_key:"charge"
             ~step_kind:Ws.Step_run ~max_attempts:3 ~has_compensation:true ~now
         in
         Alcotest.(check int) "step 1 seq" 1 s1.sequence_no;
         let s1_done =
           Ws.complete_step_tx tx ~run_id ~step_key:"charge"
             ~output_json:{|"ch_123"|} ~now
         in
         Alcotest.(check string)
           "step 1 completed" "completed"
           (Ws.step_status_to_string s1_done.status);
         let s2 =
           Ws.upsert_step_started_tx tx ~run_id ~step_key:"provision"
             ~step_kind:Ws.Step_run ~max_attempts:2 ~has_compensation:true ~now
         in
         Alcotest.(check int) "step 2 seq" 2 s2.sequence_no;
         let s2_fail =
           Ws.fail_step_tx tx ~run_id ~step_key:"provision"
             ~error:"quota exceeded" ~terminal:true ~now
         in
         Alcotest.(check string)
           "step 2 failed" "failed"
           (Ws.step_status_to_string s2_fail.status);
         Ws.mark_run_terminal_tx tx ~run_id ~status:`Failed
           ~error:(Some "quota exceeded") ~now;
         Ok ()));

  (* 3. Retry keeps step 1 completed and resets step 2 *)
  Result.get_ok
    (Camavel_db.Tx.transaction pool (fun tx ->
         match Ws.reset_failed_for_retry_tx tx ~run_id ~now with
         | `Ready r ->
             Alcotest.(check string)
               "retry status running" "running"
               (Ws.run_status_to_string r.status);
             let steps = Ws.list_steps_tx tx ~run_id in
             Alcotest.(check int) "2 steps" 2 (List.length steps);
             let s1 = List.nth steps 0 in
             let s2 = List.nth steps 1 in
             Alcotest.(check string)
               "s1 still completed" "completed"
               (Ws.step_status_to_string s1.status);
             Alcotest.(check string)
               "s2 reset to running" "running"
               (Ws.step_status_to_string s2.status);
             Alcotest.(check int) "s2 attempts reset" 0 s2.attempts;
             Ok ()
         | _ -> Alcotest.fail "Expected `Ready"));

  (* 4. Events record + dedup + FIFO claim *)
  Result.get_ok
    (Camavel_db.Tx.transaction pool (fun tx ->
         let e1 =
           Ws.record_event_tx tx ~run_id ~event_name:"approval"
             ~idempotency_key:(Some "ev-1") ~payload_json:{|{"ok":true}|}
         in
         let e1_dup =
           Ws.record_event_tx tx ~run_id ~event_name:"approval"
             ~idempotency_key:(Some "ev-1") ~payload_json:{|{"ok":true}|}
         in
         (match (e1, e1_dup) with
         | `Recorded a, `Duplicate b ->
             Alcotest.(check int64) "event dedup matches id" a.id b.id
         | _ -> Alcotest.fail "Expected Recorded then Duplicate");
         let claimed =
           Ws.claim_next_event_tx tx ~run_id ~event_name:"approval"
             ~step_key:"wait_approval" ~now
         in
         Alcotest.(check bool) "claimed event" true (Option.is_some claimed);
         let none_left =
           Ws.claim_next_event_tx tx ~run_id ~event_name:"approval"
             ~step_key:"wait_approval" ~now
         in
         Alcotest.(check bool) "no second event" true (Option.is_none none_left);
         Ok ()));

  (* 5. Cancel with compensatable step transitions to compensating *)
  Result.get_ok
    (Camavel_db.Tx.transaction pool (fun tx ->
         match
           Ws.request_cancel_tx tx ~run_id ~reason:(Some "operator") ~now
         with
         | `Updated r ->
             Alcotest.(check string)
               "cancel -> compensating" "compensating"
               (Ws.run_status_to_string r.status);
             let s1_c =
               Ws.update_step_compensation_tx tx ~run_id ~step_key:"charge"
                 ~status:`Compensating ~error:None ~now
             in
             Alcotest.(check int)
               "comp attempts = 1" 1 s1_c.compensation_attempts;
             let s1_done =
               Ws.update_step_compensation_tx tx ~run_id ~step_key:"charge"
                 ~status:`Compensated ~error:None ~now
             in
             Alcotest.(check string)
               "step compensated" "compensated"
               (Ws.step_status_to_string s1_done.status);
             Ws.mark_run_terminal_tx tx ~run_id ~status:`Cancelled
               ~error:(Some "operator") ~now;
             Ok ()
         | _ -> Alcotest.fail "Expected `Updated"));

  let listed = Ws.list_runs pool ~status:Ws.Cancelled () in
  Alcotest.(check bool)
    "listed cancelled run" true
    (List.exists (fun (r : Ws.run_record) -> r.id = run_id) listed);
  let evs = Ws.list_events pool ~run_id () in
  Alcotest.(check int) "1 event listed" 1 (List.length evs)

let test_sqlite_migrations_drift_db_check_and_crud () =
  skip_unless_sqlite_returning ();
  let combined_dir = build_combined_migrations_dir () in
  let db_dir = mk_temp_dir "camavel_wf_sq" in
  let db_path = Filename.concat db_dir "workflow.sqlite3" in
  let uri = Uri.of_string ("sqlite3://" ^ db_path) in
  let mig_cfg =
    {
      Camavel_migrations.Runner.default_config with
      migrations_dir = combined_dir;
    }
  in
  Fun.protect
    ~finally:(fun () ->
      rm_rf combined_dir;
      rm_rf db_dir)
    (fun () ->
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let stdenv = (env :> Caqti_eio.stdenv) in
      (match
         Camavel_migrations.Runner.up ~sw ~env:stdenv ~database_url:uri
           ~config:mig_cfg
       with
      | Ok res ->
          Alcotest.(check bool)
            "applied 0010" true
            (List.exists
               (fun (m : Camavel_migrations.Runner.applied_item) ->
                 m.version = "0010")
               res.applied)
      | Error err ->
          Alcotest.fail
            ("SQLite migrate failed: "
            ^ Camavel_migrations.Runner.error_to_string err));
      (match
         Camavel_migrations.Drift.check ~sw ~env:stdenv ~database_url:uri
           ~check_parity:false ~config:mig_cfg ()
       with
      | Ok d -> Alcotest.(check bool) "sqlite zero drift" true d.matches
      | Error e ->
          Alcotest.fail
            ("SQLite drift check error: "
            ^ Camavel_migrations.Runner.error_to_string e));
      let clock = Eio.Stdenv.clock env in
      let config = Camavel_db.Pool.default_config uri in
      Camavel_db.Pool.with_pool ~sw ~clock
        ~stdenv:(env :> Eio_unix.Stdenv.base)
        ~config
        (fun pool -> run_crud_suite ~label:"sqlite" pool))

let test_postgres_migrations_drift_db_check_and_crud () =
  match pg_url_opt () with
  | None -> ()
  | Some base_url ->
      let combined_dir = build_combined_migrations_dir () in
      let db_dir = mk_temp_dir "camavel_wf_pgsq" in
      let sq_path = Filename.concat db_dir "parity.sqlite3" in
      let sq_uri = Uri.of_string ("sqlite3://" ^ sq_path) in
      let base_uri = Uri.of_string base_url in
      let admin_conninfo = Camavel_db.Pool.Admin.pg_conninfo_of_uri base_uri in
      let db_name =
        Printf.sprintf "camavel_wfs_store_%d_%d" (Unix.getpid ())
          (Random.int 1_000_000)
      in
      Result.get_ok
        (Camavel_db.Pool.Admin.pg_exec ~conninfo:admin_conninfo
           (Printf.sprintf "CREATE DATABASE %s" db_name));
      let db_url = Uri.with_path base_uri ("/" ^ db_name) |> Uri.to_string in
      let uri = Uri.of_string db_url in
      let mig_cfg =
        {
          Camavel_migrations.Runner.default_config with
          migrations_dir = combined_dir;
        }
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
               (Printf.sprintf "DROP DATABASE IF EXISTS %s" db_name));
          rm_rf combined_dir;
          rm_rf db_dir)
        (fun () ->
          Eio_main.run @@ fun env ->
          Eio.Switch.run @@ fun sw ->
          let stdenv = (env :> Caqti_eio.stdenv) in
          (match
             Camavel_migrations.Runner.up ~sw ~env:stdenv ~database_url:uri
               ~config:mig_cfg
           with
          | Ok res ->
              Alcotest.(check bool)
                "pg applied 0010" true
                (List.exists
                   (fun (m : Camavel_migrations.Runner.applied_item) ->
                     m.version = "0010")
                   res.applied)
          | Error err ->
              Alcotest.fail
                ("PG migrate failed: "
                ^ Camavel_migrations.Runner.error_to_string err));
          let sqlite_supported = Camavel_db.Pool.sqlite_version_supported () in
          let sqlite_url_opt =
            if sqlite_supported then (
              (match
                 Camavel_migrations.Runner.up ~sw ~env:stdenv
                   ~database_url:sq_uri ~config:mig_cfg
               with
              | Ok _ -> ()
              | Error err ->
                  Alcotest.fail
                    ("Parity SQLite migrate failed: "
                    ^ Camavel_migrations.Runner.error_to_string err));
              Some sq_uri)
            else (
              Printf.eprintf
                "SKIP: PostgreSQL workflow db:check omits SQLite coverage \
                 because linked SQLite %s is older than %s (RETURNING is \
                 required)\n\
                 %!"
                (Camavel_db.Pool.sqlite_version ())
                Camavel_db.Pool.sqlite_minimum_version;
              None)
          in
          (match
             Camavel_migrations.Drift.check ~sw ~env:stdenv ~database_url:uri
               ~config:mig_cfg ()
           with
          | Ok d ->
              if not d.matches then
                Alcotest.fail
                  ("PG drift/parity mismatch:\n"
                  ^ Yojson.Safe.pretty_to_string
                      (Camavel_migrations.Drift.report_data_to_yojson d));
              Alcotest.(check bool) "pg zero drift + parity" true d.matches
          | Error e ->
              Alcotest.fail
                ("PG drift check error: "
                ^ Camavel_migrations.Runner.error_to_string e));
          let saved = Camavel_db.Query_registry.all () in
          Fun.protect
            ~finally:(fun () ->
              Camavel_db.Query_registry.restore_for_test saved)
            (fun () ->
              Camavel_db.Query_registry.clear_for_test ();
              Ws.ensure_registered ();
              let entries = Camavel_db.Query_registry.all () in
              match
                Camavel_db.Db_check.run ~database_url:uri
                  ?sqlite_url:sqlite_url_opt ~entries ()
              with
              | Ok rep ->
                  if not rep.passed then
                    Alcotest.fail
                      ("Db_check PG+SQLite failed:\n"
                      ^ Yojson.Safe.pretty_to_string
                          (Camavel_db.Db_check.report_to_yojson rep));
                  Alcotest.(check int)
                    "pg+sqlite failed_count = 0" 0 rep.failed_count
              | Error msg -> Alcotest.fail ("Db_check PG+SQLite error: " ^ msg));
          let clock = Eio.Stdenv.clock env in
          let config = Camavel_db.Pool.default_config uri in
          Camavel_db.Pool.with_pool ~sw ~clock
            ~stdenv:(env :> Eio_unix.Stdenv.base)
            ~config
            (fun pool -> run_crud_suite ~label:"pg" pool))

let () =
  Random.self_init ();
  Alcotest.run "Camavel_db.Workflow_store"
    [
      ( "migration",
        [
          Alcotest.test_case "disk files match embedded SQL" `Quick
            test_migration_files_match_embedded;
          Alcotest.test_case "opt-in query registration" `Quick
            test_opt_in_query_registration;
        ] );
      ( "dual_dialect",
        [
          Alcotest.test_case "SQLite 3 migrations, drift, db:check, CRUD" `Quick
            test_sqlite_migrations_drift_db_check_and_crud;
          Alcotest.test_case "PostgreSQL 16 migrations, drift, db:check, CRUD"
            `Quick test_postgres_migrations_drift_db_check_and_crud;
        ] );
    ]
