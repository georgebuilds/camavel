(* Saga compensation & SIGKILL mid-compensation crash-recovery tests for
   Camavel.Workflow across SQLite 3 WAL and PostgreSQL 16. *)

module Wf = Camavel.Workflow
module Ws = Camavel_db.Workflow_store
module Jobs = Camavel_db.Jobs
module Worker = Camavel_db.Worker
module Tx = Camavel_db.Tx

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
  let dir = mk_temp_dir "camavel_wfs_mig" in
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

let append_line path line =
  let oc = open_out_gen [ Open_creat; Open_append; Open_wronly ] 0o644 path in
  Fun.protect
    ~finally:(fun () -> close_out oc)
    (fun () ->
      output_string oc (line ^ "\n");
      flush oc)

let read_lines path =
  if not (Sys.file_exists path) then []
  else
    In_channel.with_open_bin path In_channel.input_all
    |> String.split_on_char '\n'
    |> List.filter (fun s -> String.length (String.trim s) > 0)

let make_saga_workflow ~log_path ~stall_comp1_sentinel =
  Wf.define ~name:"saga.order" ~version:1 ~lease_s:0.4 ~input:Wf.Codec.string
    ~output:Wf.Codec.string
    ~run:(fun ctx mode ->
      let _s1 =
        Wf.Step.run ctx ~name:"step_1" ~codec:Wf.Codec.string
          ~compensate:(fun v ->
            (match stall_comp1_sentinel with
            | Some sentinel ->
                append_line sentinel "ready_for_sigkill_in_comp1";
                Unix.sleep 30
            | None -> ());
            append_line log_path ("step_1:" ^ v);
            Ok ())
          (fun () -> Ok "charge_1")
      in
      let _s2 =
        Wf.Step.run ctx ~name:"step_2" ~codec:Wf.Codec.string
          ~compensate:(fun v ->
            append_line log_path ("step_2:" ^ v);
            Ok ())
          (fun () -> Ok "reserve_2")
      in
      match mode with
      | "fail_step_3" ->
          Wf.Step.run ctx ~name:"step_3" ~codec:Wf.Codec.string
            ~retry:Wf.Retry.once (fun () -> Error "shipping_unavailable")
      | "park_for_cancel" -> (
          match
            Wf.Step.wait_event ctx ~name:"wait_go" ~event_name:"go"
              ~codec:Wf.Codec.string ~timeout_s:60.0 ()
          with
          | Ok v -> v
          | Error `Timed_out -> "timed_out")
      | _ -> "ok")
    ()

let run_worker_child ~db_url ~log_path ~stall_comp1_sentinel =
  let uri = Uri.of_string db_url in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let config = Camavel_db.Pool.default_config uri in
  Camavel_db.Pool.with_pool ~sw ~clock
    ~stdenv:(env :> Eio_unix.Stdenv.base)
    ~config
    (fun pool ->
      let wf = make_saga_workflow ~log_path ~stall_comp1_sentinel in
      let wf_reg = Wf.Registry.create () in
      Wf.Registry.register wf_reg wf;
      let jobs_reg = Jobs.Registry.create () in
      Wf.Registry.register_on_jobs_registry ~jobs_registry:jobs_reg
        ~workflow_registry:wf_reg ~clock ();
      let cfg =
        Worker.default_config ~queues:[ "default" ] ~concurrency:1 ~once:true
          ~poll_interval_s:0.05 ~default_lease_s:0.4 ~drain_timeout_s:1.0
          ~enable_pg_listen:false
          (Camavel_db.Pool.dialect pool)
      in
      ignore (Worker.run ~sw ~clock ~pool ~registry:jobs_reg ~config:cfg ()))

let wait_for_file ~timeout_s path =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec loop () =
    if Sys.file_exists path then ()
    else if Unix.gettimeofday () >= deadline then
      Alcotest.fail ("Timed out waiting for sentinel file: " ^ path)
    else (
      Unix.sleepf 0.02;
      loop ())
  in
  loop ()

let run_saga_scenarios ~db_url =
  let tmp = mk_temp_dir "camavel_wfs_run" in
  Fun.protect
    ~finally:(fun () -> rm_rf tmp)
    (fun () ->
      let uri = Uri.of_string db_url in
      let exe = Sys.executable_name in

      (* Scenario 1: Terminal step failure + SIGKILL mid-compensation after step_2 compensated *)
      let log1 = Filename.concat tmp "comp_crash.log" in
      let sentinel1 = Filename.concat tmp "comp1.flag" in
      let wf_plain =
        make_saga_workflow ~log_path:log1 ~stall_comp1_sentinel:None
      in
      let run_id_1 =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let clock = Eio.Stdenv.clock env in
        let config = Camavel_db.Pool.default_config uri in
        Camavel_db.Pool.with_pool ~sw ~clock
          ~stdenv:(env :> Eio_unix.Stdenv.base)
          ~config
          (fun pool ->
            Result.get_ok
              (Tx.transaction pool (fun tx ->
                   match
                     Result.get_ok
                       (Wf.start tx wf_plain ~idempotency_key:"saga-crash-1"
                          "fail_step_3")
                   with
                   | Wf.Started r | Wf.Already_started r -> Ok r.id)))
      in
      let pid1 =
        Unix.create_process exe
          [| exe; "--child-saga"; db_url; log1; sentinel1 |]
          Unix.stdin Unix.stdout Unix.stderr
      in
      wait_for_file ~timeout_s:10.0 sentinel1;
      Unix.kill pid1 Sys.sigkill;
      let rec waitpid_eintr pid =
        try Unix.waitpid [] pid
        with Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_eintr pid
      in
      let _, status1 = waitpid_eintr pid1 in
      (match status1 with
      | Unix.WSIGNALED s when s = Sys.sigkill -> ()
      | _ -> Alcotest.fail "Expected worker 1 killed by SIGKILL");
      Unix.sleepf 0.65;
      let pid2 =
        Unix.create_process exe
          [| exe; "--child-saga"; db_url; log1; "NONE" |]
          Unix.stdin Unix.stdout Unix.stderr
      in
      let _, status2 = waitpid_eintr pid2 in
      (match status2 with
      | Unix.WEXITED 0 -> ()
      | _ -> Alcotest.fail "Expected worker 2 to exit 0");
      let comp_lines = read_lines log1 in
      Alcotest.(check (list string))
        "strict reverse compensation order without duplicating step_2"
        [ "step_2:reserve_2"; "step_1:charge_1" ]
        comp_lines;
      ( Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let clock = Eio.Stdenv.clock env in
        let config = Camavel_db.Pool.default_config uri in
        Camavel_db.Pool.with_pool ~sw ~clock
          ~stdenv:(env :> Eio_unix.Stdenv.base)
          ~config
          (fun pool ->
            let run = Option.get (Ws.find_run pool ~id:run_id_1) in
            Alcotest.(check string)
              "status compensated" "compensated"
              (Ws.run_status_to_string run.status);
            let steps = Ws.list_steps pool ~run_id:run_id_1 in
            let s1 =
              List.find
                (fun (s : Ws.step_record) -> s.step_key = "step_1")
                steps
            in
            let s2 =
              List.find
                (fun (s : Ws.step_record) -> s.step_key = "step_2")
                steps
            in
            Alcotest.(check string)
              "s1 compensated" "compensated"
              (Ws.step_status_to_string s1.status);
            Alcotest.(check string)
              "s2 compensated" "compensated"
              (Ws.step_status_to_string s2.status)) );

      (* Scenario 2: Explicit Workflow.cancel while parked -> reverse compensation -> Cancelled *)
      let log2 = Filename.concat tmp "comp_cancel.log" in
      let wf_cancel =
        make_saga_workflow ~log_path:log2 ~stall_comp1_sentinel:None
      in
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let clock = Eio.Stdenv.clock env in
      let config = Camavel_db.Pool.default_config uri in
      Camavel_db.Pool.with_pool ~sw ~clock
        ~stdenv:(env :> Eio_unix.Stdenv.base)
        ~config
        (fun pool ->
          let wf_reg = Wf.Registry.create () in
          Wf.Registry.register wf_reg wf_cancel;
          let jobs_reg = Jobs.Registry.create () in
          Wf.Registry.register_on_jobs_registry ~jobs_registry:jobs_reg
            ~workflow_registry:wf_reg ~clock ();
          let run_id_2 =
            Result.get_ok
              (Tx.transaction pool (fun tx ->
                   match
                     Result.get_ok
                       (Wf.start tx wf_cancel ~idempotency_key:"saga-cancel-2"
                          "park_for_cancel")
                   with
                   | Wf.Started r | Wf.Already_started r -> Ok r.id))
          in
          let cfg =
            Worker.default_config ~queues:[ "default" ] ~concurrency:1
              ~once:true ~poll_interval_s:0.05 ~default_lease_s:5.0
              ~drain_timeout_s:1.0 ~enable_pg_listen:false
              (Camavel_db.Pool.dialect pool)
          in
          (* Tick 1: completes step_1 & step_2, parks at wait_go *)
          ignore (Worker.run ~sw ~clock ~pool ~registry:jobs_reg ~config:cfg ());
          let parked = Option.get (Ws.find_run pool ~id:run_id_2) in
          Alcotest.(check string)
            "parked waiting_event" "waiting_event"
            (Ws.run_status_to_string parked.status);
          (* Cancel workflow *)
          let cancelled =
            Result.get_ok
              (Tx.transaction pool (fun tx ->
                   Ok
                     (Result.get_ok
                        (Wf.cancel tx ~run_id:run_id_2
                           ~reason:"customer_cancelled" ()))))
          in
          Alcotest.(check string)
            "transitioned to compensating" "compensating"
            (Ws.run_status_to_string cancelled.status);
          (* Tick 2: executes reverse compensations and transitions to cancelled *)
          ignore (Worker.run ~sw ~clock ~pool ~registry:jobs_reg ~config:cfg ());
          let done_run = Option.get (Ws.find_run pool ~id:run_id_2) in
          Alcotest.(check string)
            "terminal cancelled" "cancelled"
            (Ws.run_status_to_string done_run.status);
          Alcotest.(check (list string))
            "cancel reverse rollback order"
            [ "step_2:reserve_2"; "step_1:charge_1" ]
            (read_lines log2);

          (* Scenario 3: cancel requested while a resumed Sleeping run is
             finishing after its last step must trigger compensation and end
             cancelled rather than overwriting with completed. *)
          let log3 = Filename.concat tmp "comp3.log" in
          let sleep_wf =
            Wf.define ~name:"saga_sleep_cancel" ~version:1 ~input:Wf.Codec.unit
              ~output:Wf.Codec.string
              ~run:(fun ctx () ->
                let r1 =
                  Wf.Step.run ctx ~name:"step_1" ~codec:Wf.Codec.string
                    ~compensate:(fun v ->
                      append_line log3 ("step_1:" ^ v);
                      Ok ())
                    (fun () -> Ok "charge_sleep")
                in
                Wf.Step.sleep ctx ~name:"nap" ~duration_s:0.01;
                (* Simulate concurrent cancel arriving after wake before return *)
                ignore
                  (Result.get_ok
                     (Tx.transaction (Wf.Context.pool ctx) (fun tx ->
                          Ok
                            (Result.get_ok
                               (Wf.cancel tx ~run_id:(Wf.Context.run_id ctx)
                                  ~reason:"late_cancel" ())))));
                r1)
              ()
          in
          Wf.Registry.register wf_reg sleep_wf;
          let run_id_3 =
            Result.get_ok
              (Tx.transaction pool (fun tx ->
                   match
                     Result.get_ok
                       (Wf.start tx sleep_wf
                          ~idempotency_key:"saga-sleep-cancel-3" ())
                   with
                   | Wf.Started r | Wf.Already_started r -> Ok r.id))
          in
          ignore (Worker.run ~sw ~clock ~pool ~registry:jobs_reg ~config:cfg ());
          let sleeping = Option.get (Ws.find_run pool ~id:run_id_3) in
          Alcotest.(check string)
            "parked sleeping" "sleeping"
            (Ws.run_status_to_string sleeping.status);
          Eio.Time.sleep clock 0.03;
          ignore (Worker.run ~sw ~clock ~pool ~registry:jobs_reg ~config:cfg ());
          let done_sleep = Option.get (Ws.find_run pool ~id:run_id_3) in
          Alcotest.(check string)
            "resumed sleep run honours late cancel" "cancelled"
            (Ws.run_status_to_string done_sleep.status);
          Alcotest.(check (list string))
            "resumed sleep cancel ran compensator" [ "step_1:charge_sleep" ]
            (read_lines log3)))

let test_sqlite_saga () =
  skip_unless_sqlite_returning ();
  let combined = build_combined_migrations_dir () in
  let db_dir = mk_temp_dir "camavel_wfs_sq" in
  let db_url = "sqlite3://" ^ Filename.concat db_dir "saga.sqlite3" in
  let uri = Uri.of_string db_url in
  let mig_cfg =
    { Camavel_migrations.Runner.default_config with migrations_dir = combined }
  in
  Fun.protect
    ~finally:(fun () ->
      rm_rf combined;
      rm_rf db_dir)
    (fun () ->
      ( Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let stdenv = (env :> Caqti_eio.stdenv) in
        ignore
          (Result.get_ok
             (Camavel_migrations.Runner.up ~sw ~env:stdenv ~database_url:uri
                ~config:mig_cfg)) );
      run_saga_scenarios ~db_url)

let test_postgres_saga () =
  match pg_url_opt () with
  | None -> ()
  | Some base_url ->
      let combined = build_combined_migrations_dir () in
      let base_uri = Uri.of_string base_url in
      let admin_conninfo = Camavel_db.Pool.Admin.pg_conninfo_of_uri base_uri in
      let db_name =
        Printf.sprintf "camavel_wfs_%d_%d" (Unix.getpid ())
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
          migrations_dir = combined;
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
          rm_rf combined)
        (fun () ->
          ( Eio_main.run @@ fun env ->
            Eio.Switch.run @@ fun sw ->
            let stdenv = (env :> Caqti_eio.stdenv) in
            ignore
              (Result.get_ok
                 (Camavel_migrations.Runner.up ~sw ~env:stdenv ~database_url:uri
                    ~config:mig_cfg)) );
          run_saga_scenarios ~db_url)

let () =
  Random.self_init ();
  match Array.to_list Sys.argv with
  | _ :: "--child-saga" :: db_url :: log_path :: sentinel :: _ ->
      let stall_comp1_sentinel =
        if String.equal sentinel "NONE" then None else Some sentinel
      in
      run_worker_child ~db_url ~log_path ~stall_comp1_sentinel
  | _ ->
      Alcotest.run "Camavel.Workflow.Saga"
        [
          ( "saga_compensation",
            [
              Alcotest.test_case
                "SQLite 3 reverse compensation + SIGKILL + cancel" `Quick
                test_sqlite_saga;
              Alcotest.test_case
                "PostgreSQL 16 reverse compensation + SIGKILL + cancel" `Quick
                test_postgres_saga;
            ] );
        ]
