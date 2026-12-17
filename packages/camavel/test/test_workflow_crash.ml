(* Real worker process SIGKILL crash-recovery test for Camavel.Workflow:
   kills worker 1 mid-step_2 after step_1 commits, then spawns worker 2 to
   reclaim the expired lease, replay step_1 without re-executing its side
   effect, and finish step_2 + step_3 cleanly across SQLite 3 and PG 16. *)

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
  let dir = mk_temp_dir "camavel_wfc_mig" in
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

let make_crash_workflow ~log_path ~stall_sentinel_opt =
  Wf.define ~name:"crash.replay" ~version:1 ~lease_s:0.4 ~input:Wf.Codec.string
    ~output:Wf.Codec.string
    ~run:(fun ctx inp ->
      let s1 =
        Wf.Step.run ctx ~name:"step_1" ~codec:Wf.Codec.string (fun () ->
            append_line log_path "step_1";
            Ok ("s1:" ^ inp))
      in
      let s2 =
        Wf.Step.run ctx ~name:"step_2" ~codec:Wf.Codec.string (fun () ->
            append_line log_path "step_2";
            (match stall_sentinel_opt with
            | Some sentinel ->
                append_line sentinel "ready_for_sigkill";
                (* Stall until parent sends SIGKILL *)
                Unix.sleep 30
            | None -> ());
            Ok (s1 ^ "+s2"))
      in
      let s3 =
        Wf.Step.run ctx ~name:"step_3" ~codec:Wf.Codec.string (fun () ->
            append_line log_path "step_3";
            Ok (s2 ^ "+s3"))
      in
      s3)
    ()

let run_worker_child ~db_url ~log_path ~stall_sentinel_opt =
  let uri = Uri.of_string db_url in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let config = Camavel_db.Pool.default_config uri in
  Camavel_db.Pool.with_pool ~sw ~clock
    ~stdenv:(env :> Eio_unix.Stdenv.base)
    ~config
    (fun pool ->
      let wf = make_crash_workflow ~log_path ~stall_sentinel_opt in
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

let run_crash_scenario ~db_url =
  let tmp = mk_temp_dir "camavel_wfc_run" in
  let log_path = Filename.concat tmp "side_effects.log" in
  let sentinel = Filename.concat tmp "entered_step_2.flag" in
  Fun.protect
    ~finally:(fun () -> rm_rf tmp)
    (fun () ->
      let uri = Uri.of_string db_url in
      let wf = make_crash_workflow ~log_path ~stall_sentinel_opt:None in
      let run_id =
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
                       (Wf.start tx wf ~idempotency_key:"crash-1" "order42")
                   with
                   | Wf.Started r | Wf.Already_started r -> Ok r.id)))
      in
      (* Spawn Worker 1 which commits step_1, enters step_2, writes sentinel, and stalls *)
      let exe = Sys.executable_name in
      let pid1 =
        Unix.create_process exe
          [| exe; "--child-worker"; db_url; log_path; sentinel |]
          Unix.stdin Unix.stdout Unix.stderr
      in
      wait_for_file ~timeout_s:10.0 sentinel;
      Unix.kill pid1 Sys.sigkill;
      let rec waitpid_eintr pid =
        try Unix.waitpid [] pid
        with Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_eintr pid
      in
      let _, status1 = waitpid_eintr pid1 in
      (match status1 with
      | Unix.WSIGNALED s when s = Sys.sigkill -> ()
      | _ -> Alcotest.fail "Expected child worker 1 to terminate via SIGKILL");
      (* Wait for short 0.4s lease to expire *)
      Unix.sleepf 0.65;
      (* Spawn Worker 2 without stall to reclaim lease and finish cleanly *)
      let pid2 =
        Unix.create_process exe
          [| exe; "--child-worker"; db_url; log_path; "NONE" |]
          Unix.stdin Unix.stdout Unix.stderr
      in
      let _, status2 = waitpid_eintr pid2 in
      (match status2 with
      | Unix.WEXITED 0 -> ()
      | _ -> Alcotest.fail "Expected child worker 2 to exit cleanly with 0");
      let lines = read_lines log_path in
      let count target =
        List.length (List.filter (String.equal target) lines)
      in
      Alcotest.(check int) "step_1 executed exactly once" 1 (count "step_1");
      Alcotest.(check int)
        "step_2 executed twice (killed + replayed)" 2 (count "step_2");
      Alcotest.(check int) "step_3 executed once" 1 (count "step_3");
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let clock = Eio.Stdenv.clock env in
      let config = Camavel_db.Pool.default_config uri in
      Camavel_db.Pool.with_pool ~sw ~clock
        ~stdenv:(env :> Eio_unix.Stdenv.base)
        ~config
        (fun pool ->
          let run = Option.get (Ws.find_run pool ~id:run_id) in
          Alcotest.(check string)
            "final status completed" "completed"
            (Ws.run_status_to_string run.status);
          Alcotest.(check (option string))
            "final output" (Some {|"s1:order42+s2+s3"|}) run.output_json))

let test_sqlite_crash () =
  skip_unless_sqlite_returning ();
  let combined = build_combined_migrations_dir () in
  let db_dir = mk_temp_dir "camavel_wfc_sq" in
  let db_url = "sqlite3://" ^ Filename.concat db_dir "crash.sqlite3" in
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
      run_crash_scenario ~db_url)

let test_postgres_crash () =
  match pg_url_opt () with
  | None -> ()
  | Some base_url ->
      let combined = build_combined_migrations_dir () in
      let base_uri = Uri.of_string base_url in
      let admin_conninfo = Camavel_db.Pool.Admin.pg_conninfo_of_uri base_uri in
      let db_name =
        Printf.sprintf "camavel_wfc_%d_%d" (Unix.getpid ())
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
          run_crash_scenario ~db_url)

let () =
  Random.self_init ();
  match Array.to_list Sys.argv with
  | _ :: "--child-worker" :: db_url :: log_path :: sentinel :: _ ->
      let stall_sentinel_opt =
        if String.equal sentinel "NONE" then None else Some sentinel
      in
      run_worker_child ~db_url ~log_path ~stall_sentinel_opt
  | _ ->
      Alcotest.run "Camavel.Workflow.Crash"
        [
          ( "sigkill_replay",
            [
              Alcotest.test_case "SQLite 3 SIGKILL step replay" `Quick
                test_sqlite_crash;
              Alcotest.test_case "PostgreSQL 16 SIGKILL step replay" `Quick
                test_postgres_crash;
            ] );
        ]
