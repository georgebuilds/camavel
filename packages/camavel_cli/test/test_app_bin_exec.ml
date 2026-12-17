(* MIT License. Verification of CAMAVEL_APP_BIN and container fallback
   resolution plus Unix.execve process-image replacement outside Dune/Git
   checkouts with minimal PATH=/usr/bin:/bin. *)

let skip_unless_sqlite_returning () =
  if not (Camavel_db.Pool.sqlite_version_supported ()) then (
    Printf.eprintf
      "SKIP: SQLite %s is older than %s (RETURNING is required)\n%!"
      (Camavel_db.Pool.sqlite_version ())
      Camavel_db.Pool.sqlite_minimum_version;
    Alcotest.skip ())

let find_existing candidates label =
  match List.find_opt Sys.file_exists candidates with
  | Some p -> Unix.realpath p
  | None -> failwith ("Could not locate " ^ label)

let find_camavel_bin () =
  find_existing
    [
      "_build/default/packages/camavel_cli/bin/main.exe";
      "../bin/main.exe";
      "../../camavel_cli/bin/main.exe";
    ]
    "camavel CLI binary"

let find_app_bin () =
  find_existing
    [
      "_build/default/starter/bin/main.exe";
      "../../../starter/bin/main.exe";
      "../../starter/bin/main.exe";
    ]
    "starter/bin/main.exe"

let find_migrations_dir () =
  find_existing
    [
      "starter/database/migrations";
      "../../../starter/database/migrations";
      "../../starter/database/migrations";
    ]
    "starter/database/migrations"

let copy_file ~src ~dst ~mode =
  let data = In_channel.with_open_bin src In_channel.input_all in
  let oc = open_out_bin dst in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc data);
  Unix.chmod dst mode

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun n -> rm_rf (Filename.concat path n)) (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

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

let rec waitpid_eintr pid =
  try Unix.waitpid [] pid
  with Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_eintr pid

let run_in_dir ~cwd ~env bin args =
  let prev_cwd = Sys.getcwd () in
  Sys.chdir cwd;
  Fun.protect
    ~finally:(fun () -> Sys.chdir prev_cwd)
    (fun () ->
      let out_r, out_w = Unix.pipe ~cloexec:true () in
      let err_r, err_w = Unix.pipe ~cloexec:true () in
      let argv = Array.of_list (bin :: args) in
      let pid = Unix.create_process_env bin argv env Unix.stdin out_w err_w in
      Unix.close out_w;
      Unix.close err_w;
      let out_s = read_all_fd out_r in
      let err_s = read_all_fd err_r in
      let _, status = waitpid_eintr pid in
      let code =
        match status with
        | Unix.WEXITED c -> c
        | Unix.WSIGNALED s -> 128 + s
        | Unix.WSTOPPED s -> 128 + s
      in
      (code, String.trim out_s, String.trim err_s))

let test_container_exec_without_dune_or_git () =
  skip_unless_sqlite_returning ();
  let camavel_src = find_camavel_bin () in
  let app_src = find_app_bin () in
  let mdir = find_migrations_dir () in
  let tmp =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_app_bin_exec_%d" (Unix.getpid ()))
  in
  rm_rf tmp;
  Unix.mkdir tmp 0o755;
  Unix.mkdir (Filename.concat tmp "bin") 0o755;
  Fun.protect
    ~finally:(fun () -> try rm_rf tmp with _ -> ())
    (fun () ->
      let isolated_cli = Filename.concat tmp "camavel" in
      let isolated_app = Filename.concat tmp "bin/main.exe" in
      copy_file ~src:camavel_src ~dst:isolated_cli ~mode:0o755;
      copy_file ~src:app_src ~dst:isolated_app ~mode:0o755;
      let db_path = Filename.concat tmp "worker.sqlite3" in
      let db_url = "sqlite3://" ^ db_path in
      let app_key =
        "base64:"
        ^ Base64.encode_string ~pad:true
            (String.init 32 (fun i -> Char.chr (((i * 53) + 17) land 0xff)))
      in
      let minimal_env =
        [|
          "PATH=/usr/bin:/bin";
          "OCAML_COLOR=never";
          "APP_ENV=test";
          "APP_KEY=" ^ app_key;
          "DATABASE_URL=" ^ db_url;
          "CAMAVEL_APP_BIN=" ^ isolated_app;
        |]
      in
      (* 1. route:list --json resolves CAMAVEL_APP_BIN without dune/opam/git *)
      let rc_r, out_r, err_r =
        run_in_dir ~cwd:tmp ~env:minimal_env isolated_cli
          [ "route:list"; "--json" ]
      in
      Alcotest.(check int) ("route:list exit 0: " ^ err_r) 0 rc_r;
      let j_r = Yojson.Safe.from_string out_r in
      let open Yojson.Safe.Util in
      Alcotest.(check int)
        "route:list schemaVersion=1" 1
        (member "schemaVersion" j_r |> to_int);
      Alcotest.(check bool)
        "route:list ok=true" true
        (member "ok" j_r |> to_bool);

      (* 2. Fallback ./bin/main.exe works even when CAMAVEL_APP_BIN is unset *)
      let fallback_env =
        [|
          "PATH=/usr/bin:/bin";
          "OCAML_COLOR=never";
          "APP_ENV=test";
          "APP_KEY=" ^ app_key;
          "DATABASE_URL=" ^ db_url;
        |]
      in
      let rc_fb, out_fb, err_fb =
        run_in_dir ~cwd:tmp ~env:fallback_env isolated_cli
          [ "route:list"; "--json" ]
      in
      Alcotest.(check int) ("fallback ./bin/main.exe exit 0: " ^ err_fb) 0 rc_fb;
      let j_fb = Yojson.Safe.from_string out_fb in
      Alcotest.(check bool) "fallback ok=true" true (member "ok" j_fb |> to_bool);

      (* 3. Migrate SQLite DB and run queue:work --once --json via Unix.execve *)
      let rc_m, _, err_m =
        run_in_dir ~cwd:tmp ~env:minimal_env isolated_cli
          [
            "migrate";
            "--database-url";
            db_url;
            "--migrations-dir";
            mdir;
            "--json";
          ]
      in
      Alcotest.(check int) ("migrate exit 0: " ^ err_m) 0 rc_m;

      let rc_q, out_q, err_q =
        run_in_dir ~cwd:tmp ~env:minimal_env isolated_cli
          [
            "queue:work";
            "--queue";
            "default";
            "--once";
            "--no-listen";
            "--json";
          ]
      in
      Alcotest.(check int) ("queue:work --once exit 0: " ^ err_q) 0 rc_q;
      let j_q = Yojson.Safe.from_string out_q in
      Alcotest.(check int)
        "queue:work schemaVersion=1" 1
        (member "schemaVersion" j_q |> to_int);
      Alcotest.(check bool)
        "queue:work ok=true" true
        (member "ok" j_q |> to_bool);
      Alcotest.(check string)
        "queue:work command" "queue:work"
        (member "command" j_q |> to_string);

      (* 4. Verify Unix.execve: ready-file PID equals spawned camavel PID and SIGTERM drains cleanly *)
      let ready_file = Filename.concat tmp "worker.ready" in
      let prev_cwd = Sys.getcwd () in
      Sys.chdir tmp;
      Fun.protect
        ~finally:(fun () -> Sys.chdir prev_cwd)
        (fun () ->
          let out_r, out_w = Unix.pipe ~cloexec:true () in
          let err_r, err_w = Unix.pipe ~cloexec:true () in
          let argv =
            [|
              isolated_cli;
              "queue:work";
              "--queue";
              "default";
              "--poll-interval-ms";
              "50";
              "--drain-timeout";
              "3";
              "--no-listen";
              "--ready-file";
              ready_file;
              "--json";
            |]
          in
          let pid =
            Unix.create_process_env isolated_cli argv minimal_env Unix.stdin
              out_w err_w
          in
          Unix.close out_w;
          Unix.close err_w;
          let deadline = Unix.gettimeofday () +. 5.0 in
          while
            (not (Sys.file_exists ready_file))
            && Unix.gettimeofday () < deadline
          do
            Unix.sleepf 0.01
          done;
          Alcotest.(check bool)
            "ready-file written" true
            (Sys.file_exists ready_file);
          let recorded_pid =
            In_channel.with_open_bin ready_file In_channel.input_all
            |> String.trim |> int_of_string
          in
          Alcotest.(check int)
            "Unix.execve replaced process image (same PID)" pid recorded_pid;
          Unix.kill pid Sys.sigterm;
          let out_s = read_all_fd out_r in
          let err_s = read_all_fd err_r in
          let _, status = waitpid_eintr pid in
          let rc =
            match status with
            | Unix.WEXITED c -> c
            | Unix.WSIGNALED s -> 128 + s
            | Unix.WSTOPPED s -> 128 + s
          in
          Alcotest.(check int)
            ("SIGTERM drain exit 0 (out=" ^ out_s ^ " err=" ^ err_s ^ ")")
            0 rc;
          let j_term = Yojson.Safe.from_string (String.trim out_s) in
          Alcotest.(check bool)
            "SIGTERM drain ok=true" true
            (member "ok" j_term |> to_bool);
          Alcotest.(check string)
            "stopReason shutdown_signal" "shutdown_signal"
            (member "data" j_term |> member "stopReason" |> to_string)))

let () =
  Alcotest.run "test_app_bin_exec"
    [
      ( "Container_app_bin_exec",
        [
          Alcotest.test_case
            "CAMAVEL_APP_BIN, ./bin/main.exe fallback, and Unix.execve PID \
             preservation outside Dune/Git"
            `Quick test_container_exec_without_dune_or_git;
        ] );
    ]
