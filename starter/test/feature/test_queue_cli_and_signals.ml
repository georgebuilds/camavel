(* End-to-end feature tests for SIGKILL mid-lease recovery, SIGTERM graceful
   draining and drain-timeout lease release, camavel queue:{work,failed,retry}
   CLI commands, and starter default + mail queues across SQLite 3 and
   PostgreSQL 16. *)

let migrations_dir () =
  let candidates =
    [
      "../../database/migrations";
      "starter/database/migrations";
      "database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate starter database/migrations"

let find_in_path exe =
  let path_env = Option.value (Sys.getenv_opt "PATH") ~default:"" in
  let dirs = String.split_on_char ':' path_env in
  List.find_map
    (fun dir ->
      if dir = "" then None
      else
        let candidate = Filename.concat dir exe in
        if Sys.file_exists candidate then Some candidate else None)
    dirs

let resolve_existing ~label candidates =
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None ->
      failwith
        (Printf.sprintf "Could not locate %s (tried: %s)" label
           (String.concat ", " candidates))

let camavel_bin () =
  match Sys.getenv_opt "CAMAVEL_BIN" with
  | Some p when String.length (String.trim p) > 0 -> String.trim p
  | _ -> (
      let local =
        [
          "../../../packages/camavel_cli/bin/main.exe";
          "_build/default/packages/camavel_cli/bin/main.exe";
        ]
      in
      match List.find_opt Sys.file_exists local with
      | Some p -> p
      | None -> (
          match find_in_path "camavel" with
          | Some p -> p
          | None -> failwith "Could not locate camavel CLI binary"))

let starter_app_bin () =
  resolve_existing ~label:"starter app binary"
    [
      "../../bin/main.exe";
      "starter/bin/main.exe";
      "_build/default/starter/bin/main.exe";
      "_build/default/bin/main.exe";
    ]

let helper_worker_bin () =
  resolve_existing ~label:"worker_signal_helper.exe"
    [
      "./worker_signal_helper.exe";
      "starter/test/feature/worker_signal_helper.exe";
      "_build/default/starter/test/feature/worker_signal_helper.exe";
      "_build/default/test/feature/worker_signal_helper.exe";
    ]

let test_app_key =
  "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"

let build_child_env ?mail_capture_dir () =
  let overrides =
    [
      ("APP_ENV", "development");
      ("APP_NAME", "camavel-test");
      ("APP_URL", "http://127.0.0.1:8000");
      ("APP_KEY", test_app_key);
      ("CAMAVEL_DOTENV_PATH", "/nonexistent/.env.test");
    ]
    @
    match mail_capture_dir with
    | None -> []
    | Some d -> [ ("MAIL_CAPTURE_DIR", d) ]
  in
  let override_keys = List.map fst overrides in
  let base =
    Unix.environment () |> Array.to_list
    |> List.filter (fun kv ->
        match String.index_opt kv '=' with
        | None -> true
        | Some i ->
            let k = String.sub kv 0 i in
            (not (List.mem k override_keys))
            && not (String.equal k "DATABASE_URL"))
  in
  let extra = List.map (fun (k, v) -> k ^ "=" ^ v) overrides in
  Array.of_list (base @ extra)

let read_all_fd fd =
  let buf = Buffer.create 512 in
  let tmp = Bytes.create 4096 in
  let rec loop () =
    match Unix.read fd tmp 0 (Bytes.length tmp) with
    | 0 -> ()
    | n ->
        Buffer.add_subbytes buf tmp 0 n;
        loop ()
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
  in
  loop ();
  Buffer.contents buf

let rec waitpid_eintr pid =
  try Unix.waitpid [] pid
  with Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_eintr pid

let run_cmd ?mail_capture_dir prog args =
  let argv = Array.of_list (prog :: args) in
  let env = build_child_env ?mail_capture_dir () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let err_r, err_w = Unix.pipe ~cloexec:true () in
  let pid = Unix.create_process_env prog argv env Unix.stdin out_w err_w in
  Unix.close out_w;
  Unix.close err_w;
  let out_s = read_all_fd out_r in
  let err_s = read_all_fd err_r in
  Unix.close out_r;
  Unix.close err_r;
  let _, status = waitpid_eintr pid in
  let rc =
    match status with
    | Unix.WEXITED c -> c
    | Unix.WSIGNALED s -> 128 + s
    | Unix.WSTOPPED s -> 128 + s
  in
  (rc, out_s, err_s)

let spawn_cmd ?mail_capture_dir prog args =
  let argv = Array.of_list (prog :: args) in
  let env = build_child_env ?mail_capture_dir () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let err_r, err_w = Unix.pipe ~cloexec:true () in
  let pid = Unix.create_process_env prog argv env Unix.stdin out_w err_w in
  Unix.close out_w;
  Unix.close err_w;
  (pid, out_r, err_r)

let wait_for_file ~timeout_s path =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec loop () =
    if Sys.file_exists path then true
    else if Unix.gettimeofday () >= deadline then false
    else (
      Unix.sleepf 0.02;
      loop ())
  in
  loop ()

let tmp_seq = Atomic.make 0

let fresh_tmp_dir prefix =
  let n = Atomic.fetch_and_add tmp_seq 1 + 1 in
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s_%d_%d" prefix (Unix.getpid ()) n)
  in
  Unix.mkdir dir 0o755;
  dir

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun n -> rm_rf (Filename.concat path n)) (Sys.readdir path);
      try Unix.rmdir path with _ -> ())
    else try Unix.unlink path with _ -> ()

let count_jobs_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64)
    ~oneshot:true "SELECT COUNT(*) FROM jobs"

let count_failed_jobs_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64)
    ~oneshot:true "SELECT COUNT(*) FROM failed_jobs"

let job_state_req =
  Caqti_request.Infix.(
    Caqti_type.int64 ->? Caqti_type.(t3 int32 (option string) (option string)))
    ~oneshot:true
    "SELECT attempts, leased_by, CAST(leased_until AS TEXT) FROM jobs WHERE id \
     = ?"

let insert_slow_job pool ~marker_file ~done_file ~sleep_s
    ~skip_sleep_if_marker_exists ~max_attempts =
  let payload_json =
    Yojson.Safe.to_string
      (`Assoc
         [
           ("marker_file", `String marker_file);
           ("done_file", `String done_file);
           ("sleep_s", `Float sleep_s);
           ("skip_sleep_if_marker_exists", `Bool skip_sleep_if_marker_exists);
         ])
  in
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres ->
        Caqti_request.Infix.(Caqti_type.(t2 string int32) ->! Caqti_type.int64)
          ~oneshot:true
          "INSERT INTO jobs (queue, job_name, payload_version, payload, \
           max_attempts) VALUES ('default', 'test.slow_signal_job', 1, \
           ?::jsonb, ?) RETURNING id"
    | Camavel_db.Dialect.Sqlite ->
        Caqti_request.Infix.(Caqti_type.(t2 string int32) ->! Caqti_type.int64)
          ~oneshot:true
          "INSERT INTO jobs (queue, job_name, payload_version, payload, \
           max_attempts) VALUES ('default', 'test.slow_signal_job', 1, ?, ?) \
           RETURNING id"
  in
  Result.get_ok
    (Camavel_db.Tx.transaction pool (fun tx ->
         let id =
           Camavel_db.Query.find ~name:"test.ins_slow" tx req
             (payload_json, Int32.of_int max_attempts)
         in
         Camavel_db.Query.notify tx ~channel:"camavel_jobs" ~payload:"default";
         Ok id))

let insert_fast_job pool tag =
  let payload_json = Yojson.Safe.to_string (`Assoc [ ("v", `String tag) ]) in
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres ->
        Caqti_request.Infix.(Caqti_type.string ->! Caqti_type.int64)
          ~oneshot:true
          "INSERT INTO jobs (queue, job_name, payload_version, payload, \
           max_attempts) VALUES ('default', 'test.fast_signal_job', 1, \
           ?::jsonb, 2) RETURNING id"
    | Camavel_db.Dialect.Sqlite ->
        Caqti_request.Infix.(Caqti_type.string ->! Caqti_type.int64)
          ~oneshot:true
          "INSERT INTO jobs (queue, job_name, payload_version, payload, \
           max_attempts) VALUES ('default', 'test.fast_signal_job', 1, ?, 2) \
           RETURNING id"
  in
  Result.get_ok
    (Camavel_db.Tx.transaction pool (fun tx ->
         let id =
           Camavel_db.Query.find ~name:"test.ins_fast" tx req payload_json
         in
         Camavel_db.Query.notify tx ~channel:"camavel_jobs" ~payload:"default";
         Ok id))

(* -------------------------------------------------------------------------- *)
(* Sigkill_mid_lease_recovery_dual_db                                         *)
(* -------------------------------------------------------------------------- *)

let run_sigkill_recovery _dialect pool uri =
  let db_url = Uri.to_string uri in
  let tmp = fresh_tmp_dir "camavel_sigkill" in
  Fun.protect
    ~finally:(fun () -> rm_rf tmp)
    (fun () ->
      let marker_file = Filename.concat tmp "started.marker" in
      let done_file = Filename.concat tmp "completed.marker" in
      let job_id =
        insert_slow_job pool ~marker_file ~done_file ~sleep_s:10.0
          ~skip_sleep_if_marker_exists:true ~max_attempts:2
      in
      let pid, out_r, err_r =
        spawn_cmd (helper_worker_bin ())
          [
            "--camavel-queue-work";
            "--database-url";
            db_url;
            "--queues";
            "default";
            "--concurrency";
            "1";
            "--lease-s";
            "0.8";
            "--poll-interval-ms";
            "40";
            "--no-listen";
            "--worker-id";
            "victim-worker";
            "--json";
          ]
      in
      let started = wait_for_file ~timeout_s:5.0 marker_file in
      Alcotest.(check bool) "victim worker entered handler" true started;
      Unix.kill pid Sys.sigkill;
      let _, status = waitpid_eintr pid in
      Unix.close out_r;
      Unix.close err_r;
      Alcotest.(check bool)
        "victim terminated by SIGKILL" true
        (status = Unix.WSIGNALED Sys.sigkill);
      (* Row must still be in jobs with attempts=1 and its unique victim-worker lease *)
      (match
         Camavel_db.Query.On_pool.find_opt ~name:"test.post_kill_state" pool
           job_state_req job_id
       with
      | None -> Alcotest.fail "Expected job row to persist after SIGKILL"
      | Some (attempts, leased_by, leased_until) ->
          Alcotest.(check int)
            "attempts = 1 after SIGKILL" 1 (Int32.to_int attempts);
          Alcotest.(check bool)
            "unique victim-worker claim" true
            (Option.fold ~none:false
               ~some:(fun owner ->
                 String.starts_with ~prefix:"victim-worker:" owner
                 && String.length owner = String.length "victim-worker:" + 32)
               leased_by);
          Alcotest.(check bool)
            "leased_until IS NOT NULL" true
            (Option.is_some leased_until));
      (* Wait for 0.8s lease to expire, then run a healthy worker to reclaim and complete *)
      Unix.sleepf 0.95;
      let rc, out_s, err_s =
        run_cmd (helper_worker_bin ())
          [
            "--camavel-queue-work";
            "--database-url";
            db_url;
            "--queues";
            "default";
            "--concurrency";
            "1";
            "--once";
            "--worker-id";
            "reclaimer-worker";
            "--json";
          ]
      in
      Alcotest.(check int) ("reclaimer exited 0 (" ^ err_s ^ ")") 0 rc;
      let json = Yojson.Safe.from_string (String.trim out_s) in
      let open Yojson.Safe.Util in
      Alcotest.(check bool) "ok = true" true (member "ok" json |> to_bool);
      Alcotest.(check int)
        "reclaimer succeeded = 1" 1
        (member "data" json |> member "succeeded" |> to_int);
      Alcotest.(check bool)
        "done_file written on attempt 2" true
        (Sys.file_exists done_file);
      Alcotest.(check int64)
        "0 rows left in jobs" 0L
        (Camavel_db.Query.On_pool.find ~name:"test.post_reclaim_jobs" pool
           count_jobs_req ());
      Alcotest.(check int64)
        "0 rows in failed_jobs" 0L
        (Camavel_db.Query.On_pool.find ~name:"test.post_reclaim_failed" pool
           count_failed_jobs_req ()))

(* -------------------------------------------------------------------------- *)
(* Sigterm_drain_and_timeout_dual_db                                          *)
(* -------------------------------------------------------------------------- *)

let run_sigterm_drain_and_timeout _dialect pool uri =
  let db_url = Uri.to_string uri in
  let tmp = fresh_tmp_dir "camavel_sigterm" in
  Fun.protect
    ~finally:(fun () -> rm_rf tmp)
    (fun () ->
      (* Part A: Clean SIGTERM drain finishes in-flight handler and halts new claims *)
      let marker_a = Filename.concat tmp "drain_a.started" in
      let done_a = Filename.concat tmp "drain_a.done" in
      ignore
        (insert_slow_job pool ~marker_file:marker_a ~done_file:done_a
           ~sleep_s:0.45 ~skip_sleep_if_marker_exists:false ~max_attempts:2);
      for i = 1 to 4 do
        ignore (insert_fast_job pool (Printf.sprintf "queued-%d" i))
      done;
      let pid_a, out_ra, err_ra =
        spawn_cmd (camavel_bin ())
          [
            "queue:work";
            "--app-bin";
            helper_worker_bin ();
            "--database-url";
            db_url;
            "--queues";
            "default";
            "--concurrency";
            "1";
            "--drain-timeout-s";
            "3.0";
            "--poll-interval-ms";
            "40";
            "--no-listen";
            "--json";
          ]
      in
      let started_a = wait_for_file ~timeout_s:5.0 marker_a in
      Alcotest.(check bool) "handler A started" true started_a;
      Unix.kill pid_a Sys.sigterm;
      let out_sa = read_all_fd out_ra in
      let err_sa = read_all_fd err_ra in
      Unix.close out_ra;
      Unix.close err_ra;
      let _, status_a = waitpid_eintr pid_a in
      let rc_a =
        match status_a with
        | Unix.WEXITED c -> c
        | Unix.WSIGNALED s -> 128 + s
        | Unix.WSTOPPED s -> 128 + s
      in
      Alcotest.(check int)
        ("clean SIGTERM drain exit 0 (" ^ err_sa ^ ")")
        0 rc_a;
      let ja = Yojson.Safe.from_string (String.trim out_sa) in
      let open Yojson.Safe.Util in
      Alcotest.(check int)
        "schemaVersion = 1" 1
        (member "schemaVersion" ja |> to_int);
      Alcotest.(check bool) "ok = true" true (member "ok" ja |> to_bool);
      Alcotest.(check string)
        "command = queue:work" "queue:work"
        (member "command" ja |> to_string);
      let da = member "data" ja in
      Alcotest.(check string)
        "stopReason = shutdown_signal" "shutdown_signal"
        (member "stopReason" da |> to_string);
      Alcotest.(check bool)
        "drainedCleanly = true" true
        (member "drainedCleanly" da |> to_bool);
      Alcotest.(check int) "claimed = 1" 1 (member "claimed" da |> to_int);
      Alcotest.(check int) "succeeded = 1" 1 (member "succeeded" da |> to_int);
      Alcotest.(check bool) "done_a written" true (Sys.file_exists done_a);
      Alcotest.(check int64)
        "4 remaining jobs were not claimed" 4L
        (Camavel_db.Query.On_pool.find ~name:"test.drain_remaining" pool
           count_jobs_req ());

      (* Clear remaining fast jobs before Part B *)
      let clear_req =
        Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
          ~oneshot:true "DELETE FROM jobs"
      in
      Camavel_db.Query.On_pool.exec ~name:"test.clear_jobs" pool clear_req ();

      (* Part B: Slow handler exceeding --drain-timeout-s is cancelled and lease released with attempts=0 *)
      let marker_b = Filename.concat tmp "drain_b.started" in
      let done_b = Filename.concat tmp "drain_b.done" in
      let slow_id =
        insert_slow_job pool ~marker_file:marker_b ~done_file:done_b
          ~sleep_s:8.0 ~skip_sleep_if_marker_exists:false ~max_attempts:2
      in
      let pid_b, out_rb, err_rb =
        spawn_cmd (camavel_bin ())
          [
            "queue:work";
            "--app-bin";
            helper_worker_bin ();
            "--database-url";
            db_url;
            "--queues";
            "default";
            "--concurrency";
            "1";
            "--drain-timeout-s";
            "0.35";
            "--poll-interval-ms";
            "40";
            "--no-listen";
            "--json";
          ]
      in
      let started_b = wait_for_file ~timeout_s:5.0 marker_b in
      Alcotest.(check bool) "handler B started" true started_b;
      let t0 = Unix.gettimeofday () in
      Unix.kill pid_b Sys.sigterm;
      let out_sb = read_all_fd out_rb in
      let err_sb = read_all_fd err_rb in
      Unix.close out_rb;
      Unix.close err_rb;
      let _, status_b = waitpid_eintr pid_b in
      let elapsed = Unix.gettimeofday () -. t0 in
      let rc_b =
        match status_b with
        | Unix.WEXITED c -> c
        | Unix.WSIGNALED s -> 128 + s
        | Unix.WSTOPPED s -> 128 + s
      in
      Alcotest.(check int) ("drain-timeout exit 0 (" ^ err_sb ^ ")") 0 rc_b;
      Alcotest.(check bool)
        (Printf.sprintf "exited near drain timeout (%.2fs < 3.0s)" elapsed)
        true (elapsed < 3.0);
      let jb = Yojson.Safe.from_string (String.trim out_sb) in
      let db = member "data" jb in
      Alcotest.(check bool)
        "drainedCleanly = false" false
        (member "drainedCleanly" db |> to_bool);
      Alcotest.(check int)
        "releasedOnShutdown = 1" 1
        (member "releasedOnShutdown" db |> to_int);
      Alcotest.(check bool) "done_b not written" false (Sys.file_exists done_b);
      match
        Camavel_db.Query.On_pool.find_opt ~name:"test.released_state" pool
          job_state_req slow_id
      with
      | None -> Alcotest.fail "Released job row missing"
      | Some (attempts, leased_by, leased_until) ->
          Alcotest.(check int)
            "attempts decremented to 0" 0 (Int32.to_int attempts);
          Alcotest.(check (option string)) "leased_by cleared" None leased_by;
          Alcotest.(check (option string))
            "leased_until cleared" None leased_until)

(* -------------------------------------------------------------------------- *)
(* Cli_queue_commands_dual_db                                                 *)
(* -------------------------------------------------------------------------- *)

let run_cli_queue_commands dialect pool uri =
  let db_url = Uri.to_string uri in
  let insert_failed_row ~orig_id ~queue ~job_name ~payload_json ~last_error =
    let req =
      match dialect with
      | Camavel_db.Dialect.Postgres ->
          Caqti_request.Infix.(
            Caqti_type.(t5 int64 string string string string)
            ->! Caqti_type.int64)
            ~oneshot:true
            "INSERT INTO failed_jobs (original_job_id, queue, job_name, \
             payload_version, payload, last_error) VALUES (?, ?, ?, 1, \
             ?::jsonb, ?) RETURNING id"
      | Camavel_db.Dialect.Sqlite ->
          Caqti_request.Infix.(
            Caqti_type.(t5 int64 string string string string)
            ->! Caqti_type.int64)
            ~oneshot:true
            "INSERT INTO failed_jobs (original_job_id, queue, job_name, \
             payload_version, payload, last_error) VALUES (?, ?, ?, 1, ?, ?) \
             RETURNING id"
    in
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Ok
             (Camavel_db.Query.find ~name:"test.seed_failed" tx req
                (orig_id, queue, job_name, payload_json, last_error))))
  in
  let fid1 =
    insert_failed_row ~orig_id:101L ~queue:"default"
      ~job_name:"test.fast_signal_job" ~payload_json:{|{"v":"one"}|}
      ~last_error:"attempt 5/5 failed"
  in
  let fid2 =
    insert_failed_row ~orig_id:102L ~queue:"mail"
      ~job_name:"test.fast_signal_job" ~payload_json:{|{"v":"two"}|}
      ~last_error:"smtp timeout"
  in
  let open Yojson.Safe.Util in
  (* 1. queue:failed unfiltered and filtered *)
  let rc1, out1, err1 =
    run_cmd (camavel_bin ())
      [ "queue:failed"; "--database-url"; db_url; "--json" ]
  in
  Alcotest.(check int) ("queue:failed exit 0 (" ^ err1 ^ ")") 0 rc1;
  let j1 = Yojson.Safe.from_string (String.trim out1) in
  Alcotest.(check int) "schemaVersion=1" 1 (member "schemaVersion" j1 |> to_int);
  Alcotest.(check bool) "ok=true" true (member "ok" j1 |> to_bool);
  Alcotest.(check int) "count=2" 2 (member "data" j1 |> member "count" |> to_int);

  let rc2, out2, _ =
    run_cmd (camavel_bin ())
      [
        "queue:failed";
        "--queue";
        "default";
        "--limit";
        "10";
        "--database-url";
        db_url;
        "--json";
      ]
  in
  Alcotest.(check int) "queue:failed --queue default exit 0" 0 rc2;
  let j2 = Yojson.Safe.from_string (String.trim out2) in
  Alcotest.(check int)
    "filtered count=1" 1
    (member "data" j2 |> member "count" |> to_int);
  Alcotest.(check string)
    "queueFilter=default" "default"
    (member "data" j2 |> member "queueFilter" |> to_string);

  (* 2. queue:retry selector validation errors (exit 2) and not found (exit 1) *)
  let rc_none, out_none, _ =
    run_cmd (camavel_bin ())
      [ "queue:retry"; "--database-url"; db_url; "--json" ]
  in
  Alcotest.(check int) "missing selector exit 2" 2 rc_none;
  let j_none = Yojson.Safe.from_string (String.trim out_none) in
  Alcotest.(check string)
    "invalid_retry_selector" "invalid_retry_selector"
    (member "errors" j_none |> index 0 |> member "code" |> to_string);

  let rc_both, out_both, _ =
    run_cmd (camavel_bin ())
      [
        "queue:retry";
        Int64.to_string fid1;
        "--all";
        "--database-url";
        db_url;
        "--json";
      ]
  in
  Alcotest.(check int) "conflicting selector exit 2" 2 rc_both;
  let j_both = Yojson.Safe.from_string (String.trim out_both) in
  Alcotest.(check string)
    "conflicting code" "invalid_retry_selector"
    (member "errors" j_both |> index 0 |> member "code" |> to_string);

  let rc_nf, out_nf, _ =
    run_cmd (camavel_bin ())
      [ "queue:retry"; "999999"; "--database-url"; db_url; "--json" ]
  in
  Alcotest.(check int) "missing id exit 1" 1 rc_nf;
  let j_nf = Yojson.Safe.from_string (String.trim out_nf) in
  Alcotest.(check string)
    "failed_job_not_found" "failed_job_not_found"
    (member "errors" j_nf |> index 0 |> member "code" |> to_string);

  (* 3. queue:retry <id> and --all --queue mail *)
  let rc_r1, out_r1, err_r1 =
    run_cmd (camavel_bin ())
      [
        "queue:retry"; Int64.to_string fid1; "--database-url"; db_url; "--json";
      ]
  in
  Alcotest.(check int) ("retry single exit 0 (" ^ err_r1 ^ ")") 0 rc_r1;
  let j_r1 = Yojson.Safe.from_string (String.trim out_r1) in
  Alcotest.(check string)
    "mode=single" "single"
    (member "data" j_r1 |> member "mode" |> to_string);
  Alcotest.(check int)
    "retriedCount=1" 1
    (member "data" j_r1 |> member "retriedCount" |> to_int);

  let rc_rall, out_rall, err_rall =
    run_cmd (camavel_bin ())
      [
        "queue:retry";
        "--all";
        "--queue";
        "mail";
        "--database-url";
        db_url;
        "--json";
      ]
  in
  Alcotest.(check int) ("retry --all exit 0 (" ^ err_rall ^ ")") 0 rc_rall;
  let j_rall = Yojson.Safe.from_string (String.trim out_rall) in
  Alcotest.(check string)
    "mode=all" "all"
    (member "data" j_rall |> member "mode" |> to_string);
  Alcotest.(check int)
    "retriedCount=1" 1
    (member "data" j_rall |> member "retriedCount" |> to_int);
  Alcotest.(check int64)
    "0 rows left in failed_jobs" 0L
    (Camavel_db.Query.On_pool.find ~name:"test.fj_empty" pool
       count_failed_jobs_req ());
  Alcotest.(check int64)
    "2 requeued rows in jobs" 2L
    (Camavel_db.Query.On_pool.find ~name:"test.jobs_requeued" pool
       count_jobs_req ());

  (* 4. On PostgreSQL 16, verify queue:retry wakes a live LISTEN worker via NOTIFY *)
  if dialect = Camavel_db.Dialect.Postgres then (
    let clear_req =
      Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
        ~oneshot:true "DELETE FROM jobs"
    in
    Camavel_db.Query.On_pool.exec ~name:"test.pg_clear" pool clear_req ();
    let fid_notify =
      insert_failed_row ~orig_id:303L ~queue:"default"
        ~job_name:"test.retry_notify" ~payload_json:{|{"v":"wake"}|}
        ~last_error:"retry wake"
    in
    let clock = Camavel_db.Pool.Internal.clock pool in
    let ready_p, ready_u = Eio.Promise.create () in
    let spec =
      Camavel_db.Jobs.make_spec ~name:"test.retry_notify" ~queue:"default"
        ~contract:Camavel_shared.Contract.string
        ~encode_json:(fun s -> `Assoc [ ("v", `String s) ])
        ~decode_json:(function
          | `Assoc [ ("v", `String s) ] -> Ok s | _ -> Error "bad")
        ~handler:(fun _ _ -> Ok ())
        ()
    in
    let reg = Camavel_db.Jobs.Registry.create () in
    Camavel_db.Jobs.Registry.register reg spec;
    let cfg =
      Camavel_db.Worker.default_config ~worker_id:"retry-notify-w"
        ~queues:[ "default" ] ~concurrency:1 ~max_jobs:1 ~poll_interval_s:10.0
        ~enable_pg_listen:true ~listen_uri:uri
        ~on_ready:(fun () ->
          if not (Eio.Promise.is_resolved ready_p) then
            Eio.Promise.resolve ready_u ())
        Camavel_db.Dialect.Postgres
    in
    let summary =
      Eio.Switch.run (fun sw ->
          let w_fiber =
            Eio.Fiber.fork_promise ~sw (fun () ->
                Camavel_db.Worker.run ~sw ~clock ~pool ~registry:reg ~config:cfg
                  ())
          in
          Eio.Promise.await ready_p;
          Eio.Time.sleep clock 0.02;
          let rc_n, _, err_n =
            run_cmd (camavel_bin ())
              [
                "queue:retry";
                Int64.to_string fid_notify;
                "--database-url";
                db_url;
                "--json";
              ]
          in
          Alcotest.(check int) ("retry notify exit 0 (" ^ err_n ^ ")") 0 rc_n;
          match
            Eio.Time.with_timeout clock 2.0 (fun () ->
                match Eio.Promise.await w_fiber with
                | Ok s -> Ok s
                | Error exn -> raise exn)
          with
          | Ok s -> s
          | Error `Timeout ->
              Alcotest.fail "queue:retry did not wake live PG LISTEN worker")
    in
    Alcotest.(check int) "retried job succeeded" 1 summary.succeeded;
    Alcotest.(check bool)
      "listen_wakeups >= 1 on retry NOTIFY" true
      (summary.listen_wakeups >= 1));
  ignore fid2

(* -------------------------------------------------------------------------- *)
(* Starter_default_and_mail_queues                                            *)
(* -------------------------------------------------------------------------- *)

let run_starter_default_and_mail_queues dialect pool uri =
  let db_url = Uri.to_string uri in
  let cap_seq = Atomic.fetch_and_add tmp_seq 1 + 1 in
  let capture_dir =
    Printf.sprintf "_camavel_mail_cap_%d_%d" (Unix.getpid ()) cap_seq
  in
  Unix.mkdir capture_dir 0o755;
  Fun.protect
    ~finally:(fun () -> rm_rf capture_dir)
    (fun () ->
      let author_id_str = "50000000-0000-4000-8000-000000000001" in
      let post_id_str = "50000000-0000-4000-8000-000000000002" in
      let author_id =
        Result.get_ok (Starter_shared.Ids.User_id.of_string author_id_str)
      in
      let post_id =
        Result.get_ok (Starter_shared.Ids.Post_id.of_string post_id_str)
      in
      let ins_user, ins_post =
        match dialect with
        | Camavel_db.Dialect.Postgres ->
            ( Caqti_request.Infix.(
                Caqti_type.(t3 string string string) ->. Caqti_type.unit)
                ~oneshot:true
                "INSERT INTO users (id, email, password_hash) VALUES (?::uuid, \
                 ?, ?)",
              Caqti_request.Infix.(
                Caqti_type.(t6 string string string string string string)
                ->. Caqti_type.unit)
                ~oneshot:true
                "INSERT INTO posts (id, team_slug, author_id, slug, title, \
                 body) VALUES (?::uuid, ?, ?::uuid, ?, ?, ?)" )
        | Camavel_db.Dialect.Sqlite ->
            ( Caqti_request.Infix.(
                Caqti_type.(t3 string string string) ->. Caqti_type.unit)
                ~oneshot:true
                "INSERT INTO users (id, email, password_hash) VALUES (?, ?, ?)",
              Caqti_request.Infix.(
                Caqti_type.(t6 string string string string string string)
                ->. Caqti_type.unit)
                ~oneshot:true
                "INSERT INTO posts (id, team_slug, author_id, slug, title, \
                 body) VALUES (?, ?, ?, ?, ?, ?)" )
      in
      let mail_job_id =
        Result.get_ok
          (Camavel_db.Tx.transaction pool (fun tx ->
               Camavel_db.Query.exec ~name:"test.seed_user" tx ins_user
                 (author_id_str, "ada@acme-editorial.test", "hash");
               Camavel_db.Query.exec ~name:"test.seed_post" tx ins_post
                 ( post_id_str,
                   "acme",
                   author_id_str,
                   "launch-post",
                   "Launch",
                   "Hello world" );
               ignore
                 (Camavel_db.Jobs.enqueue tx
                    Starter_app.Jobs.Notify_post_published.spec
                    { post_id; author_id; version = 1l });
               let jid =
                 Camavel.Mail.queue tx Starter_app.Mail.Welcome_mail.mailable
                   {
                     user_id = author_id;
                     recipient_email = "ada@acme-editorial.test";
                     display_name = Some "Ada";
                   }
               in
               Ok jid))
      in
      let rc, out_s, err_s =
        run_cmd ~mail_capture_dir:capture_dir (camavel_bin ())
          [
            "queue:work";
            "--app-bin";
            starter_app_bin ();
            "--database-url";
            db_url;
            "--queues";
            "default,mail";
            "--max-jobs";
            "2";
            "--poll-interval-ms";
            "50";
            "--json";
          ]
      in
      Alcotest.(check int) ("starter queue:work exit 0 (" ^ err_s ^ ")") 0 rc;
      let j = Yojson.Safe.from_string (String.trim out_s) in
      let open Yojson.Safe.Util in
      Alcotest.(check int)
        "schemaVersion = 1" 1
        (member "schemaVersion" j |> to_int);
      Alcotest.(check bool) "ok = true" true (member "ok" j |> to_bool);
      let d = member "data" j in
      Alcotest.(check int) "claimed = 2" 2 (member "claimed" d |> to_int);
      Alcotest.(check int) "succeeded = 2" 2 (member "succeeded" d |> to_int);
      Alcotest.(check int)
        "failedArchived = 0" 0
        (member "failedArchived" d |> to_int);
      Alcotest.(check int)
        "poisonArchived = 0" 0
        (member "poisonArchived" d |> to_int);
      Alcotest.(check int64)
        "0 rows left in jobs" 0L
        (Camavel_db.Query.On_pool.find ~name:"test.starter_jobs_empty" pool
           count_jobs_req ());
      let audit =
        Option.get (Camavel.Mail.Outbox.find_by_job_id pool mail_job_id)
      in
      Alcotest.(check bool)
        "mail_outbox_audit transitioned to Sent" true
        (audit.status = Camavel.Mail.Outbox.Sent);
      let captured =
        Sys.readdir capture_dir |> Array.to_list
        |> List.filter (fun f -> Filename.check_suffix f ".json")
      in
      Alcotest.(check bool)
        "captured welcome email written to MAIL_CAPTURE_DIR" true
        (captured <> []))

let dual_with_uri name fn =
  let mdir = migrations_dir () in
  [
    Alcotest.test_case (name ^ " [sqlite]") `Quick (fun () ->
        Camavel_test.Db_harness.with_sqlite_pool ~max_size:4
          ~migrations_dir:mdir (fun pool uri ->
            fn Camavel_db.Dialect.Sqlite pool uri));
    Alcotest.test_case (name ^ " [postgres]") `Quick (fun () ->
        Camavel_test.Db_harness.with_postgres_pool ~max_size:6
          ~migrations_dir:mdir (fun pool uri ->
            fn Camavel_db.Dialect.Postgres pool uri));
  ]

let () =
  Alcotest.run "queue_cli_and_signals"
    [
      ( "Sigkill_mid_lease_recovery_dual_db",
        dual_with_uri
          "SIGKILL mid-handler leaves lease consistent and peer reclaims with \
           attempts=2"
          run_sigkill_recovery );
      ( "Sigterm_drain_and_timeout_dual_db",
        dual_with_uri
          "SIGTERM halts claims, drains cleanly within budget, and releases \
           lease on timeout"
          run_sigterm_drain_and_timeout );
      ( "Cli_queue_commands_dual_db",
        dual_with_uri
          "queue:failed, queue:retry selectors, and PG NOTIFY wakeup on retry"
          run_cli_queue_commands );
      ( "Starter_default_and_mail_queues",
        dual_with_uri
          "starter processes Notify_post_published (default) and Welcome_mail \
           (mail) in one run"
          run_starter_default_and_mail_queues );
    ]
