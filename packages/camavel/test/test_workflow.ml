(* Dual-dialect tests for Camavel.Workflow: atomic Tx rollback, idempotency
   deduplication, W3C Trace_context propagation, slot-free Step.sleep,
   Step.wait_event (buffered pre-park signal, dedup, and timeout), and
   lifecycle on_event hooks. *)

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
  let dir = mk_temp_dir "camavel_wf_test_mig" in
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

let count_jobs_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64)
    ~oneshot:true "SELECT COUNT(*) FROM jobs"

let count_runs_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64)
    ~oneshot:true "SELECT COUNT(*) FROM workflow_runs"

let enqueue_tick tx run_id =
  Jobs.enqueue tx
    (Jobs.make_spec ~name:"camavel.workflow.tick" ~queue:"default"
       ~contract:Camavel_shared.Contract.string
       ~encode_json:(fun id -> `Assoc [ ("runId", `String id) ])
       ~decode_json:(fun _ -> Error "enqueue only")
       ~handler:(fun _ _ -> Ok ())
       ())
    run_id

let tick_state_req =
  Caqti_request.Infix.(Caqti_type.string ->! Caqti_type.(t2 int int))
    ~oneshot:true
    "SELECT CASE WHEN available_at > created_at THEN 1 ELSE 0 END, attempts \
     FROM jobs WHERE CAST(payload AS TEXT) LIKE ?"

let delete_tick_req =
  Caqti_request.Infix.(Caqti_type.string ->. Caqti_type.unit)
    ~oneshot:true "DELETE FROM jobs WHERE CAST(payload AS TEXT) LIKE ?"

let run_worker_until ~sw ~clock ~pool ~jobs_registry ~predicate ~timeout_s =
  let stop, wake_stop = Eio.Promise.create () in
  let cfg =
    Worker.default_config ~queues:[ "default" ] ~concurrency:1
      ~poll_interval_s:0.05 ~default_lease_s:5.0 ~drain_timeout_s:2.0
      ~enable_pg_listen:false
      (Camavel_db.Pool.dialect pool)
  in
  Eio.Fiber.both
    (fun () ->
      ignore
        (Worker.run ~sw ~clock ~stop ~pool ~registry:jobs_registry ~config:cfg
           ()))
    (fun () ->
      let deadline = Eio.Time.now clock +. timeout_s in
      let rec poll () =
        if predicate () then Eio.Promise.resolve wake_stop ()
        else if Eio.Time.now clock >= deadline then (
          Eio.Promise.resolve wake_stop ();
          Alcotest.fail "Timed out waiting for workflow worker condition")
        else (
          Eio.Time.sleep clock 0.03;
          poll ())
      in
      poll ())

let run_suite ~label ~sw ~clock pool =
  (* 1. Atomic rollback + idempotency dedup + Trace_context propagation *)
  let observed_corr = ref None in
  let observed_traceparent = ref None in
  let simple_wf =
    Wf.define ~name:("simple." ^ label) ~version:1 ~input:Wf.Codec.string
      ~output:Wf.Codec.string
      ~run:(fun ctx inp ->
        let v =
          Wf.Step.run ctx ~name:"step_a" ~codec:Wf.Codec.string (fun () ->
              observed_corr :=
                Camavel_db.Trace_context.current_correlation_id ();
              observed_traceparent :=
                Option.map Camavel_db.Trace_context.format_traceparent
                  (Camavel_db.Trace_context.current ());
              Ok ("done:" ^ inp))
        in
        v)
      ()
  in

  (* 1a. Aborted transaction rolls back BOTH workflow_runs and jobs *)
  let aborted =
    Tx.transaction pool (fun tx ->
        ignore (Wf.start tx simple_wf ~idempotency_key:"rollback-1" "payload");
        Error "force_rollback")
  in
  Alcotest.(check bool) "tx returned Error" true (Result.is_error aborted);
  let runs_after_abort =
    Camavel_db.Query.On_pool.find ~name:"test.count_runs" pool count_runs_req ()
  in
  let jobs_after_abort =
    Camavel_db.Query.On_pool.find ~name:"test.count_jobs" pool count_jobs_req ()
  in
  Alcotest.(check int64) "0 runs after rollback" 0L runs_after_abort;
  Alcotest.(check int64) "0 jobs after rollback" 0L jobs_after_abort;

  (* 1b. Idempotency dedup + Trace_context capture *)
  let tc =
    {
      Camavel_db.Trace_context.correlation_id = "req-corr-" ^ label;
      trace_id = "11112222333344445555666677778888";
      span_id = "9999aaaabbbbcccc";
      parent_span_id = None;
      sampled = true;
    }
  in
  let run_id_1 =
    Camavel_db.Trace_context.with_context tc (fun () ->
        Result.get_ok
          (Tx.transaction pool (fun tx ->
               let r1 =
                 Result.get_ok
                   (Wf.start tx simple_wf ~idempotency_key:"idem-1" "hello")
               in
               let r2 =
                 Result.get_ok
                   (Wf.start tx simple_wf ~idempotency_key:"idem-1" "hello")
               in
               match (r1, r2) with
               | Wf.Started a, Wf.Already_started b ->
                   Alcotest.(check string) "dedup same run_id" a.id b.id;
                   Alcotest.(check (option string))
                     "stored correlation_id"
                     (Some ("req-corr-" ^ label))
                     a.correlation_id;
                   Alcotest.(check (option string))
                     "stored traceparent"
                     (Some (Camavel_db.Trace_context.format_traceparent tc))
                     a.traceparent;
                   Ok a.id
               | _ -> Alcotest.fail "Expected Started then Already_started")))
  in
  let jobs_after_dedup =
    Camavel_db.Query.On_pool.find ~name:"test.count_jobs" pool count_jobs_req ()
  in
  Alcotest.(check int64) "only 1 tick job enqueued" 1L jobs_after_dedup;

  let events_seen = ref [] in
  let wf_reg = Wf.Registry.create () in
  Wf.Registry.register wf_reg simple_wf;

  (* 2. Slot-free Step.sleep + unrelated job processing under concurrency=1 *)
  let side_job_ran = Atomic.make false in
  let side_job_spec =
    Jobs.make_spec ~name:("side.job." ^ label) ~queue:"default"
      ~contract:Camavel_shared.Contract.string
      ~encode_json:(fun s -> `Assoc [ ("v", `String s) ])
      ~decode_json:(function
        | `Assoc [ ("v", `String s) ] -> Ok s | _ -> Error "bad")
      ~handler:(fun _ _ ->
        Atomic.set side_job_ran true;
        Ok ())
      ()
  in
  let sleep_wf =
    Wf.define ~name:("sleep." ^ label) ~version:1 ~input:Wf.Codec.unit
      ~output:Wf.Codec.string
      ~run:(fun ctx () ->
        let a =
          Wf.Step.run ctx ~name:"before_sleep" ~codec:Wf.Codec.string (fun () ->
              Ok "awake")
        in
        Wf.Step.sleep ctx ~name:"nap" ~duration_s:1.2;
        let b =
          Wf.Step.run ctx ~name:"after_sleep" ~codec:Wf.Codec.string (fun () ->
              Ok (a ^ "_done"))
        in
        b)
      ()
  in
  Wf.Registry.register wf_reg sleep_wf;

  (* 3. Step.wait_event: pre-park buffered event, post-park signal, dedup, timeout *)
  let wait_wf =
    Wf.define ~name:("wait." ^ label) ~version:1 ~input:Wf.Codec.string
      ~output:Wf.Codec.string
      ~run:(fun ctx mode ->
        match mode with
        | "timeout" -> (
            match
              Wf.Step.wait_event ctx ~name:"wait_approval"
                ~event_name:"approval" ~codec:Wf.Codec.string ~timeout_s:0.25 ()
            with
            | Ok v -> "got:" ^ v
            | Error `Timed_out -> "timed_out")
        | _ -> (
            match
              Wf.Step.wait_event ctx ~name:"wait_approval"
                ~event_name:"approval" ~codec:Wf.Codec.string ~timeout_s:5.0 ()
            with
            | Ok v -> "got:" ^ v
            | Error `Timed_out -> "timed_out"))
      ()
  in
  Wf.Registry.register wf_reg wait_wf;

  let jobs_reg = Jobs.Registry.create () in
  Jobs.Registry.register jobs_reg side_job_spec;
  Wf.Registry.register_on_jobs_registry ~jobs_registry:jobs_reg
    ~workflow_registry:wf_reg ~clock
    ~on_event:(fun ev -> events_seen := ev :: !events_seen)
    ();

  let cancel_before_park =
    Wf.define ~name:("park_cancel." ^ label) ~version:1 ~input:Wf.Codec.unit
      ~output:Wf.Codec.unit
      ~run:(fun ctx () ->
        ignore
          (Result.get_ok
             (Tx.transaction pool (fun tx ->
                  Wf.cancel tx ~run_id:(Wf.Context.run_id ctx) ())));
        Wf.Step.sleep ctx ~name:"later" ~duration_s:300.)
      ()
  in
  Wf.Registry.register wf_reg cancel_before_park;
  let start spec key =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           match Result.get_ok (Wf.start tx spec ~idempotency_key:key ()) with
           | Wf.Started r | Wf.Already_started r -> Ok r.id))
  in
  let cancel_id = start cancel_before_park "cancel-park" in
  let once () =
    let config =
      Worker.default_config ~once:true ~queues:[ "default" ]
        (Camavel_db.Pool.dialect pool)
    in
    Worker.run ~sw ~clock ~pool ~registry:jobs_reg ~config ()
  in
  ignore (once ());
  ignore (once ());
  Alcotest.(check string)
    "cancellation survives parking" "cancelled"
    (Ws.run_status_to_string
       (Option.get (Ws.find_run pool ~id:cancel_id)).status);
  let early_id = start sleep_wf "early" in
  Result.get_ok
    (Tx.transaction pool (fun tx ->
         let now = Ptime_clock.now () in
         let wake_at =
           Option.get (Ptime.add_span now (Ptime.Span.of_int_s 300))
         in
         Ws.mark_run_sleeping_tx tx ~run_id:early_id ~step_key:"nap" ~wake_at
           ~now;
         Ok ()));
  Alcotest.(check int) "early tick postponed" 1 (once ()).retried;
  let active_id = start sleep_wf "concurrent" in
  (if Camavel_db.Pool.dialect pool = Camavel_db.Dialect.Postgres then
     let signalled = Atomic.make false in
     Eio.Switch.run (fun signal_sw ->
         let go, start_signal = Eio.Promise.create () in
         Eio.Fiber.fork ~sw:signal_sw (fun () ->
             Eio.Promise.await go;
             ignore
               (Result.get_ok
                  (Tx.transaction pool (fun signalling_tx ->
                       Wf.signal signalling_tx ~run_id:active_id
                         ~event_name:"go" ~codec:Wf.Codec.unit ())));
             Atomic.set signalled true);
         Result.get_ok
           (Tx.transaction pool (fun tx ->
                ignore (Ws.find_run_tx tx ~id:active_id);
                Eio.Promise.resolve start_signal ();
                Eio.Time.sleep clock 0.05;
                Alcotest.(check bool)
                  "signal waits for run transition" false (Atomic.get signalled);
                Ok ()))));
  (* The second tick comes from another request, so its payload carries other
     trace metadata. *)
  let duplicate =
    Caqti_request.Infix.(
      (Caqti_type.string ->. Caqti_type.unit)
      @@
      match Camavel_db.Pool.dialect pool with
      | Postgres ->
          "INSERT INTO jobs (queue, job_name, payload, payload_version, \
           max_attempts) SELECT queue, job_name, ?::text::jsonb, \
           payload_version, max_attempts FROM jobs ORDER BY id DESC LIMIT 1"
      | Sqlite ->
          "INSERT INTO jobs (queue, job_name, payload, payload_version, \
           max_attempts) SELECT queue, job_name, ?, payload_version, \
           max_attempts FROM jobs ORDER BY id DESC LIMIT 1")
  in
  `Assoc [ ("runId", `String active_id) ]
  |> Camavel_db.Trace_context.embed_in_job_payload
       (Some
          {
            correlation_id = "another-request";
            trace_id = "0af7651916cd43dd8448eb211c80319c";
            span_id = "b7ad6b7169203331";
            parent_span_id = None;
            sampled = true;
          })
  |> Yojson.Safe.to_string
  |> Camavel_db.Query.On_pool.exec pool duplicate;
  let claim worker_id =
    Jobs.claim_next pool ~queues:[ "default" ] ~worker_id ~lease_s:30.
  in
  let first = Option.get (claim "first") in
  Alcotest.(check bool)
    "only one live tick per run" true
    (Option.is_none (claim "second"));
  ignore (Jobs.complete pool ~job_id:first.id ~worker_id:"first");
  ignore
    (Result.get_ok
       (Tx.transaction pool (fun tx -> Wf.cancel tx ~run_id:active_id ())));
  ignore (once ());
  (* Execute simple_wf *)
  run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
    ~predicate:(fun () ->
      match Ws.find_run pool ~id:run_id_1 with
      | Some r -> r.status = Ws.Completed
      | None -> false);
  let r1 = Option.get (Ws.find_run pool ~id:run_id_1) in
  Alcotest.(check (option string))
    "simple output" (Some {|"done:hello"|}) r1.output_json;
  Alcotest.(check (option string))
    "worker restored correlation_id"
    (Some ("req-corr-" ^ label))
    !observed_corr;
  Alcotest.(check bool)
    "worker restored traceparent" true
    (match !observed_traceparent with
    | Some tp ->
        String.starts_with ~prefix:"00-11112222333344445555666677778888-" tp
    | None -> false);
  Alcotest.(check bool)
    "on_event received transitions" true
    (List.length !events_seen >= 2);

  (* Execute sleep_wf + prove concurrency=1 processes side_job while sleeping *)
  let sleep_run_id =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           match
             Result.get_ok (Wf.start tx sleep_wf ~idempotency_key:"slp-1" ())
           with
           | Wf.Started r | Wf.Already_started r -> Ok r.id))
  in
  let stop_s, wake_stop_s = Eio.Promise.create () in
  let cfg =
    Worker.default_config ~queues:[ "default" ] ~concurrency:1
      ~poll_interval_s:0.04 ~default_lease_s:5.0 ~drain_timeout_s:2.0
      ~enable_pg_listen:false
      (Camavel_db.Pool.dialect pool)
  in
  let side_ran_while_sleeping = ref false in
  Eio.Fiber.both
    (fun () ->
      ignore
        (Worker.run ~sw ~clock ~stop:stop_s ~pool ~registry:jobs_reg ~config:cfg
           ()))
    (fun () ->
      (* Wait until sleep_wf enters Sleeping *)
      let rec wait_sleeping () =
        match Ws.find_run pool ~id:sleep_run_id with
        | Some r when r.status = Ws.Sleeping -> ()
        | _ ->
            Eio.Time.sleep clock 0.02;
            wait_sleeping ()
      in
      wait_sleeping ();
      (* Enqueue unrelated side job while workflow is parked *)
      Result.get_ok
        (Tx.transaction pool (fun tx ->
             ignore (Jobs.enqueue tx side_job_spec "go");
             Ok ()));
      let rec wait_side () =
        if Atomic.get side_job_ran then (
          (* Verify sleep_wf is still Sleeping or just finished *)
          (match Ws.find_run pool ~id:sleep_run_id with
          | Some r when r.status = Ws.Sleeping ->
              side_ran_while_sleeping := true
          | _ -> ());
          ())
        else (
          Eio.Time.sleep clock 0.02;
          wait_side ())
      in
      wait_side ();
      (* Wait for sleep_wf to wake and complete *)
      let rec wait_done () =
        match Ws.find_run pool ~id:sleep_run_id with
        | Some r when r.status = Ws.Completed ->
            Eio.Promise.resolve wake_stop_s ()
        | _ ->
            Eio.Time.sleep clock 0.03;
            wait_done ()
      in
      wait_done ());
  Alcotest.(check bool)
    "side job ran under concurrency=1" true (Atomic.get side_job_ran);
  Alcotest.(check bool)
    "side job ran while workflow was parked sleeping" true
    !side_ran_while_sleeping;
  let r_slp = Option.get (Ws.find_run pool ~id:sleep_run_id) in
  Alcotest.(check (option string))
    "sleep workflow output" (Some {|"awake_done"|}) r_slp.output_json;

  (* 3a. Pre-park buffered signal + signal idempotency dedup *)
  let buffered_run_id =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           let r =
             match
               Result.get_ok
                 (Wf.start tx wait_wf ~idempotency_key:"wait-buf" "normal")
             with
             | Wf.Started r | Wf.Already_started r -> r
           in
           (* Signal BEFORE worker even runs Step.wait_event! *)
           let s1 =
             Result.get_ok
               (Wf.signal tx ~run_id:r.id ~event_name:"approval"
                  ~idempotency_key:"sig-1" ~codec:Wf.Codec.string "pre_approved")
           in
           let s2 =
             Result.get_ok
               (Wf.signal tx ~run_id:r.id ~event_name:"approval"
                  ~idempotency_key:"sig-1" ~codec:Wf.Codec.string "pre_approved")
           in
           (match (s1, s2) with
           | Wf.Delivered d, Wf.Duplicate_ignored dup ->
               Alcotest.(check bool)
                 "not parked yet -> woke_run=false" false d.woke_run;
               Alcotest.(check int64)
                 "dedup same event_id" d.event_id dup.event_id
           | _ -> Alcotest.fail "Expected Delivered then Duplicate_ignored");
           Ok r.id))
  in
  run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
    ~predicate:(fun () ->
      match Ws.find_run pool ~id:buffered_run_id with
      | Some r -> r.status = Ws.Completed
      | None -> false);
  let r_buf = Option.get (Ws.find_run pool ~id:buffered_run_id) in
  Alcotest.(check (option string))
    "buffered signal consumed" (Some {|"got:pre_approved"|}) r_buf.output_json;

  (* 3b. Parked wait_event woken by live Workflow.signal *)
  let live_wait_id =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           match
             Result.get_ok
               (Wf.start tx wait_wf ~idempotency_key:"wait-live" "normal")
           with
           | Wf.Started r | Wf.Already_started r -> Ok r.id))
  in
  let stop_w, wake_stop_w = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () ->
      ignore
        (Worker.run ~sw ~clock ~stop:stop_w ~pool ~registry:jobs_reg ~config:cfg
           ()))
    (fun () ->
      let rec wait_parked () =
        match Ws.find_run pool ~id:live_wait_id with
        | Some r when r.status = Ws.Waiting_event -> ()
        | _ ->
            Eio.Time.sleep clock 0.02;
            wait_parked ()
      in
      wait_parked ();
      let sig_res =
        Result.get_ok
          (Tx.transaction pool (fun tx ->
               Ok
                 (Result.get_ok
                    (Wf.signal tx ~run_id:live_wait_id ~event_name:"approval"
                       ~idempotency_key:"live-1" ~codec:Wf.Codec.string
                       "approved_live"))))
      in
      (match sig_res with
      | Wf.Delivered { woke_run = true; _ } -> ()
      | _ -> Alcotest.fail "Expected Delivered { woke_run = true }");
      let rec wait_done () =
        match Ws.find_run pool ~id:live_wait_id with
        | Some r when r.status = Ws.Completed ->
            Eio.Promise.resolve wake_stop_w ()
        | _ ->
            Eio.Time.sleep clock 0.03;
            wait_done ()
      in
      wait_done ());
  let r_live = Option.get (Ws.find_run pool ~id:live_wait_id) in
  Alcotest.(check (option string))
    "live signal output" (Some {|"got:approved_live"|}) r_live.output_json;

  (* 3c. Step.wait_event timeout returns Error `Timed_out *)
  let timeout_id =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           match
             Result.get_ok
               (Wf.start tx wait_wf ~idempotency_key:"wait-to" "timeout")
           with
           | Wf.Started r | Wf.Already_started r -> Ok r.id))
  in
  run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
    ~predicate:(fun () ->
      match Ws.find_run pool ~id:timeout_id with
      | Some r -> r.status = Ws.Completed
      | None -> false);
  let r_to = Option.get (Ws.find_run pool ~id:timeout_id) in
  Alcotest.(check (option string))
    "timeout output" (Some {|"timed_out"|}) r_to.output_json;

  (* 4. Step retry: transient failures schedule a durable retry tick and
     eventually complete. *)
  let retry_attempts = ref 0 in
  let retry_wf =
    Wf.define ~name:("retry." ^ label) ~version:1 ~input:Wf.Codec.unit
      ~output:Wf.Codec.string
      ~run:(fun ctx () ->
        Wf.Step.run ctx ~name:"flaky" ~codec:Wf.Codec.string
          ~retry:(Wf.Retry.make ~max_attempts:3 ~backoff:(Jobs.Fixed 0.01) ())
          (fun () ->
            incr retry_attempts;
            if !retry_attempts < 3 then Error "transient" else Ok "retried"))
      ()
  in
  Wf.Registry.register wf_reg retry_wf;
  let retry_id =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           match
             Result.get_ok (Wf.start tx retry_wf ~idempotency_key:"retry-1" ())
           with
           | Wf.Started r | Wf.Already_started r -> Ok r.id))
  in
  run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
    ~predicate:(fun () ->
      match Ws.find_run pool ~id:retry_id with
      | Some r -> r.status = Ws.Completed
      | None -> false);
  let r_retry = Option.get (Ws.find_run pool ~id:retry_id) in
  Alcotest.(check (option string))
    "retry output" (Some {|"retried"|}) r_retry.output_json;
  Alcotest.(check bool)
    "retry attempted at least 3 times" true (!retry_attempts >= 3);

  (* 5. Terminal step failure transitions the run to Failed. *)
  let terminal_wf =
    Wf.define ~name:("terminal." ^ label) ~version:1 ~input:Wf.Codec.unit
      ~output:Wf.Codec.string
      ~run:(fun ctx () ->
        Wf.Step.run ctx ~name:"always_fails" ~codec:Wf.Codec.string
          ~retry:Wf.Retry.once (fun () -> Error "permanent"))
      ()
  in
  Wf.Registry.register wf_reg terminal_wf;
  let terminal_id =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           match
             Result.get_ok
               (Wf.start tx terminal_wf ~idempotency_key:"terminal-1" ())
           with
           | Wf.Started r | Wf.Already_started r -> Ok r.id))
  in
  run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
    ~predicate:(fun () ->
      match Ws.find_run pool ~id:terminal_id with
      | Some r -> r.status = Ws.Failed
      | None -> false);
  let r_terminal = Option.get (Ws.find_run pool ~id:terminal_id) in
  Alcotest.(check bool)
    "terminal failure recorded" true
    (match r_terminal.last_error with
    | Some msg -> String.length msg > 0
    | None -> false);

  (* 6. Corrupt persisted step output fails the run deterministically. *)
  let corrupt_wf =
    Wf.define ~name:("corrupt." ^ label) ~version:1 ~input:Wf.Codec.unit
      ~output:Wf.Codec.string
      ~run:(fun ctx () ->
        try
          Wf.Step.run ctx ~name:"corrupt" ~codec:Wf.Codec.string (fun () ->
              Ok "fresh")
        with Failure msg -> "caught:" ^ msg)
      ()
  in
  Wf.Registry.register wf_reg corrupt_wf;
  let corrupt_id =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           match
             Result.get_ok
               (Wf.start tx corrupt_wf ~idempotency_key:"corrupt-1" ())
           with
           | Wf.Started r | Wf.Already_started r -> Ok r.id))
  in
  let corrupt_now = Ptime_clock.now () in
  let _ =
    Tx.transaction pool (fun tx ->
        ignore
          (Ws.upsert_step_started_tx tx ~run_id:corrupt_id ~step_key:"corrupt"
             ~step_kind:Ws.Step_run ~max_attempts:1 ~has_compensation:false
             ~now:corrupt_now);
        ignore
          (Ws.complete_step_tx tx ~run_id:corrupt_id ~step_key:"corrupt"
             ~output_json:"123" ~now:corrupt_now);
        Ok ())
  in
  run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
    ~predicate:(fun () ->
      match Ws.find_run pool ~id:corrupt_id with
      | Some r -> r.status = Ws.Completed
      | None -> false);
  let r_corrupt = Option.get (Ws.find_run pool ~id:corrupt_id) in
  Alcotest.(check bool)
    "corrupt step output caught" true
    (match r_corrupt.output_json with
    | Some out -> String.starts_with ~prefix:"\"caught:" out
    | None -> false);

  (* 7. Malformed persisted wait_event payload fails deterministically. *)
  let badwait_wf =
    Wf.define ~name:("badwait." ^ label) ~version:1 ~input:Wf.Codec.unit
      ~output:Wf.Codec.string
      ~run:(fun ctx () ->
        try
          match
            Wf.Step.wait_event ctx ~name:"approval" ~event_name:"approval"
              ~codec:Wf.Codec.string ()
          with
          | Ok v -> v
          | Error `Timed_out -> "timed_out"
        with Failure msg -> "caught:" ^ msg)
      ()
  in
  Wf.Registry.register wf_reg badwait_wf;
  let badwait_id =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           match
             Result.get_ok
               (Wf.start tx badwait_wf ~idempotency_key:"badwait-1" ())
           with
           | Wf.Started r | Wf.Already_started r -> Ok r.id))
  in
  let badwait_now = Ptime_clock.now () in
  let _ =
    Tx.transaction pool (fun tx ->
        ignore
          (Ws.upsert_step_started_tx tx ~run_id:badwait_id ~step_key:"approval"
             ~step_kind:Ws.Step_wait_event ~max_attempts:1
             ~has_compensation:false ~now:badwait_now);
        ignore
          (Ws.complete_step_tx tx ~run_id:badwait_id ~step_key:"approval"
             ~output_json:{|{"status":"bogus"}|} ~now:badwait_now);
        Ok ())
  in
  run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
    ~predicate:(fun () ->
      match Ws.find_run pool ~id:badwait_id with
      | Some r -> r.status = Ws.Completed
      | None -> false);
  let r_badwait = Option.get (Ws.find_run pool ~id:badwait_id) in
  Alcotest.(check bool)
    "malformed wait_event caught" true
    (match r_badwait.output_json with
    | Some out -> String.starts_with ~prefix:"\"caught:" out
    | None -> false);

  (* 7b. Malformed/terminal persisted wait_event payloads. *)
  let wait_case label json expected =
    let wf =
      Wf.define
        ~name:("badwait2." ^ label ^ "." ^ label)
        ~version:1 ~input:Wf.Codec.unit ~output:Wf.Codec.string
        ~run:(fun ctx () ->
          try
            match
              Wf.Step.wait_event ctx ~name:"approval" ~event_name:"approval"
                ~codec:Wf.Codec.string ()
            with
            | Ok v -> v
            | Error `Timed_out -> "timed_out"
          with Failure _ -> "caught")
        ()
    in
    Wf.Registry.register wf_reg wf;
    let run_id =
      Result.get_ok
        (Tx.transaction pool (fun tx ->
             match
               Result.get_ok
                 (Wf.start tx wf ~idempotency_key:("badwait2-" ^ label) ())
             with
             | Wf.Started r | Wf.Already_started r -> Ok r.id))
    in
    let t = Ptime_clock.now () in
    let _ =
      Tx.transaction pool (fun tx ->
          ignore
            (Ws.upsert_step_started_tx tx ~run_id ~step_key:"approval"
               ~step_kind:Ws.Step_wait_event ~max_attempts:1
               ~has_compensation:false ~now:t);
          ignore
            (Ws.complete_step_tx tx ~run_id ~step_key:"approval"
               ~output_json:json ~now:t);
          Ok ())
    in
    run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
      ~predicate:(fun () ->
        match Ws.find_run pool ~id:run_id with
        | Some r -> r.status = Ws.Completed
        | None -> false);
    let r = Option.get (Ws.find_run pool ~id:run_id) in
    Alcotest.(check (option string))
      ("wait_event " ^ label) (Some expected) r.output_json
  in
  wait_case "null" "null" {|"caught"|};
  wait_case "missing-payload" {|{"status":"received"}|} {|"caught"|};
  wait_case "bad-payload" {|{"status":"received","payload":123}|} {|"caught"|};
  wait_case "timed-out" {|{"status":"timed_out"}|} {|"timed_out"|};

  (* 7c. A parked sleep step without wakeAt completes immediately. *)
  let sleep_no_wake =
    Wf.define ~name:("sleepnowake." ^ label) ~version:1 ~input:Wf.Codec.unit
      ~output:Wf.Codec.string
      ~run:(fun ctx () ->
        Wf.Step.sleep ctx ~name:"nap2" ~duration_s:0.0;
        "slept")
      ()
  in
  Wf.Registry.register wf_reg sleep_no_wake;
  let sleep_no_wake_id =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           match
             Result.get_ok
               (Wf.start tx sleep_no_wake ~idempotency_key:"sleepnowake-1" ())
           with
           | Wf.Started r | Wf.Already_started r -> Ok r.id))
  in
  let t = Ptime_clock.now () in
  let _ =
    Tx.transaction pool (fun tx ->
        ignore
          (Ws.upsert_step_started_tx tx ~run_id:sleep_no_wake_id
             ~step_key:"nap2" ~step_kind:Ws.Step_sleep ~max_attempts:1
             ~has_compensation:false ~now:t);
        ignore
          (Ws.park_step_waiting_tx tx ~run_id:sleep_no_wake_id ~step_key:"nap2"
             ~output_json:(Some "{}") ~now:t);
        Ok ())
  in
  run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
    ~predicate:(fun () ->
      match Ws.find_run pool ~id:sleep_no_wake_id with
      | Some r -> r.status = Ws.Completed
      | None -> false);
  let r_sleep = Option.get (Ws.find_run pool ~id:sleep_no_wake_id) in
  Alcotest.(check (option string))
    "sleep without wakeAt output" (Some {|"slept"|}) r_sleep.output_json;

  (* 7d. Compensation failures retry, then fail the run with a detailed error. *)
  let comp_fail_wf =
    Wf.define ~name:("compfail." ^ label) ~version:1 ~input:Wf.Codec.unit
      ~output:Wf.Codec.string
      ~compensation_retry:
        (Wf.Retry.make ~max_attempts:2 ~backoff:(Jobs.Fixed 0.01) ())
      ~run:(fun ctx () ->
        ignore
          (Wf.Step.run ctx ~name:"first" ~codec:Wf.Codec.string
             ~compensate:(fun _ -> Error "compensation always fails")
             (fun () -> Ok "first"));
        Wf.Step.run ctx ~name:"second" ~codec:Wf.Codec.string
          ~retry:Wf.Retry.once (fun () -> Error "terminal"))
      ()
  in
  Wf.Registry.register wf_reg comp_fail_wf;
  let comp_fail_id =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           match
             Result.get_ok
               (Wf.start tx comp_fail_wf ~idempotency_key:"compfail-1" ())
           with
           | Wf.Started r | Wf.Already_started r -> Ok r.id))
  in
  run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
    ~predicate:(fun () ->
      match Ws.find_run pool ~id:comp_fail_id with
      | Some r -> r.status = Ws.Failed
      | None -> false);
  let r_compfail = Option.get (Ws.find_run pool ~id:comp_fail_id) in
  (match r_compfail.last_error with
  | Some msg ->
      Alcotest.(check bool)
        "compensation failure message" true
        (let n = String.length "Compensation failed" in
         String.length msg >= n && String.sub msg 0 n = "Compensation failed")
  | None -> Alcotest.fail "compensation failure not recorded");
  let steps = Ws.list_steps pool ~run_id:comp_fail_id in
  Alcotest.(check bool)
    "failed step marked compensation_failed" true
    (List.exists
       (fun (st : Ws.step_record) ->
         st.step_key = "first" && st.status = Ws.Step_compensation_failed)
       steps);

  let start_run wf key =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           match Result.get_ok (Wf.start tx wf ~idempotency_key:key ()) with
           | Wf.Started r | Wf.Already_started r -> Ok r.id))
  in
  let run_until id status =
    run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
      ~predicate:(fun () ->
        match Ws.find_run pool ~id with
        | Some r -> r.status = status
        | None -> false);
    Option.get (Ws.find_run pool ~id)
  in
  let unit_step = Wf.Codec.unit in

  (* 7d-i. An exception in the body fails the run at once. *)
  let body_runs = ref 0 in
  let undone = ref 0 in
  let body_error_wf ~compensated =
    Wf.define
      ~name:
        (Printf.sprintf "bodyerror%s.%s"
           (if compensated then "comp" else "")
           label)
      ~version:1 ~input:Wf.Codec.unit ~output:Wf.Codec.unit
      ~run:(fun ctx () ->
        incr body_runs;
        if compensated then
          Wf.Step.run ctx ~name:"reserve" ~codec:unit_step
            ~compensate:(fun () ->
              incr undone;
              Ok ())
            (fun () -> Ok ());
        failwith "body exploded")
      ()
  in
  let plain = body_error_wf ~compensated:false in
  let compensated = body_error_wf ~compensated:true in
  Wf.Registry.register wf_reg plain;
  Wf.Registry.register wf_reg compensated;
  let r = run_until (start_run plain "body-1") Ws.Failed in
  Alcotest.(check int) "body error is not retried" 1 !body_runs;
  Alcotest.(check bool)
    "body error is recorded" true
    (String.ends_with ~suffix:{|Failure("body exploded")|}
       (Option.get r.last_error));
  ignore (run_until (start_run compensated "body-2") Ws.Compensated);
  Alcotest.(check int) "completed step undone once" 1 !undone;

  (* 7d-ii. Retrying a failed rollback finishes it instead of going forward. *)
  let forward_runs = ref 0 in
  let second_undone = ref 0 in
  let first_can_undo = ref false in
  let rollback_wf =
    Wf.define ~name:("rollback." ^ label) ~version:1 ~input:Wf.Codec.unit
      ~output:Wf.Codec.unit ~compensation_retry:Wf.Retry.once
      ~run:(fun ctx () ->
        Wf.Step.run ctx ~name:"first" ~codec:unit_step
          ~compensate:(fun () ->
            if !first_can_undo then Ok () else Error "undo unavailable")
          (fun () -> Ok ());
        Wf.Step.run ctx ~name:"second" ~codec:unit_step
          ~compensate:(fun () ->
            incr second_undone;
            Ok ())
          (fun () -> Ok ());
        Wf.Step.run ctx ~name:"third" ~codec:unit_step ~retry:Wf.Retry.once
          (fun () ->
            incr forward_runs;
            Error "terminal"))
      ()
  in
  Wf.Registry.register wf_reg rollback_wf;
  let rollback_id = start_run rollback_wf "rollback-1" in
  ignore (run_until rollback_id Ws.Failed);
  first_can_undo := true;
  Result.get_ok
    (Tx.transaction pool (fun tx ->
         match
           Ws.reset_failed_for_retry_tx tx ~run_id:rollback_id
             ~now:(Ptime_clock.now ())
         with
         | `Ready run ->
             Alcotest.(check string)
               "retry resumes the rollback" "compensating"
               (Ws.run_status_to_string run.status);
             ignore (enqueue_tick tx rollback_id);
             Ok ()
         | `Not_failed _ | `Not_found -> Alcotest.fail "run is not retryable"));
  ignore (run_until rollback_id Ws.Compensated);
  Alcotest.(check int) "second step undone once" 1 !second_undone;
  Alcotest.(check int) "forward work is not repeated" 1 !forward_runs;

  (* 7d-iii. A worker without the run's version leaves its retry budget. *)
  let newer_wf =
    Wf.define ~name:("newer." ^ label) ~version:2 ~input:Wf.Codec.unit
      ~output:Wf.Codec.unit
      ~run:(fun _ () -> ())
      ()
  in
  let newer_id = start_run newer_wf "newer-1" in
  let tick_state () =
    Camavel_db.Query.On_pool.find pool tick_state_req ("%" ^ newer_id ^ "%")
  in
  run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
    ~predicate:(fun () -> fst (tick_state ()) = 1);
  Alcotest.(check int)
    "unknown version does not consume attempts" 0
    (snd (tick_state ()));
  Alcotest.(check string)
    "unknown version leaves the run pending" "pending"
    (Ws.run_status_to_string (Option.get (Ws.find_run pool ~id:newer_id)).status);
  Camavel_db.Query.On_pool.exec pool delete_tick_req ("%" ^ newer_id ^ "%");

  (* 7e. Context exposes run identity, correlation, time, and cancellation. *)
  let ctx_wf =
    Wf.define ~name:("ctx." ^ label) ~version:2 ~input:Wf.Codec.unit
      ~output:Wf.Codec.yojson
      ~run:(fun ctx () ->
        `Assoc
          [
            ("runId", `String (Wf.Context.run_id ctx));
            ("name", `String (Wf.Context.workflow_name ctx));
            ("version", `Int (Wf.Context.workflow_version ctx));
            ( "correlation",
              match Wf.Context.correlation_id ctx with
              | None -> `Null
              | Some c -> `String c );
            ("cancelling", `Bool (Wf.Context.is_cancelling ctx));
            ("now", `String (Ptime.to_rfc3339 (Wf.Context.now ctx)));
          ])
      ()
  in
  Wf.Registry.register wf_reg ctx_wf;
  let ctx_id =
    Camavel_db.Trace_context.with_context tc (fun () ->
        Result.get_ok
          (Tx.transaction pool (fun tx ->
               match
                 Result.get_ok (Wf.start tx ctx_wf ~idempotency_key:"ctx-1" ())
               with
               | Wf.Started r | Wf.Already_started r -> Ok r.id)))
  in
  run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
    ~predicate:(fun () ->
      match Ws.find_run pool ~id:ctx_id with
      | Some r -> r.status = Ws.Completed
      | None -> false);
  let ctx_run = Option.get (Ws.find_run pool ~id:ctx_id) in
  let ctx_json = Yojson.Safe.from_string (Option.get ctx_run.output_json) in
  let open Yojson.Safe.Util in
  Alcotest.(check string)
    "context run_id" ctx_id
    (ctx_json |> member "runId" |> to_string);
  Alcotest.(check string)
    "context workflow name" ("ctx." ^ label)
    (ctx_json |> member "name" |> to_string);
  Alcotest.(check int)
    "context workflow version" 2
    (ctx_json |> member "version" |> to_int);
  Alcotest.(check string)
    "context correlation id" ("req-corr-" ^ label)
    (ctx_json |> member "correlation" |> to_string);
  Alcotest.(check bool)
    "context not cancelling" false
    (ctx_json |> member "cancelling" |> to_bool);
  Alcotest.(check bool)
    "context now is RFC3339" true
    (String.length (ctx_json |> member "now" |> to_string) >= 20);

  (* 8. Guard rails for start/signal/cancel and step-name validation. *)
  let _guards =
    Tx.transaction pool (fun tx ->
        (match Wf.start tx simple_wf ~idempotency_key:"" "x" with
        | Error _ -> ()
        | Ok _ -> Alcotest.fail "empty idempotency key accepted");
        (match
           Wf.signal tx ~run_id:"missing-run" ~event_name:"e"
             ~codec:Wf.Codec.string "v"
         with
        | Error `Run_not_found -> ()
        | _ -> Alcotest.fail "signal accepted missing run");
        (match
           Wf.signal tx ~run_id:run_id_1 ~event_name:"e" ~codec:Wf.Codec.string
             "v"
         with
        | Error (`Run_terminal _) -> ()
        | _ -> Alcotest.fail "signal accepted terminal run");
        (match Wf.cancel tx ~run_id:"missing-run" () with
        | Error `Run_not_found -> ()
        | _ -> Alcotest.fail "cancel accepted missing run");
        (match Wf.cancel tx ~run_id:run_id_1 () with
        | Error (`Already_terminal _) -> ()
        | _ -> Alcotest.fail "cancel accepted terminal run");
        Ok ())
  in
  let guard_wf =
    Wf.define ~name:("guard." ^ label) ~version:1 ~input:Wf.Codec.unit
      ~output:Wf.Codec.string
      ~run:(fun ctx () ->
        (try
           ignore
             (Wf.Step.run ctx ~name:"same" ~codec:Wf.Codec.string (fun () ->
                  Ok "one"));
           ignore
             (Wf.Step.run ctx ~name:"same" ~codec:Wf.Codec.string (fun () ->
                  Ok "two"));
           Alcotest.fail "duplicate step name accepted"
         with Invalid_argument _ -> ());
        (try
           ignore
             (Wf.Step.run ctx ~name:"Bad Name" ~codec:Wf.Codec.string (fun () ->
                  Ok "bad"));
           Alcotest.fail "invalid step name accepted"
         with Invalid_argument _ -> ());
        "guards")
      ()
  in
  Wf.Registry.register wf_reg guard_wf;
  let guard_id =
    Result.get_ok
      (Tx.transaction pool (fun tx ->
           match
             Result.get_ok (Wf.start tx guard_wf ~idempotency_key:"guard-1" ())
           with
           | Wf.Started r | Wf.Already_started r -> Ok r.id))
  in
  run_worker_until ~sw ~clock ~pool ~jobs_registry:jobs_reg ~timeout_s:5.0
    ~predicate:(fun () ->
      match Ws.find_run pool ~id:guard_id with
      | Some r -> r.status = Ws.Completed
      | None -> false);
  let r_guard = Option.get (Ws.find_run pool ~id:guard_id) in
  Alcotest.(check (option string))
    "guard workflow output" (Some {|"guards"|}) r_guard.output_json

let test_sqlite () =
  skip_unless_sqlite_returning ();
  let combined = build_combined_migrations_dir () in
  let db_dir = mk_temp_dir "camavel_wf_sq" in
  let uri =
    Uri.of_string ("sqlite3://" ^ Filename.concat db_dir "wf.sqlite3")
  in
  let mig_cfg =
    { Camavel_migrations.Runner.default_config with migrations_dir = combined }
  in
  Fun.protect
    ~finally:(fun () ->
      rm_rf combined;
      rm_rf db_dir)
    (fun () ->
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let stdenv = (env :> Caqti_eio.stdenv) in
      ignore
        (Result.get_ok
           (Camavel_migrations.Runner.up ~sw ~env:stdenv ~database_url:uri
              ~config:mig_cfg));
      let clock = Eio.Stdenv.clock env in
      let config = Camavel_db.Pool.default_config uri in
      Camavel_db.Pool.with_pool ~sw ~clock
        ~stdenv:(env :> Eio_unix.Stdenv.base)
        ~config
        (fun pool -> run_suite ~label:"sqlite" ~sw ~clock pool))

let test_postgres () =
  match pg_url_opt () with
  | None -> ()
  | Some base_url ->
      let combined = build_combined_migrations_dir () in
      let base_uri = Uri.of_string base_url in
      let admin_conninfo = Camavel_db.Pool.Admin.pg_conninfo_of_uri base_uri in
      let db_name =
        Printf.sprintf "camavel_wf_%d_%d" (Unix.getpid ())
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
          Eio_main.run @@ fun env ->
          Eio.Switch.run @@ fun sw ->
          let stdenv = (env :> Caqti_eio.stdenv) in
          ignore
            (Result.get_ok
               (Camavel_migrations.Runner.up ~sw ~env:stdenv ~database_url:uri
                  ~config:mig_cfg));
          let clock = Eio.Stdenv.clock env in
          let config = Camavel_db.Pool.default_config uri in
          Camavel_db.Pool.with_pool ~sw ~clock
            ~stdenv:(env :> Eio_unix.Stdenv.base)
            ~config
            (fun pool -> run_suite ~label:"pg" ~sw ~clock pool))

let test_workflow_codecs_and_validation () =
  let check_encode label codec value expected =
    Alcotest.(check string)
      label
      (Yojson.Safe.to_string expected)
      (Yojson.Safe.to_string (Wf.For_tests.encode codec value))
  in
  check_encode "unit encode" Wf.Codec.unit () `Null;
  (match Wf.For_tests.decode Wf.Codec.unit `Null with
  | Ok () -> ()
  | Error msg -> Alcotest.fail ("unit decode failed: " ^ msg));
  (match Wf.For_tests.decode Wf.Codec.unit (`Bool true) with
  | Error msg ->
      Alcotest.(check bool) "unit rejects non-null" true (String.length msg > 0)
  | Ok () -> Alcotest.fail "unit accepted a non-null value");

  check_encode "string encode" Wf.Codec.string "hello" (`String "hello");
  (match Wf.For_tests.decode Wf.Codec.string (`String "hello") with
  | Ok "hello" -> ()
  | _ -> Alcotest.fail "string roundtrip failed");
  (match Wf.For_tests.decode Wf.Codec.string (`Int 1) with
  | Error msg ->
      Alcotest.(check bool)
        "string rejects non-string" true
        (String.length msg > 0)
  | Ok _ -> Alcotest.fail "string accepted an integer");

  check_encode "int encode" Wf.Codec.int 42 (`Int 42);
  (match Wf.For_tests.decode Wf.Codec.int (`Int 42) with
  | Ok 42 -> ()
  | _ -> Alcotest.fail "int roundtrip failed");
  (match Wf.For_tests.decode Wf.Codec.int (`String "42") with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "int accepted a string");

  check_encode "int64 encode" Wf.Codec.int64 9007199254740993L
    (`String "9007199254740993");
  (match Wf.For_tests.decode Wf.Codec.int64 (`String "42") with
  | Ok 42L -> ()
  | _ -> Alcotest.fail "int64 string decode failed");
  (match Wf.For_tests.decode Wf.Codec.int64 (`Int 42) with
  | Ok 42L -> ()
  | _ -> Alcotest.fail "int64 int decode failed");
  (match Wf.For_tests.decode Wf.Codec.int64 (`Intlit "42") with
  | Ok 42L -> ()
  | _ -> Alcotest.fail "int64 intlit decode failed");
  List.iter
    (fun json ->
      match Wf.For_tests.decode Wf.Codec.int64 json with
      | Error _ -> ()
      | Ok _ -> Alcotest.fail "int64 accepted an invalid value")
    [ `String "nope"; `Intlit "nope"; `Bool true ];

  check_encode "bool encode" Wf.Codec.bool true (`Bool true);
  (match Wf.For_tests.decode Wf.Codec.bool (`Bool false) with
  | Ok false -> ()
  | _ -> Alcotest.fail "bool roundtrip failed");
  (match Wf.For_tests.decode Wf.Codec.bool (`Int 0) with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "bool accepted an integer");

  let yojson_value = `Assoc [ ("nested", `List [ `Int 1; `Bool true ]) ] in
  check_encode "yojson passthrough encode" Wf.Codec.yojson yojson_value
    yojson_value;
  (match Wf.For_tests.decode Wf.Codec.yojson yojson_value with
  | Ok v ->
      Alcotest.(check string)
        "yojson passthrough decode"
        (Yojson.Safe.to_string yojson_value)
        (Yojson.Safe.to_string v)
  | Error msg -> Alcotest.fail ("yojson decode failed: " ^ msg));

  let custom =
    Wf.Codec.make
      ~encode:(fun n -> `Int (n * 2))
      ~decode:(function `Int n -> Ok (n / 2) | _ -> Error "expected int")
  in
  check_encode "custom encode" custom 21 (`Int 42);
  (match Wf.For_tests.decode custom (`Int 42) with
  | Ok 21 -> ()
  | _ -> Alcotest.fail "custom decode failed");

  let contract_codec = Wf.Codec.of_contract Camavel_shared.Contract.string in
  check_encode "contract codec encode" contract_codec "hello" (`String "hello");
  (match Wf.For_tests.decode contract_codec (`String "hello") with
  | Ok "hello" -> ()
  | _ -> Alcotest.fail "contract codec roundtrip failed");
  (match Wf.For_tests.decode contract_codec (`Int 1) with
  | Error msg ->
      Alcotest.(check bool)
        "contract codec error has JSON path" true
        (String.length msg > 0 && msg.[0] = '$')
  | Ok _ -> Alcotest.fail "contract codec accepted an integer");

  Alcotest.(check int) "Retry.once max_attempts" 1 Wf.Retry.once.max_attempts;
  Alcotest.(check int)
    "Retry.default max_attempts" 3 Wf.Retry.default.max_attempts;
  Alcotest.(check int)
    "Retry.make default max_attempts" 3 (Wf.Retry.make ()).max_attempts;
  Alcotest.(check int)
    "Retry.make override max_attempts" 5
    (Wf.Retry.make ~max_attempts:5 ()).max_attempts;
  let backoff = Camavel_db.Jobs.Fixed 2.0 in
  Alcotest.(check bool)
    "Retry.make override backoff" true
    ((Wf.Retry.make ~backoff ()).backoff = backoff);
  (try
     ignore (Wf.Retry.make ~max_attempts:0 ());
     Alcotest.fail "Retry.make accepted max_attempts=0"
   with Invalid_argument _ -> ());

  let run _ctx () = () in
  let valid_spec =
    Wf.define ~name:"orders.fulfill" ~version:3 ~queue:"mail" ~lease_s:12.5
      ~input:Wf.Codec.unit ~output:Wf.Codec.unit ~run ()
  in
  Alcotest.(check string) "spec name" "orders.fulfill" (Wf.spec_name valid_spec);
  Alcotest.(check int) "spec version" 3 (Wf.spec_version valid_spec);
  Alcotest.(check string) "spec queue" "mail" (Wf.spec_queue valid_spec);

  let raises_invalid label f =
    match f () with
    | _ -> Alcotest.fail (label ^ " was accepted")
    | exception Invalid_argument _ -> ()
  in
  raises_invalid "uppercase workflow name" (fun () ->
      Wf.define ~name:"Orders" ~version:1 ~input:Wf.Codec.unit
        ~output:Wf.Codec.unit ~run ());
  raises_invalid "empty workflow name" (fun () ->
      Wf.define ~name:"" ~version:1 ~input:Wf.Codec.unit ~output:Wf.Codec.unit
        ~run ());
  raises_invalid "workflow name starting with dash" (fun () ->
      Wf.define ~name:"-orders" ~version:1 ~input:Wf.Codec.unit
        ~output:Wf.Codec.unit ~run ());
  raises_invalid "workflow name with slash" (fun () ->
      Wf.define ~name:"orders/fulfill" ~version:1 ~input:Wf.Codec.unit
        ~output:Wf.Codec.unit ~run ());
  raises_invalid "zero workflow version" (fun () ->
      Wf.define ~name:"orders.fulfill" ~version:0 ~input:Wf.Codec.unit
        ~output:Wf.Codec.unit ~run ());
  raises_invalid "zero lease" (fun () ->
      Wf.define ~name:"orders.fulfill" ~version:1 ~lease_s:0.0
        ~input:Wf.Codec.unit ~output:Wf.Codec.unit ~run ());
  raises_invalid "non-finite lease" (fun () ->
      Wf.define ~name:"orders.fulfill" ~version:1 ~lease_s:Float.nan
        ~input:Wf.Codec.unit ~output:Wf.Codec.unit ~run ());
  raises_invalid "invalid queue name" (fun () ->
      Wf.define ~name:"orders.fulfill" ~version:1 ~queue:"Mail Box"
        ~input:Wf.Codec.unit ~output:Wf.Codec.unit ~run ());

  Alcotest.(check string)
    "tick job name" "camavel.workflow.tick" Wf.tick_job_name;
  let registry = Wf.Registry.create () in
  Wf.Registry.register registry valid_spec;
  Wf.Registry.register registry
    (Wf.define ~name:"orders.fulfill" ~version:4 ~input:Wf.Codec.unit
       ~output:Wf.Codec.unit ~run ());
  Wf.Registry.register registry
    (Wf.define ~name:"billing.charge" ~version:1 ~input:Wf.Codec.unit
       ~output:Wf.Codec.unit ~run ());
  Alcotest.(check (list (pair string int)))
    "registry names are sorted"
    [ ("billing.charge", 1); ("orders.fulfill", 3); ("orders.fulfill", 4) ]
    (Wf.Registry.names registry)

let () =
  Random.self_init ();
  Alcotest.run "Camavel.Workflow"
    [
      ( "dual_dialect",
        [
          Alcotest.test_case "SQLite 3 workflows, sleep, wait_event, trace"
            `Quick test_sqlite;
          Alcotest.test_case "PostgreSQL 16 workflows, sleep, wait_event, trace"
            `Quick test_postgres;
        ] );
      ( "codecs_and_validation",
        [
          Alcotest.test_case
            "codec roundtrips, retry defaults, define validation, registry"
            `Quick test_workflow_codecs_and_validation;
        ] );
    ]
