(* Comprehensive dual-dialect tests for Camavel_db.Pg_listener, Jobs upcasters,
   compute_backoff_s, Failed_jobs, and Camavel_db.Worker. *)

let migrations_dir () =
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

let count_jobs_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64)
    ~oneshot:true "SELECT COUNT(*) FROM jobs"

let count_failed_jobs_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64)
    ~oneshot:true "SELECT COUNT(*) FROM failed_jobs"

let insert_raw_job_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(t5 string string int32 string int32) ->! Caqti_type.int64)
    ~oneshot:true
    "INSERT INTO jobs (queue, job_name, payload_version, payload, \
     max_attempts) VALUES (?, ?, ?, ?::jsonb, ?) RETURNING id"

let insert_raw_job_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t5 string string int32 string int32) ->! Caqti_type.int64)
    ~oneshot:true
    "INSERT INTO jobs (queue, job_name, payload_version, payload, \
     max_attempts) VALUES (?, ?, ?, ?, ?) RETURNING id"

let insert_raw_job ?(notify = true) pool ~queue ~job_name ~payload_version
    ~payload_json ~max_attempts =
  Result.get_ok
    (Camavel_db.Tx.transaction pool (fun tx ->
         let req =
           match Camavel_db.Tx.dialect tx with
           | Camavel_db.Dialect.Postgres -> insert_raw_job_pg_req
           | Camavel_db.Dialect.Sqlite -> insert_raw_job_sqlite_req
         in
         let id =
           Camavel_db.Query.find ~name:"test.insert_raw_job" tx req
             ( queue,
               job_name,
               Int32.of_int payload_version,
               payload_json,
               Int32.of_int max_attempts )
         in
         if notify then
           Camavel_db.Query.notify tx ~channel:"camavel_jobs" ~payload:queue;
         Ok id))

let steal_lease_pg_req =
  Caqti_request.Infix.(Caqti_type.(t2 string int64) ->. Caqti_type.unit)
    ~oneshot:true
    "UPDATE jobs SET leased_by = ?, leased_until = now() + interval '60 \
     seconds' WHERE id = ?"

let steal_lease_sqlite_req =
  Caqti_request.Infix.(Caqti_type.(t2 string int64) ->. Caqti_type.unit)
    ~oneshot:true
    "UPDATE jobs SET leased_by = ?, leased_until = '2099-01-01T00:00:00.000Z' \
     WHERE id = ?"

let get_leased_by_req =
  Caqti_request.Infix.(Caqti_type.int64 ->? Caqti_type.(option string))
    ~oneshot:true "SELECT leased_by FROM jobs WHERE id = ?"

let make_string_spec ?(queue = "default") ?(max_attempts = 3) ?(lease_s = 30.0)
    ?(backoff = Camavel_db.Jobs.Fixed 0.05) ~name handler =
  Camavel_db.Jobs.make_spec ~name ~queue ~max_attempts ~lease_s ~backoff
    ~contract:Camavel_shared.Contract.string
    ~encode_json:(fun s -> `Assoc [ ("v", `String s) ])
    ~decode_json:(function
      | `Assoc [ ("v", `String s) ] -> Ok s | _ -> Error "expected {v: string}")
    ~handler ()

(* -------------------------------------------------------------------------- *)
(* Pg_listen_wakeup_and_isolation                                             *)
(* -------------------------------------------------------------------------- *)

let test_pg_listen_wakeup_and_isolation () =
  Camavel_test.Db_harness.skip_unless_postgres ();
  let mdir = migrations_dir () in
  let worker_id =
    Printf.sprintf "listen_iso_%d_%d" (Unix.getpid ())
      (int_of_float (Unix.gettimeofday () *. 1000.0) mod 100_000)
  in
  let listener_app_name = "camavel_listener_" ^ worker_id in
  let captured_admin = ref "" in
  Camavel_test.Db_harness.with_postgres_pool ~max_size:6 ~migrations_dir:mdir
    (fun pool uri ->
      let admin_conninfo =
        Uri.remove_query_param uri "options"
        |> Camavel_db.Pool.Admin.pg_conninfo_of_uri
      in
      captured_admin := admin_conninfo;
      (* Warm up pooled connection so timing measures LISTEN wakeup only. *)
      ignore
        (Camavel_db.Query.On_pool.find ~name:"test.warmup" pool count_jobs_req
           ());
      let clock = Camavel_db.Pool.Internal.clock pool in
      let ready_p, ready_u = Eio.Promise.create () in
      let handled_at = ref 0.0 in
      let spec =
        make_string_spec ~name:"test.listen_wake" (fun _pool _v ->
            handled_at := Unix.gettimeofday ();
            Ok ())
      in
      let reg = Camavel_db.Jobs.Registry.create () in
      Camavel_db.Jobs.Registry.register reg spec;
      let cfg =
        Camavel_db.Worker.default_config ~worker_id ~queues:[ "default" ]
          ~concurrency:1 ~max_jobs:1 ~poll_interval_s:10.0
          ~enable_pg_listen:true ~listen_uri:uri
          ~on_ready:(fun () ->
            if not (Eio.Promise.is_resolved ready_p) then
              Eio.Promise.resolve ready_u ())
          Camavel_db.Dialect.Postgres
      in
      let summary_ref = ref None in
      let enqueue_at = ref 0.0 in
      Eio.Switch.run (fun sw ->
          let worker_fiber =
            Eio.Fiber.fork_promise ~sw (fun () ->
                Camavel_db.Worker.run ~sw ~clock ~pool ~registry:reg ~config:cfg
                  ())
          in
          Eio.Promise.await ready_p;
          (match
             Camavel_db.Pool.Admin.pg_count_backends ~conninfo:admin_conninfo
               ~application_name:listener_app_name
           with
          | Ok cnt ->
              Alcotest.(check int) "exactly 1 dedicated listener backend" 1 cnt
          | Error msg -> Alcotest.fail ("pg_count_backends failed: " ^ msg));
          (* Brief settle so worker slot is parked on wakeup_cond *)
          Eio.Time.sleep clock 0.02;
          enqueue_at := Unix.gettimeofday ();
          ignore
            (Result.get_ok
               (Camavel_db.Tx.transaction pool (fun tx ->
                    Ok (Camavel_db.Jobs.enqueue tx spec "wake-fast"))));
          match Eio.Promise.await worker_fiber with
          | Ok s -> summary_ref := Some s
          | Error exn -> raise exn);
      let s = Option.get !summary_ref in
      let latency_ms = (!handled_at -. !enqueue_at) *. 1000.0 in
      Printf.printf "LISTEN wakeup latency: %.2f ms (listen_wakeups=%d)\n%!"
        latency_ms s.listen_wakeups;
      Alcotest.(check bool) "listen_enabled = true" true s.listen_enabled;
      Alcotest.(check int) "succeeded = 1" 1 s.succeeded;
      Alcotest.(check bool) "listen_wakeups >= 1" true (s.listen_wakeups >= 1);
      let max_latency_ms =
        match Sys.getenv_opt "CI" with
        | Some "true" | Some "1" -> 250.0
        | _ -> 50.0
      in
      Alcotest.(check bool)
        (Printf.sprintf "wakeup latency %.2f ms < %.0f ms" latency_ms
           max_latency_ms)
        true
        (latency_ms < max_latency_ms));
  match
    Camavel_db.Pool.Admin.pg_count_backends ~conninfo:!captured_admin
      ~application_name:listener_app_name
  with
  | Ok cnt ->
      Alcotest.(check int) "zero leaked listener backends after shutdown" 0 cnt
  | Error msg -> Alcotest.fail ("pg_count_backends teardown error: " ^ msg)

(* -------------------------------------------------------------------------- *)
(* Pg_listener_auto_reconnect                                                 *)
(* -------------------------------------------------------------------------- *)

let test_pg_listener_auto_reconnect () =
  Camavel_test.Db_harness.skip_unless_postgres ();
  let mdir = migrations_dir () in
  let worker_id =
    Printf.sprintf "listen_reconn_%d_%d" (Unix.getpid ())
      (int_of_float (Unix.gettimeofday () *. 1000.0) mod 100_000)
  in
  (* NOTIFY reaches every test that uses this database. A queue of its own keeps
     their jobs from waking this worker. *)
  let queue = worker_id in
  let listener_app_name = "camavel_listener_" ^ worker_id in
  let captured_admin = ref "" in
  Camavel_test.Db_harness.with_postgres_pool ~max_size:6 ~migrations_dir:mdir
    (fun pool uri ->
      let admin_conninfo =
        Uri.remove_query_param uri "options"
        |> Camavel_db.Pool.Admin.pg_conninfo_of_uri
      in
      captured_admin := admin_conninfo;
      let clock = Camavel_db.Pool.Internal.clock pool in
      let ready_p, ready_u = Eio.Promise.create () in
      let idle_p, idle_u = Eio.Promise.create () in
      let recovered_p, recovered_u = Eio.Promise.create () in
      let stop_p, stop_u = Eio.Promise.create () in
      let warmup_finished = ref false in
      let seen = ref [] in
      let spec =
        make_string_spec ~queue ~name:"test.reconnect_job" (fun _pool v ->
            seen := v :: !seen;
            if
              String.equal v "recovered-after-drop"
              && not (Eio.Promise.is_resolved recovered_p)
            then Eio.Promise.resolve recovered_u ();
            Ok ())
      in
      (* The slot is idle after the first claim that follows the warm-up job. *)
      let observe_claim (event : Camavel_db.Observer.query_event) =
        if
          !warmup_finished
          && String.equal event.query_name "Camavel_db.Jobs.claim_next_pg"
          && not (Eio.Promise.is_resolved idle_p)
        then Eio.Promise.resolve idle_u ()
      in
      let reg = Camavel_db.Jobs.Registry.create () in
      Camavel_db.Jobs.Registry.register reg spec;
      let cfg =
        Camavel_db.Worker.default_config ~worker_id ~queues:[ queue ]
          ~concurrency:1 ~poll_interval_s:120.0 ~enable_pg_listen:true
          ~listen_uri:uri
          ~on_job_event:(fun _ -> warmup_finished := true)
          ~on_ready:(fun () ->
            if not (Eio.Promise.is_resolved ready_p) then
              Eio.Promise.resolve ready_u ())
          Camavel_db.Dialect.Postgres
      in
      let summary_ref = ref None in
      Eio.Switch.run (fun sw ->
          let worker_fiber =
            Eio.Fiber.fork_promise ~sw (fun () ->
                Camavel_db.Observer.with_observer observe_claim (fun () ->
                    Camavel_db.Worker.run ~stop:stop_p ~sw ~clock ~pool
                      ~registry:reg ~config:cfg ()))
          in
          Eio.Promise.await ready_p;
          ignore
            (Result.get_ok
               (Camavel_db.Tx.transaction pool (fun tx ->
                    Ok (Camavel_db.Jobs.enqueue tx spec "warmup-before-drop"))));
          let within label f =
            match Eio.Time.with_timeout clock 30.0 (fun () -> Ok (f ())) with
            | Ok value -> value
            | Error `Timeout -> Alcotest.fail ("Timed out waiting for " ^ label)
          in
          within "an idle worker slot" (fun () -> Eio.Promise.await idle_p);
          (* Commit the next job without a NOTIFY, as if its notification was
             lost. The poll timer is too slow to find it, so only the sweep
             after a reconnection can. *)
          ignore
            (insert_raw_job ~notify:false pool ~queue
               ~job_name:"test.reconnect_job" ~payload_version:1
               ~payload_json:{|{"v":"recovered-after-drop"}|} ~max_attempts:3);
          (* Wait for the old backend to exit, so that the later query can only
             count its replacement. *)
          let term_sql =
            Printf.sprintf
              "SELECT count(*) FILTER (WHERE pg_terminate_backend(pid, \
               2000))::int FROM pg_stat_activity WHERE application_name = '%s' \
               AND pid <> pg_backend_pid()"
              listener_app_name
          in
          let killed =
            match
              Camavel_db.Pool.Admin.pg_query_int ~conninfo:admin_conninfo
                term_sql
            with
            | Ok n -> n
            | Error msg -> Alcotest.fail ("pg_terminate_backend failed: " ^ msg)
          in
          Alcotest.(check int) "terminated 1 listener backend" 1 killed;
          within "the job after the reconnection" (fun () ->
              Eio.Promise.await recovered_p);
          (* A late wakeup can run the job before the reconnection. Stop the
             worker only after the new backend has run LISTEN. *)
          let listening_sql =
            Printf.sprintf
              "SELECT count(*)::int FROM pg_stat_activity WHERE \
               application_name = '%s' AND state = 'idle' AND query <> ''"
              listener_app_name
          in
          within "the new listener connection" (fun () ->
              let rec wait () =
                match
                  Camavel_db.Pool.Admin.pg_query_int ~conninfo:admin_conninfo
                    listening_sql
                with
                | Ok 1 -> ()
                | Ok _ ->
                    Eio.Time.sleep clock 0.02;
                    wait ()
                | Error msg -> Alcotest.fail ("pg_stat_activity failed: " ^ msg)
              in
              wait ());
          Eio.Promise.resolve stop_u ();
          summary_ref :=
            Some
              (within "the worker to stop" (fun () ->
                   Eio.Promise.await_exn worker_fiber)));
      let s = Option.get !summary_ref in
      Printf.printf "Auto-reconnect summary: reconnects=%d succeeded=%d\n%!"
        s.listen_reconnects s.succeeded;
      Alcotest.(check int) "succeeded = 2" 2 s.succeeded;
      Alcotest.(check bool)
        "listen_reconnects >= 1" true (s.listen_reconnects >= 1);
      Alcotest.(check (list string))
        "job processed after reconnect"
        [ "warmup-before-drop"; "recovered-after-drop" ]
        (List.rev !seen));
  match
    Camavel_db.Pool.Admin.pg_count_backends ~conninfo:!captured_admin
      ~application_name:listener_app_name
  with
  | Ok cnt ->
      Alcotest.(check int) "zero leaked listener backends after reconnect" 0 cnt
  | Error msg -> Alcotest.fail ("pg_count_backends teardown error: " ^ msg)

(* -------------------------------------------------------------------------- *)
(* Multi_worker_claim_race_dual_db                                            *)
(* -------------------------------------------------------------------------- *)

let run_multi_worker_race dialect pool uri =
  let clock = Camavel_db.Pool.Internal.clock pool in
  let total_jobs = 100 in
  let remaining = Atomic.make total_jobs in
  let counts_mu = Eio.Mutex.create () in
  let exec_counts : (string, int) Hashtbl.t = Hashtbl.create 128 in
  let stop_p, stop_u = Eio.Promise.create () in
  let stop_resolved = Atomic.make false in
  let spec =
    make_string_spec ~name:"test.race_job" (fun _pool payload ->
        Eio.Mutex.use_rw ~protect:true counts_mu (fun () ->
            let cur =
              Option.value (Hashtbl.find_opt exec_counts payload) ~default:0
            in
            Hashtbl.replace exec_counts payload (cur + 1));
        if Atomic.fetch_and_add remaining (-1) = 1 then
          if Atomic.compare_and_set stop_resolved false true then
            Eio.Promise.resolve stop_u ();
        Ok ())
  in
  let reg = Camavel_db.Jobs.Registry.create () in
  Camavel_db.Jobs.Registry.register reg spec;
  ignore
    (Result.get_ok
       (Camavel_db.Tx.transaction pool (fun tx ->
            for i = 0 to total_jobs - 1 do
              ignore
                (Camavel_db.Jobs.enqueue tx spec (Printf.sprintf "item-%03d" i))
            done;
            Ok ())));
  let summaries = ref [] in
  let summaries_mu = Eio.Mutex.create () in
  Eio.Switch.run (fun sw ->
      for w = 1 to 4 do
        Eio.Fiber.fork ~sw (fun () ->
            let cfg =
              Camavel_db.Worker.default_config
                ~worker_id:(Printf.sprintf "race-w%d" w)
                ~queues:[ "default" ] ~concurrency:4 ~poll_interval_s:0.05
                ~enable_pg_listen:(dialect = Camavel_db.Dialect.Postgres)
                ~listen_uri:uri dialect
            in
            let s =
              Camavel_db.Worker.run ~sw ~clock ~stop:stop_p ~pool ~registry:reg
                ~config:cfg ()
            in
            Eio.Mutex.use_rw ~protect:true summaries_mu (fun () ->
                summaries := s :: !summaries))
      done);
  let total_succeeded =
    List.fold_left
      (fun acc (s : Camavel_db.Worker.summary) -> acc + s.succeeded)
      0 !summaries
  in
  Alcotest.(check int) "total succeeded = 100" total_jobs total_succeeded;
  Alcotest.(check int)
    "100 distinct items executed" total_jobs
    (Hashtbl.length exec_counts);
  Hashtbl.iter
    (fun k c -> Alcotest.(check int) ("exact-once execution for " ^ k) 1 c)
    exec_counts;
  Alcotest.(check int64)
    "0 leftover rows in jobs" 0L
    (Camavel_db.Query.On_pool.find ~name:"test.race_jobs_left" pool
       count_jobs_req ());
  Alcotest.(check int64)
    "0 rows in failed_jobs" 0L
    (Camavel_db.Query.On_pool.find ~name:"test.race_failed_left" pool
       count_failed_jobs_req ())

(* -------------------------------------------------------------------------- *)
(* Heartbeat_and_lease_fencing_dual_db                                        *)
(* -------------------------------------------------------------------------- *)

let run_heartbeat_and_fencing dialect pool uri =
  let clock = Camavel_db.Pool.Internal.clock pool in
  (* Part A: heartbeat renews lease during slow handler, preventing premature theft *)
  let started_p, started_u = Eio.Promise.create () in
  let slow_spec =
    make_string_spec ~name:"test.slow_heartbeat" ~lease_s:0.45 (fun _pool _v ->
        if not (Eio.Promise.is_resolved started_p) then
          Eio.Promise.resolve started_u ();
        Eio.Time.sleep clock 0.95;
        Ok ())
  in
  let reg_a = Camavel_db.Jobs.Registry.create () in
  Camavel_db.Jobs.Registry.register reg_a slow_spec;
  ignore
    (Result.get_ok
       (Camavel_db.Tx.transaction pool (fun tx ->
            Ok (Camavel_db.Jobs.enqueue tx slow_spec "keep-alive"))));
  let cfg_a =
    Camavel_db.Worker.default_config ~worker_id:"hb-owner" ~queues:[ "default" ]
      ~concurrency:1 ~max_jobs:1 ~default_lease_s:0.45 ~poll_interval_s:0.05
      ~enable_pg_listen:false ~listen_uri:uri dialect
  in
  let thief_claim = ref None in
  let summary_a =
    Eio.Switch.run (fun sw ->
        let w_fiber =
          Eio.Fiber.fork_promise ~sw (fun () ->
              Camavel_db.Worker.run ~sw ~clock ~pool ~registry:reg_a
                ~config:cfg_a ())
        in
        Eio.Promise.await started_p;
        (* Wait past initial 0.45s lease; heartbeat must have renewed leased_until *)
        Eio.Time.sleep clock 0.65;
        thief_claim :=
          Camavel_db.Jobs.claim_next pool ~worker_id:"hb-thief"
            ~queues:[ "default" ] ~lease_s:30.0;
        match Eio.Promise.await w_fiber with
        | Ok s -> s
        | Error exn -> raise exn)
  in
  Alcotest.(check bool)
    "peer worker cannot steal renewed lease" true (!thief_claim = None);
  Alcotest.(check int) "heartbeat job succeeded" 1 summary_a.succeeded;
  Alcotest.(check bool)
    "lease_renewals >= 2" true
    (summary_a.lease_renewals >= 2);

  (* Part B: fenced lease loss cancels stalled zombie handler cleanly *)
  let zombie_started_p, zombie_started_u = Eio.Promise.create () in
  let zombie_cancelled = Atomic.make false in
  let zombie_spec =
    make_string_spec ~name:"test.zombie_fenced" ~lease_s:0.30 (fun _pool _v ->
        if not (Eio.Promise.is_resolved zombie_started_p) then
          Eio.Promise.resolve zombie_started_u ();
        try
          let never_p, _ = Eio.Promise.create () in
          Eio.Promise.await never_p;
          Ok ()
        with Eio.Cancel.Cancelled _ as exn ->
          Atomic.set zombie_cancelled true;
          raise exn)
  in
  let reg_b = Camavel_db.Jobs.Registry.create () in
  Camavel_db.Jobs.Registry.register reg_b zombie_spec;
  let zombie_job_id =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Ok (Camavel_db.Jobs.enqueue tx zombie_spec "stalled")))
  in
  let outcomes = ref [] in
  let cfg_b =
    Camavel_db.Worker.default_config ~worker_id:"zombie-w" ~queues:[ "default" ]
      ~concurrency:1 ~max_jobs:1 ~default_lease_s:0.30 ~poll_interval_s:0.05
      ~enable_pg_listen:false ~listen_uri:uri
      ~on_job_event:(fun ev -> outcomes := ev.outcome :: !outcomes)
      dialect
  in
  let summary_b =
    Eio.Switch.run (fun sw ->
        let w_fiber =
          Eio.Fiber.fork_promise ~sw (fun () ->
              Camavel_db.Worker.run ~sw ~clock ~pool ~registry:reg_b
                ~config:cfg_b ())
        in
        Eio.Promise.await zombie_started_p;
        (* Simulate peer reclaiming the row *)
        let steal_req =
          match dialect with
          | Camavel_db.Dialect.Postgres -> steal_lease_pg_req
          | Camavel_db.Dialect.Sqlite -> steal_lease_sqlite_req
        in
        Camavel_db.Query.On_pool.exec ~name:"test.steal_lease" pool steal_req
          ("peer-reclaimer", zombie_job_id);
        match
          Eio.Time.with_timeout clock 3.0 (fun () ->
              match Eio.Promise.await w_fiber with
              | Ok s -> Ok s
              | Error exn -> raise exn)
        with
        | Ok s -> s
        | Error `Timeout ->
            Alcotest.fail "Zombie handler was not cancelled after lease loss")
  in
  Alcotest.(check bool)
    "zombie handler observed cancellation" true
    (Atomic.get zombie_cancelled);
  Alcotest.(check int) "zombie did not succeed" 0 summary_b.succeeded;
  Alcotest.(check bool)
    "Lease_lost event recorded" true
    (List.mem Camavel_db.Worker.Lease_lost !outcomes);
  Alcotest.(check bool)
    "fenced complete rejects zombie" false
    (Camavel_db.Jobs.complete pool ~job_id:zombie_job_id ~worker_id:"zombie-w");
  let owner_after =
    Camavel_db.Query.On_pool.find_opt ~name:"test.check_owner" pool
      get_leased_by_req zombie_job_id
    |> Option.join
  in
  Alcotest.(check (option string))
    "row remains owned by peer-reclaimer" (Some "peer-reclaimer") owner_after

(* -------------------------------------------------------------------------- *)
(* Payload_upcaster_chain_dual_db                                             *)
(* -------------------------------------------------------------------------- *)

type v3_payload = { title : string; priority : int; tag : string }

let v3_contract : v3_payload Camavel_shared.Contract.t =
  let open Camavel_shared.Contract in
  object_ ~name:"V3Payload"
    (Obj.make (fun title priority tag ->
         {
           title;
           priority =
             Int32.to_int (Camavel_shared.Ids.Int32_count.to_int32 priority);
           tag;
         })
    |> Obj.field "title" string (fun p -> p.title)
    |> Obj.field "priority" int32_count (fun p ->
        Result.get_ok
          (Camavel_shared.Ids.Int32_count.of_int32 (Int32.of_int p.priority)))
    |> Obj.field "tag" string (fun p -> p.tag))

let v1_to_v2 = function
  | `Assoc fields ->
      if List.mem_assoc "priority" fields then Ok (`Assoc fields)
      else Ok (`Assoc (("priority", `Int 1) :: fields))
  | _ -> Error "v1 payload must be an object"

let v2_to_v3 = function
  | `Assoc fields ->
      if List.mem_assoc "tag" fields then Ok (`Assoc fields)
      else Ok (`Assoc (("tag", `String "migrated") :: fields))
  | _ -> Error "v2 payload must be an object"

let decode_v3_json json =
  let open Yojson.Safe.Util in
  try
    let title = member "title" json |> to_string in
    let priority = member "priority" json |> to_int in
    let tag = member "tag" json |> to_string in
    Ok { title; priority; tag }
  with exn -> Error (Printexc.to_string exn)

let encode_v3_json (p : v3_payload) =
  `Assoc
    [
      ("title", `String p.title);
      ("priority", `Int p.priority);
      ("tag", `String p.tag);
    ]

let test_upcaster_registration_validation () =
  let make_bad upcasters =
    Camavel_db.Jobs.make_spec ~name:"test.bad_upcasters" ~payload_version:3
      ~upcasters ~contract:v3_contract ~encode_json:encode_v3_json
      ~decode_json:decode_v3_json
      ~handler:(fun _ _ -> Ok ())
      ()
  in
  (* Duplicate version *)
  (match make_bad [ (1, v1_to_v2); (1, v1_to_v2) ] with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "Expected Invalid_argument for duplicate upcaster");
  (* Version 0 out of range *)
  (match make_bad [ (0, v1_to_v2) ] with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "Expected Invalid_argument for version 0 upcaster");
  (* Version >= payload_version out of range *)
  match make_bad [ (3, v2_to_v3) ] with
  | exception Invalid_argument _ -> ()
  | _ ->
      Alcotest.fail
        "Expected Invalid_argument for version >= payload_version upcaster"

let run_upcaster_chain dialect pool uri =
  let clock = Camavel_db.Pool.Internal.clock pool in
  let mu = Eio.Mutex.create () in
  let decoded : v3_payload list ref = ref [] in
  let spec =
    Camavel_db.Jobs.make_spec ~name:"test.upcast_v3" ~queue:"default"
      ~payload_version:3
      ~upcasters:[ (1, v1_to_v2); (2, v2_to_v3) ]
      ~contract:v3_contract ~encode_json:encode_v3_json
      ~decode_json:decode_v3_json
      ~handler:(fun _pool p ->
        Eio.Mutex.use_rw ~protect:true mu (fun () -> decoded := p :: !decoded);
        Ok ())
      ()
  in
  let reg = Camavel_db.Jobs.Registry.create () in
  Camavel_db.Jobs.Registry.register reg spec;
  ignore
    (insert_raw_job pool ~queue:"default" ~job_name:"test.upcast_v3"
       ~payload_version:1 ~payload_json:{|{"title":"legacy-v1"}|}
       ~max_attempts:3);
  ignore
    (insert_raw_job pool ~queue:"default" ~job_name:"test.upcast_v3"
       ~payload_version:2 ~payload_json:{|{"title":"mid-v2","priority":2}|}
       ~max_attempts:3);
  ignore
    (Result.get_ok
       (Camavel_db.Tx.transaction pool (fun tx ->
            Ok
              (Camavel_db.Jobs.enqueue tx spec
                 { title = "fresh-v3"; priority = 5; tag = "prod" }))));
  let cfg =
    Camavel_db.Worker.default_config ~worker_id:"upcast-w" ~queues:[ "default" ]
      ~concurrency:2 ~max_jobs:3 ~poll_interval_s:0.05 ~enable_pg_listen:false
      ~listen_uri:uri dialect
  in
  let summary =
    Eio.Switch.run (fun sw ->
        Camavel_db.Worker.run ~sw ~clock ~pool ~registry:reg ~config:cfg ())
  in
  Alcotest.(check int) "3 upcasted jobs succeeded" 3 summary.succeeded;
  Alcotest.(check int) "0 poison archived" 0 summary.poison_archived;
  let sorted = List.sort (fun a b -> String.compare a.title b.title) !decoded in
  let expected =
    [
      { title = "fresh-v3"; priority = 5; tag = "prod" };
      { title = "legacy-v1"; priority = 1; tag = "migrated" };
      { title = "mid-v2"; priority = 2; tag = "migrated" };
    ]
  in
  Alcotest.(check bool)
    "all 3 payloads match expected v3 values" true (sorted = expected)

(* -------------------------------------------------------------------------- *)
(* Backoff_and_dead_letter_dual_db                                            *)
(* -------------------------------------------------------------------------- *)

let test_backoff_qcheck () =
  let prop_fixed =
    QCheck2.Test.make ~count:300
      ~name:"Fixed backoff returns non-negative constant"
      QCheck2.Gen.(pair (float_range 0.0 120.0) (int_range 1 20))
      (fun (s, attempt) ->
        let d = Camavel_db.Jobs.compute_backoff_s (Fixed s) ~attempt in
        Float.abs (d -. s) < 1e-9)
  in
  let prop_exp_jitter =
    QCheck2.Test.make ~count:1000
      ~name:"Exponential equal-jitter stays in [0.5 * exp_s, exp_s]"
      QCheck2.Gen.(
        triple (float_range 0.0 10.0) (float_range 0.0 600.0) (int_range 1 15))
      (fun (base_s, max_s, attempt) ->
        let exp_s =
          Float.min max_s (base_s *. Float.pow 2.0 (float_of_int (attempt - 1)))
        in
        let no_j =
          Camavel_db.Jobs.compute_backoff_s
            (Exponential { base_s; max_s; jitter = false })
            ~attempt
        in
        let with_j =
          Camavel_db.Jobs.compute_backoff_s
            (Exponential { base_s; max_s; jitter = true })
            ~attempt
        in
        Float.abs (no_j -. exp_s) <= 1e-9
        && with_j >= (0.5 *. exp_s) -. 1e-9
        && with_j <= exp_s +. 1e-9)
  in
  QCheck2.Test.check_exn prop_fixed;
  QCheck2.Test.check_exn prop_exp_jitter

let run_backoff_and_dead_letter dialect pool uri =
  let clock = Camavel_db.Pool.Internal.clock pool in
  let transient_calls = Atomic.make 0 in
  let transient_spec =
    make_string_spec ~name:"test.transient_recover" ~max_attempts:3
      ~backoff:(Camavel_db.Jobs.Fixed 0.04) (fun _pool _v ->
        let n = Atomic.fetch_and_add transient_calls 1 + 1 in
        if n = 1 then Error "temporary 503" else Ok ())
  in
  let permanent_spec =
    make_string_spec ~name:"test.permanent_fail" ~max_attempts:3
      ~backoff:(Camavel_db.Jobs.Fixed 0.03) (fun _pool _v ->
        failwith "downstream permanently unreachable")
  in
  let reg = Camavel_db.Jobs.Registry.create () in
  Camavel_db.Jobs.Registry.register reg transient_spec;
  Camavel_db.Jobs.Registry.register reg permanent_spec;
  let perm_job_id =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           ignore (Camavel_db.Jobs.enqueue tx transient_spec "flaky");
           Ok (Camavel_db.Jobs.enqueue tx permanent_spec "doomed")))
  in
  (* Total claims = 2 for transient (fail + succeed) + 3 for permanent (fail + fail + archive) = 5 *)
  let cfg =
    Camavel_db.Worker.default_config ~worker_id:"backoff-w"
      ~queues:[ "default" ] ~concurrency:1 ~max_jobs:5 ~poll_interval_s:0.03
      ~enable_pg_listen:false ~listen_uri:uri dialect
  in
  let summary =
    Eio.Switch.run (fun sw ->
        Camavel_db.Worker.run ~sw ~clock ~pool ~registry:reg ~config:cfg ())
  in
  Alcotest.(check int) "claimed = 5" 5 summary.claimed;
  Alcotest.(check int) "succeeded = 1" 1 summary.succeeded;
  Alcotest.(check int) "retried = 3" 3 summary.retried;
  Alcotest.(check int) "failed_archived = 1" 1 summary.failed_archived;
  Alcotest.(check int64)
    "0 rows remain in jobs" 0L
    (Camavel_db.Query.On_pool.find ~name:"test.dl_jobs" pool count_jobs_req ());
  let failed = Camavel_db.Failed_jobs.list pool () in
  Alcotest.(check int) "1 row in failed_jobs" 1 (List.length failed);
  let f = List.hd failed in
  Alcotest.(check int64) "original_job_id matches" perm_job_id f.original_job_id;
  Alcotest.(check string) "job_name matches" "test.permanent_fail" f.job_name;
  Alcotest.(check bool)
    "last_error records uncaught exception" true
    (String.starts_with ~prefix:"uncaught exception:" f.last_error)

(* -------------------------------------------------------------------------- *)
(* Poison_payload_archival_dual_db                                            *)
(* -------------------------------------------------------------------------- *)

let test_decode_payload_malformed_json () =
  let spec =
    Camavel_db.Jobs.make_spec ~name:"test.json_check" ~payload_version:2
      ~upcasters:[ (1, v1_to_v2) ]
      ~contract:v3_contract ~encode_json:encode_v3_json
      ~decode_json:decode_v3_json
      ~handler:(fun _ _ -> Ok ())
      ()
  in
  match
    Camavel_db.Jobs.decode_payload spec ~stored_version:2
      ~payload_json:"{broken json"
  with
  | Error (Camavel_db.Jobs.Invalid_json _) -> ()
  | _ -> Alcotest.fail "Expected Invalid_json for malformed JSON"

let run_poison_archival dialect pool uri =
  let clock = Camavel_db.Pool.Internal.clock pool in
  let missing_upcaster_spec =
    Camavel_db.Jobs.make_spec ~name:"test.poison_missing_up" ~payload_version:3
      ~upcasters:[ (2, v2_to_v3) ]
      ~contract:v3_contract ~encode_json:encode_v3_json
      ~decode_json:decode_v3_json
      ~handler:(fun _ _ -> Ok ())
      ()
  in
  let failing_upcaster_spec =
    Camavel_db.Jobs.make_spec ~name:"test.poison_failing_up" ~payload_version:2
      ~upcasters:[ (1, fun _ -> Error "corrupt v1 schema") ]
      ~contract:v3_contract ~encode_json:encode_v3_json
      ~decode_json:decode_v3_json
      ~handler:(fun _ _ -> Ok ())
      ()
  in
  let reg = Camavel_db.Jobs.Registry.create () in
  Camavel_db.Jobs.Registry.register reg missing_upcaster_spec;
  Camavel_db.Jobs.Registry.register reg failing_upcaster_spec;
  let id_missing =
    insert_raw_job pool ~queue:"default" ~job_name:"test.poison_missing_up"
      ~payload_version:1 ~payload_json:{|{"title":"needs-v1-upcaster"}|}
      ~max_attempts:5
  in
  let id_failing =
    insert_raw_job pool ~queue:"default" ~job_name:"test.poison_failing_up"
      ~payload_version:1 ~payload_json:{|{"broken":true}|} ~max_attempts:5
  in
  let id_decode =
    insert_raw_job pool ~queue:"default" ~job_name:"test.poison_missing_up"
      ~payload_version:3 ~payload_json:{|{"wrong_field":42}|} ~max_attempts:5
  in
  let id_future =
    insert_raw_job pool ~queue:"default" ~job_name:"test.poison_missing_up"
      ~payload_version:9 ~payload_json:{|{"future":true}|} ~max_attempts:5
  in
  let cfg =
    Camavel_db.Worker.default_config ~worker_id:"poison-w" ~queues:[ "default" ]
      ~concurrency:2 ~max_jobs:4 ~poll_interval_s:0.05 ~enable_pg_listen:false
      ~listen_uri:uri dialect
  in
  let summary =
    Eio.Switch.run (fun sw ->
        Camavel_db.Worker.run ~sw ~clock ~pool ~registry:reg ~config:cfg ())
  in
  Alcotest.(check int) "claimed = 4 (attempt 1 only)" 4 summary.claimed;
  Alcotest.(check int) "poison_archived = 4" 4 summary.poison_archived;
  Alcotest.(check int) "retried = 0 (no retry loop)" 0 summary.retried;
  Alcotest.(check int) "succeeded = 0" 0 summary.succeeded;
  Alcotest.(check int64)
    "0 rows left in jobs" 0L
    (Camavel_db.Query.On_pool.find ~name:"test.poison_jobs" pool count_jobs_req
       ());
  let failed = Camavel_db.Failed_jobs.list pool () in
  Alcotest.(check int) "4 rows archived in failed_jobs" 4 (List.length failed);
  let find_orig orig_id =
    List.find
      (fun (r : Camavel_db.Failed_jobs.failed_record) ->
        r.original_job_id = orig_id)
      failed
  in
  let r_missing = find_orig id_missing in
  let r_failing = find_orig id_failing in
  let r_decode = find_orig id_decode in
  let r_future = find_orig id_future in
  Alcotest.(check int) "missing preserves v1" 1 r_missing.payload_version;
  Alcotest.(check int) "failing preserves v1" 1 r_failing.payload_version;
  Alcotest.(check int) "decode preserves v3" 3 r_decode.payload_version;
  Alcotest.(check int) "future preserves v9" 9 r_future.payload_version;
  Alcotest.(check string)
    "decode preserves payload JSON verbatim"
    (Yojson.Safe.to_string (`Assoc [ ("wrong_field", `Int 42) ]))
    (Yojson.Safe.to_string (Yojson.Safe.from_string r_decode.payload_json))

let test_worker_cancel_no_mutex_poison () =
  let mdir = migrations_dir () in
  Camavel_test.Db_harness.with_sqlite_pool ~max_size:4 ~migrations_dir:mdir
    (fun pool uri ->
      let clock = Camavel_db.Pool.Internal.clock pool in
      let reg = Camavel_db.Jobs.Registry.create () in
      let ready_p, ready_r = Eio.Promise.create () in
      let saw_poisoned = ref false in
      let wakeup_hook ~sw:_ ~queues:_ ~stop ~on_wakeup ~on_ready =
        on_ready ();
        let rec loop () =
          if Eio.Promise.is_resolved stop then ()
          else (
            Eio.Time.sleep clock 0.005;
            (try on_wakeup ()
             with Eio.Mutex.Poisoned _ -> saw_poisoned := true);
            loop ())
        in
        loop ()
      in
      let cfg =
        {
          (Camavel_db.Worker.default_config ~worker_id:"cancel-poison-w"
             ~queues:[ "default" ] ~concurrency:2 ~poll_interval_s:0.01
             ~enable_pg_listen:false ~listen_uri:uri Camavel_db.Dialect.Sqlite)
          with
          on_ready = Some (fun () -> Eio.Promise.resolve ready_r ());
        }
      in
      let res =
        try
          Eio.Switch.run (fun sw ->
              Eio.Fiber.fork ~sw (fun () ->
                  Eio.Promise.await ready_p;
                  Eio.Time.sleep clock 0.03;
                  Eio.Switch.fail sw Exit);
              ignore
                (Camavel_db.Worker.run ~sw ~clock ~pool ~registry:reg
                   ~wakeup_hook ~config:cfg ()));
          Ok ()
        with
        | Exit -> Error `Cancelled
        | Eio.Mutex.Poisoned _ ->
            saw_poisoned := true;
            Error `Poisoned
        | exn ->
            let s = Printexc.to_string exn in
            let has_poisoned =
              let needle = "Poisoned" in
              let nlen = String.length needle in
              let slen = String.length s in
              let rec has i =
                if i + nlen > slen then false
                else if String.sub s i nlen = needle then true
                else has (i + 1)
              in
              has 0
            in
            if has_poisoned then (
              saw_poisoned := true;
              Error `Poisoned)
            else raise exn
      in
      Alcotest.(check bool)
        "Eio.Mutex not poisoned on cancel" false !saw_poisoned;
      match res with
      | Error `Cancelled -> ()
      | Error `Poisoned ->
          Alcotest.fail "Worker cancellation poisoned Eio.Mutex"
      | Ok () -> Alcotest.fail "Expected worker switch cancellation")

let test_listener_progress () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let socket = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close socket)
    (fun () ->
      Unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      Unix.listen socket 1;
      let port =
        match Unix.getsockname socket with
        | Unix.ADDR_INET (_, port) -> port
        | _ -> assert false
      in
      let config =
        Camavel_db.Pg_listener.default_config
          (Uri.of_string
             (Printf.sprintf
                "postgresql://127.0.0.1:%d/postgres?sslmode=disable" port))
      in
      let stop, finish = Eio.Promise.create () in
      let _, listen =
        Camavel_db.Pg_listener.run ~clock ~stop ~on_wakeup:ignore
          ~on_ready:ignore ~config
      in
      let closed = Atomic.make false in
      let server =
        Thread.create
          (fun () ->
            let client, _ = Unix.accept socket in
            Thread.delay 0.3;
            Atomic.set closed true;
            Unix.close client)
          ()
      in
      let progressed =
        Eio.Switch.run (fun sw ->
            Eio.Fiber.fork ~sw listen;
            Eio.Time.sleep clock 0.02;
            Eio.Promise.resolve finish ();
            not (Atomic.get closed))
      in
      Thread.join server;
      Alcotest.(check bool) "timer ran during connection setup" true progressed)

let exec_ddl pool sql =
  let req =
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit) ~oneshot:true sql
  in
  Camavel_db.Query.On_pool.exec ~name:"test.worker_ddl" pool req ()

let run_claim_error dialect pool _uri =
  exec_ddl pool "ALTER TABLE jobs RENAME TO unavailable_jobs";
  let clock = Camavel_db.Pool.Internal.clock pool in
  let config =
    Camavel_db.Worker.default_config ~once:true ~worker_id:"once"
      ~queues:[ "default" ] dialect
  in
  let registry = Camavel_db.Jobs.Registry.create () in
  let raised =
    try
      Eio.Switch.run (fun sw ->
          ignore (Camavel_db.Worker.run ~sw ~clock ~pool ~registry ~config ()));
      false
    with _ -> true
  in
  Alcotest.(check bool) "claim failure is not an empty queue" true raised

let run_completion_error dialect pool _uri =
  let clock = Camavel_db.Pool.Internal.clock pool in
  let registry = Camavel_db.Jobs.Registry.create () in
  let owners = ref [] in
  let around_handler (job : Camavel_db.Jobs.job_record) run =
    owners := job.leased_by :: !owners;
    run ()
  in
  let spec = make_string_spec ~name:"test.finish" (fun _ _ -> Ok ()) in
  Camavel_db.Jobs.Registry.register registry spec;
  Result.get_ok
    (Camavel_db.Tx.transaction pool (fun tx ->
         List.iter
           (fun item -> ignore (Camavel_db.Jobs.enqueue tx spec item))
           [ "first"; "second" ];
         Ok ()));
  (match dialect with
  | Camavel_db.Dialect.Sqlite ->
      exec_ddl pool
        "CREATE TRIGGER stop_first BEFORE DELETE ON jobs WHEN OLD.payload LIKE \
         '%first%' BEGIN SELECT RAISE(ABORT, 'finish failed'); END"
  | Camavel_db.Dialect.Postgres ->
      exec_ddl pool
        "CREATE FUNCTION stop_first() RETURNS trigger LANGUAGE plpgsql AS \
         'BEGIN IF OLD.payload::text LIKE ''%first%'' THEN RAISE EXCEPTION \
         ''finish failed''; END IF; RETURN OLD; END'";
      exec_ddl pool
        "CREATE TRIGGER stop_first BEFORE DELETE ON jobs FOR EACH ROW EXECUTE \
         FUNCTION stop_first()");
  let config =
    Camavel_db.Worker.default_config ~around_handler ~max_jobs:2 ~concurrency:1
      ~enable_pg_listen:false ~worker_id:"finish" ~queues:[ "default" ] dialect
  in
  let result =
    Eio.Switch.run (fun sw ->
        Camavel_db.Worker.run ~sw ~clock ~pool ~registry ~config ())
  in
  Alcotest.(check int)
    "distinct ownership per claim" 2
    (List.length (List.sort_uniq compare !owners));
  Alcotest.(check int) "next job completes" 1 result.succeeded;
  Alcotest.(check int64)
    "failed completion retained" 1L
    (Camavel_db.Query.On_pool.find pool count_jobs_req ())

let dual_with_uri ?(sqlite_max = 4) ?(pg_max = 6) name fn =
  let mdir = migrations_dir () in
  [
    Alcotest.test_case (name ^ " [sqlite]") `Quick (fun () ->
        Camavel_test.Db_harness.with_sqlite_pool ~max_size:sqlite_max
          ~migrations_dir:mdir (fun pool uri ->
            fn Camavel_db.Dialect.Sqlite pool uri));
    Alcotest.test_case (name ^ " [postgres]") `Quick (fun () ->
        Camavel_test.Db_harness.with_postgres_pool ~max_size:pg_max
          ~migrations_dir:mdir (fun pool uri ->
            fn Camavel_db.Dialect.Postgres pool uri));
  ]

let () =
  Alcotest.run "worker"
    [
      ( "Listener_progress",
        [ Alcotest.test_case "slow handshake" `Quick test_listener_progress ] );
      ("Claim_failure", dual_with_uri "once fails" run_claim_error);
      ( "Completion_failure",
        dual_with_uri "worker continues" run_completion_error );
      ( "Pg_listen_wakeup_and_isolation",
        [
          Alcotest.test_case
            "dedicated LISTEN socket wakes in <50ms with zero leaks" `Quick
            test_pg_listen_wakeup_and_isolation;
        ] );
      ( "Pg_listener_auto_reconnect",
        [
          Alcotest.test_case
            "pg_terminate_backend triggers clean auto-reconnect and sweep"
            `Quick test_pg_listener_auto_reconnect;
        ] );
      ( "Multi_worker_claim_race_dual_db",
        dual_with_uri ~sqlite_max:8 ~pg_max:20
          "4 concurrent workers (concurrency=4) claim 100 jobs exactly once"
          run_multi_worker_race );
      ( "Heartbeat_and_lease_fencing_dual_db",
        dual_with_uri ~sqlite_max:6 ~pg_max:8
          "heartbeat renewal prevents theft and lease loss cancels zombie"
          run_heartbeat_and_fencing );
      ( "Payload_upcaster_chain_dual_db",
        Alcotest.test_case
          "rejects duplicate and out-of-range upcaster versions" `Quick
          test_upcaster_registration_validation
        :: dual_with_uri
             "v1->v2->v3 upcaster chain upgrades stored payloads before decode"
             run_upcaster_chain );
      ( "Backoff_and_dead_letter_dual_db",
        Alcotest.test_case "QCheck2 Fixed & Exponential equal-jitter bounds"
          `Quick test_backoff_qcheck
        :: dual_with_uri
             "transient retry with backoff and atomic failed_jobs dead-letter"
             run_backoff_and_dead_letter );
      ( "Poison_payload_archival_dual_db",
        Alcotest.test_case "malformed JSON returns Invalid_json" `Quick
          test_decode_payload_malformed_json
        :: dual_with_uri
             "poison payloads archive on attempt 1 preserving version and JSON"
             run_poison_archival );
      ( "Worker_cancellation_no_poison",
        [
          Alcotest.test_case
            "cancelling idle worker slots does not poison wakeup mutex" `Quick
            test_worker_cancel_no_mutex_poison;
        ] );
    ]
