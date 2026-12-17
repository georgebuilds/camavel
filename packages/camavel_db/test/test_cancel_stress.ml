(* Verifies protected ROLLBACK, mid-query poisoning, and 500-cancellation
   PostgreSQL 16 stress test with max_size=4 leaving 4/4 healthy slots,
   0 idle-in-transaction sessions, and 0 leaked backends. *)

let sleep_req =
  Caqti_request.Infix.(Caqti_type.float ->! Caqti_type.string)
    ~oneshot:true "SELECT pg_sleep(?)::text"

let probe_req =
  Caqti_request.Infix.(Caqti_type.int ->! Caqti_type.int)
    ~oneshot:true "SELECT ?::int4 + 1"

let create_scratch_req =
  Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
    ~oneshot:true
    "CREATE TABLE IF NOT EXISTS cancel_scratch (id SERIAL PRIMARY KEY, tag \
     TEXT NOT NULL)"

let insert_scratch_req =
  Caqti_request.Infix.(Caqti_type.string ->. Caqti_type.unit)
    ~oneshot:true "INSERT INTO cancel_scratch (tag) VALUES (?)"

let count_scratch_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64)
    ~oneshot:true "SELECT COUNT(*) FROM cancel_scratch"

let test_protected_rollback_variants () =
  Camavel_test.Db_harness.with_postgres_pool ~max_size:2 (fun pool _uri ->
      Camavel_db.Query.On_pool.exec ~name:"scratch.create" pool
        create_scratch_req ();
      (* 1. Domain Error triggers protected ROLLBACK *)
      let r1 =
        Camavel_db.Tx.transaction pool (fun tx ->
            Camavel_db.Query.exec ~name:"scratch.ins_err" tx insert_scratch_req
              "from_error";
            Error `Rollback_me)
      in
      Alcotest.(check bool)
        "domain error returned" true (r1 = Error `Rollback_me);
      (* 2. Raised exception triggers protected ROLLBACK *)
      let exn_caught =
        try
          ignore
            (Camavel_db.Tx.transaction pool (fun tx ->
                 Camavel_db.Query.exec ~name:"scratch.ins_exn" tx
                   insert_scratch_req "from_exn";
                 failwith "boom"));
          false
        with Failure _ -> true
      in
      Alcotest.(check bool) "exception propagated" true exn_caught;
      (* 3. Idle cancellation triggers protected ROLLBACK *)
      let started_p, started_r = Eio.Promise.create () in
      Eio.Fiber.first
        (fun () ->
          ignore
            (Camavel_db.Tx.transaction pool (fun tx ->
                 Camavel_db.Query.exec ~name:"scratch.ins_idle_cancel" tx
                   insert_scratch_req "from_idle_cancel";
                 Eio.Promise.resolve started_r ();
                 let never_p, _ = Eio.Promise.create () in
                 Eio.Promise.await never_p;
                 Ok ())))
        (fun () -> Eio.Promise.await started_p);
      let count =
        Camavel_db.Query.On_pool.find ~name:"scratch.count" pool
          count_scratch_req ()
      in
      Alcotest.(check int64)
        "0 rows committed across all rollback paths" 0L count)

let resolve_pg_url () =
  let is_pg s =
    let t = String.lowercase_ascii (String.trim s) in
    String.starts_with ~prefix:"postgres://" t
    || String.starts_with ~prefix:"postgresql://" t
  in
  let rec pick = function
    | [] -> "postgresql://postgres:postgres@127.0.0.1:5432/postgres"
    | k :: rest -> (
        match Sys.getenv_opt k with
        | Some u when is_pg u -> String.trim u
        | _ -> pick rest)
  in
  pick
    [
      "CAMAVEL_TEST_PG_URL";
      "TEST_PG_ADMIN_URL";
      "TEST_DATABASE_URL";
      "DATABASE_URL";
    ]

let test_500_cancellation_stress () =
  let admin_url = resolve_pg_url () in
  Camavel_test.Db_harness.skip_unless_postgres ~admin_url ();
  let app_name =
    Printf.sprintf "camavel_cancel500_%d_%d" (Unix.getpid ())
      (int_of_float (Unix.gettimeofday () *. 1000.0) mod 100000)
  in
  let total_cancels = 500 in
  let max_size = 4 in
  Camavel_test.Harness.run_eio (fun stdenv ->
      let clock = Eio.Stdenv.clock stdenv in
      let config =
        Camavel_db.Pool.default_config ~max_size ~acquire_timeout_s:5.0
          ~rollback_timeout_s:1.0 ~disconnect_timeout_s:1.0
          ~application_name:app_name (Uri.of_string admin_url)
      in
      Eio.Switch.run (fun sw ->
          Camavel_db.Pool.with_pool ~sw ~clock ~stdenv ~config (fun pool ->
              (* Warm up all 4 slots *)
              Eio.Fiber.all
                (List.init max_size (fun i () ->
                     let v =
                       Camavel_db.Query.On_pool.find ~name:"warm" pool probe_req
                         i
                     in
                     Alcotest.(check int) "warm" (i + 1) v));
              let cancelled_count = Atomic.make 0 in
              let completed_count = Atomic.make 0 in
              let batch_size = 10 in
              let batches = total_cancels / batch_size in
              for batch = 0 to batches - 1 do
                Eio.Fiber.all
                  (List.init batch_size (fun j () ->
                       let idx = (batch * batch_size) + j in
                       let mode = idx mod 3 in
                       let delay_s =
                         match mode with
                         | 0 -> 0.0005 (* cancel during/near query start *)
                         | 1 -> 0.002 (* cancel mid-query *)
                         | _ -> 0.001 (* cancel while tx is open_idle *)
                       in
                       Eio.Fiber.first
                         (fun () ->
                           try
                             ignore
                               (Camavel_db.Tx.transaction pool (fun tx ->
                                    if mode = 2 then (
                                      let _ =
                                        Camavel_db.Query.find ~name:"idle.probe"
                                          tx probe_req idx
                                      in
                                      Eio.Time.sleep clock 0.2;
                                      Ok ())
                                    else (
                                      ignore
                                        (Camavel_db.Query.find ~name:"mid.sleep"
                                           tx sleep_req 0.25);
                                      Ok ())));
                             Atomic.incr completed_count
                           with
                           | Eio.Cancel.Cancelled _ as exn ->
                               Atomic.incr cancelled_count;
                               raise exn
                           | Camavel_db.Error.Db_error _ ->
                               Atomic.incr cancelled_count)
                         (fun () -> Eio.Time.sleep clock delay_s)))
              done;
              (* Verify 4/4 healthy slots concurrently after 500 cancellations *)
              let healthy_slots = Atomic.make 0 in
              let hold_p, hold_r = Eio.Promise.create () in
              let entered = Atomic.make 0 in
              Eio.Fiber.all
                (List.init max_size (fun i () ->
                     let res =
                       Camavel_db.Tx.transaction pool (fun tx ->
                           let v =
                             Camavel_db.Query.find ~name:"verify.slot" tx
                               probe_req i
                           in
                           if Atomic.fetch_and_add entered 1 + 1 = max_size then
                             Eio.Promise.resolve hold_r ();
                           Eio.Promise.await hold_p;
                           Ok v)
                     in
                     match res with
                     | Ok v when v = i + 1 -> Atomic.incr healthy_slots
                     | _ -> ()));
              let st = Camavel_db.Pool.stats pool in
              let idle_in_tx =
                match
                  Camavel_db.Pool.Admin.pg_count_idle_in_tx ~conninfo:admin_url
                    ~application_name:app_name
                with
                | Ok n -> n
                | Error msg -> Alcotest.fail msg
              in
              Alcotest.(check int)
                "healthySlots = 4" max_size (Atomic.get healthy_slots);
              Alcotest.(check int) "idleInTransaction = 0" 0 idle_in_tx;
              Alcotest.(check int) "active_txs = 0" 0 st.active_txs;
              Alcotest.(check bool)
                "cancellations occurred" true
                (Atomic.get cancelled_count > 0);
              Alcotest.(check bool)
                "poisoned connections reaped" true (st.poisoned_total > 0);
              Camavel_db.Pool.drain pool ~timeout_s:1.0));
      let rec wait_reaped attempts =
        match
          Camavel_db.Pool.Admin.pg_count_backends ~conninfo:admin_url
            ~application_name:app_name
        with
        | Ok 0 -> 0
        | Ok _ when attempts > 0 ->
            Unix.sleepf 0.05;
            wait_reaped (attempts - 1)
        | Ok n -> n
        | Error msg -> Alcotest.fail msg
      in
      let leaked = wait_reaped 20 in
      Alcotest.(check int) "leakedBackends = 0" 0 leaked)

let test_pool_drain_wakeup_and_with_connection_poison () =
  Camavel_test.Db_harness.skip_unless_sqlite_returning ();
  let uri = Uri.of_string "sqlite3::memory:" in
  (* 1. 50 iterations racing Pool.drain ~timeout_s:2.0 against active checkout *)
  Eio_main.run @@ fun stdenv ->
  let t0 = Unix.gettimeofday () in
  for _ = 1 to 50 do
    Eio.Switch.run @@ fun sw ->
    let cfg = Camavel_db.Pool.default_config ~max_size:2 uri in
    Camavel_db.Pool.with_pool ~sw ~clock:stdenv#clock ~stdenv ~config:cfg
      (fun pool ->
        let entered_p, entered_u = Eio.Promise.create () in
        Eio.Fiber.both
          (fun () ->
            Camavel_db.Pool.with_connection pool (fun _conn ->
                Eio.Promise.resolve entered_u ();
                Eio.Fiber.yield ()))
          (fun () ->
            Eio.Promise.await entered_p;
            Camavel_db.Pool.drain pool ~timeout_s:2.0))
  done;
  let elapsed_s = Unix.gettimeofday () -. t0 in
  Alcotest.(check bool)
    (Printf.sprintf "50 Pool.drain races finished without lost wakeup (%.3fs)"
       elapsed_s)
    true (elapsed_s < 1.5);

  (* 2. Pool.with_connection poisons connection on unhandled exception/cancel *)
  Eio.Switch.run @@ fun sw ->
  let cfg = Camavel_db.Pool.default_config ~max_size:1 uri in
  Camavel_db.Pool.with_pool ~sw ~clock:stdenv#clock ~stdenv ~config:cfg
    (fun pool ->
      let started_p, started_u = Eio.Promise.create () in
      Eio.Fiber.first
        (fun () ->
          Camavel_db.Pool.with_connection pool (fun _conn ->
              Eio.Promise.resolve started_u ();
              let never_p, _ = Eio.Promise.create () in
              Eio.Promise.await never_p))
        (fun () -> Eio.Promise.await started_p);
      let st = Camavel_db.Pool.stats pool in
      Alcotest.(check int)
        "cancelled with_connection poisoned connection" 1 st.poisoned_total;
      Alcotest.(check int) "poisoned connection not returned to idle" 0 st.idle;
      Alcotest.(check int) "in_use restored to 0" 0 st.in_use)

let () =
  Alcotest.run "cancel_stress"
    [
      ( "rollback_and_stress",
        [
          Alcotest.test_case "protected ROLLBACK on Error, exn, and idle cancel"
            `Quick test_protected_rollback_variants;
          Alcotest.test_case
            "500-cancellation PostgreSQL 16 stress test (max_size=4)" `Quick
            test_500_cancellation_stress;
          Alcotest.test_case
            "Pool.drain wakeup race and with_connection cancel poisoning" `Quick
            test_pool_drain_wakeup_and_with_connection_poison;
        ] );
    ]
