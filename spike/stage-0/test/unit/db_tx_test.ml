open App.Framework

let pg_url () =
  Sys.getenv_opt "GATE2_PG_URL"
  |> Option.value
       ~default:"postgresql://postgres:postgres@127.0.0.1:5432/laravel_ml_gate2"

let sqlite_path () =
  Sys.getenv_opt "GATE2_SQLITE_PATH"
  |> Option.value ~default:"/tmp/laravel_ml_gate2_unit.sqlite3"

let insert_user_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(t3 string string string) ->. Caqti_type.unit)
    ~oneshot:true
    "INSERT INTO users (id, email, password_hash) VALUES (?::uuid, ?, ?) \
     ON CONFLICT (id) DO NOTHING"

let insert_user_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t3 string string string) ->. Caqti_type.unit)
    ~oneshot:true
    "INSERT OR IGNORE INTO users (id, email, password_hash) VALUES (?, ?, ?)"

let insert_post_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(t6 string string string string string string) ->. Caqti_type.unit)
    "INSERT INTO posts (id, team_slug, author_id, slug, title, body) \
     VALUES (?::uuid, ?, ?::uuid, ?, ?, ?)"

let insert_post_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t6 string string string string string string) ->. Caqti_type.unit)
    "INSERT INTO posts (id, team_slug, author_id, slug, title, body) \
     VALUES (?, ?, ?, ?, ?, ?)"

let count_posts_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
    "SELECT count(*) FROM posts"

let clear_posts_req =
  Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
    "DELETE FROM posts"

let pg_sleep_req =
  Caqti_request.Infix.(Caqti_type.float ->! Caqti_type.unit)
    "SELECT pg_sleep(?)"

let select_one_req =
  Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int)
    "SELECT 1"

let idle_in_tx_count_req =
  Caqti_request.Infix.(Caqti_type.string ->! Caqti_type.int)
    "SELECT count(*) FROM pg_stat_activity \
     WHERE application_name = ? AND state LIKE 'idle in transaction%'"

let app_backend_count_req =
  Caqti_request.Infix.(Caqti_type.string ->! Caqti_type.int)
    "SELECT count(*) FROM pg_stat_activity WHERE application_name = ?"

let author_uuid = "00000000-0000-4000-8000-000000000001"
let post_uuid n = Printf.sprintf "00000000-0000-4000-8000-%012d" n

let seed_author_and_clear pool =
  ignore
    (Db.transaction pool (fun tx ->
       Db.exec tx clear_posts_req ();
       (match Db.Tx.dialect tx with
        | Db.Postgres ->
            Db.exec tx insert_user_pg_req
              (author_uuid, "author@camavel.local", "hash")
        | Db.Sqlite ->
            Db.exec tx insert_user_sqlite_req
              (author_uuid, "author@camavel.local", "hash"));
       Ok ()))

let insert_post tx ~id ~team_slug ~slug ~title =
  match Db.Tx.dialect tx with
  | Db.Postgres ->
      Db.exec ~name:"insert_post_pg" tx insert_post_pg_req
        (id, team_slug, author_uuid, slug, title, "body")
  | Db.Sqlite ->
      Db.exec ~name:"insert_post_sqlite" tx insert_post_sqlite_req
        (id, team_slug, author_uuid, slug, title, "body")

let with_pg_pool ?(max_size = 2) ?(app_name = "camavel_gate2_unit") f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let uri = Uri.of_string (pg_url ()) in
  let cfg = Db.default_config ~max_size ~application_name:app_name uri in
  Db.Pool.with_pool ~sw ~clock ~stdenv:(env :> Eio_unix.Stdenv.base) ~config:cfg
    (fun pool ->
      seed_author_and_clear pool;
      f ~env ~clock pool)

let with_sqlite_pool ?(max_size = 2) f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let uri = Uri.of_string ("sqlite3://" ^ sqlite_path ()) in
  let cfg = Db.default_config ~max_size ~application_name:"camavel_sqlite_unit" uri in
  Db.Pool.with_pool ~sw ~clock ~stdenv:(env :> Eio_unix.Stdenv.base) ~config:cfg
    (fun pool ->
      seed_author_and_clear pool;
      f ~env ~clock pool)

let test_g2_2_protected_rollback_and_poison () =
  with_pg_pool ~max_size:2 ~app_name:"camavel_g2_2" (fun ~env:_ ~clock pool ->
    (* 1. Domain Error rolls back cleanly and repools connection without poisoning *)
    let r1 =
      Db.transaction pool (fun tx ->
        insert_post tx ~id:(post_uuid 1) ~team_slug:"acme" ~slug:"rb-err"
          ~title:"Rollback Error";
        Error `Domain_failure)
    in
    Alcotest.(check bool) "returns Error" true (r1 = Error `Domain_failure);
    let cnt1 = Option.value (Db.query_find_opt pool count_posts_req ()) ~default:(-1) in
    Alcotest.(check int) "0 posts after Error rollback" 0 cnt1;
    Alcotest.(check int) "0 poisoned on clean rollback" 0 (Db.Pool.stats pool).poisoned_total;

    (* 2. Raised exception rolls back cleanly *)
    let raised =
      try
        ignore
          (Db.transaction pool (fun tx ->
             insert_post tx ~id:(post_uuid 2) ~team_slug:"acme" ~slug:"rb-exn"
               ~title:"Rollback Exn";
             failwith "boom"));
        false
      with Failure _ -> true
    in
    Alcotest.(check bool) "propagates exception" true raised;
    let cnt2 = Option.value (Db.query_find_opt pool count_posts_req ()) ~default:(-1) in
    Alcotest.(check int) "0 posts after exception rollback" 0 cnt2;

    (* 3. Idle cancellation runs protected ROLLBACK *)
    (try
       Eio.Switch.run (fun cancel_sw ->
         Eio.Fiber.fork ~sw:cancel_sw (fun () ->
           Eio.Time.sleep clock 0.015;
           Eio.Switch.fail cancel_sw Exit);
         ignore
           (Db.transaction pool (fun tx ->
              insert_post tx ~id:(post_uuid 3) ~team_slug:"acme"
                ~slug:"rb-idle-cancel" ~title:"Idle Cancel";
              Eio.Time.sleep clock 0.2;
              Ok ())))
     with Exit -> ());
    let cnt3 = Option.value (Db.query_find_opt pool count_posts_req ()) ~default:(-1) in
    Alcotest.(check int) "0 posts after idle cancellation" 0 cnt3;

    (* 4. Mid-query cancellation poisons and disconnects handle immediately *)
    let poisoned_before = (Db.Pool.stats pool).poisoned_total in
    (try
       Eio.Switch.run (fun cancel_sw ->
         Eio.Fiber.fork ~sw:cancel_sw (fun () ->
           Eio.Time.sleep clock 0.02;
           Eio.Switch.fail cancel_sw Exit);
         ignore
           (Db.transaction pool (fun tx ->
              insert_post tx ~id:(post_uuid 4) ~team_slug:"acme"
                ~slug:"rb-mid-query" ~title:"Mid Query Cancel";
              Db.find ~name:"pg_sleep" tx pg_sleep_req 0.3;
              Ok ())))
     with Exit -> ());
    Eio.Time.sleep clock 0.05;
    let st_after = Db.Pool.stats pool in
    Alcotest.(check bool) "mid-query cancel increments poisoned_total" true
      (st_after.poisoned_total = poisoned_before + 1);
    let cnt4 = Option.value (Db.query_find_opt pool count_posts_req ()) ~default:(-1) in
    Alcotest.(check int) "0 posts after mid-query cancellation" 0 cnt4;
    let idle_in_tx =
      Option.value
        (Db.query_find_opt pool idle_in_tx_count_req "camavel_g2_2")
        ~default:(-1)
    in
    Alcotest.(check int) "0 idle in transaction backends" 0 idle_in_tx)

let test_g2_3_escaped_and_concurrent_guards () =
  with_pg_pool ~max_size:2 ~app_name:"camavel_g2_3" (fun ~env:_ ~clock pool ->
    (* 1. Escaped Tx.t raises Tx_closed *)
    let escaped : Db.Tx.t option ref = ref None in
    let _ =
      Db.transaction pool (fun tx ->
        escaped := Some tx;
        Ok ())
    in
    let got_closed =
      match !escaped with
      | None -> false
      | Some tx -> (
          try
            ignore (Db.find tx select_one_req ());
            false
          with Db.Tx_closed _ -> true)
    in
    Alcotest.(check bool) "escaped tx raises Tx_closed" true got_closed;

    (* 2. Concurrent Fiber.both sharing one tx raises Tx_concurrent_use *)
    let got_concurrent = ref false in
    let _ =
      try
        Db.transaction pool (fun tx ->
          Eio.Fiber.both
            (fun () -> Db.find ~name:"slow_query" tx pg_sleep_req 0.06)
            (fun () ->
              Eio.Time.sleep clock 0.01;
              try ignore (Db.find ~name:"second_fiber" tx select_one_req ())
              with Db.Tx_concurrent_use _ -> got_concurrent := true);
          Ok ())
      with Db.Tx_concurrent_use _ ->
        got_concurrent := true;
        Ok ()
    in
    Alcotest.(check bool) "concurrent fiber raises Tx_concurrent_use" true
      !got_concurrent)

let test_g2_4_nested_checkout_and_savepoints () =
  with_pg_pool ~max_size:1 ~app_name:"camavel_g2_4" (fun ~env:_ ~clock:_ pool ->
    let nested_tx_ms = ref 999.0 in
    let got_nested_tx = ref false in
    let got_nested_query = ref false in
    let r =
      Db.transaction pool (fun tx ->
        let t0 = Unix.gettimeofday () in
        (try
           ignore (Db.transaction pool (fun _ -> Ok ()))
         with Db.Nested_pool_checkout _ ->
           nested_tx_ms := (Unix.gettimeofday () -. t0) *. 1000.0;
           got_nested_tx := true);
        (try
           ignore (Db.query_find_opt pool select_one_req ())
         with Db.Nested_pool_checkout _ -> got_nested_query := true);

        (* Outer write *)
        insert_post tx ~id:(post_uuid 10) ~team_slug:"acme" ~slug:"outer-keep"
          ~title:"Outer Keep";

        (* Savepoint that rolls back *)
        let sp_err =
          Db.savepoint tx (fun sp_tx ->
            insert_post sp_tx ~id:(post_uuid 11) ~team_slug:"acme"
              ~slug:"inner-rollback" ~title:"Inner Rollback";
            Error `Inner_abort)
        in
        Alcotest.(check bool) "savepoint returned Error" true
          (sp_err = Error `Inner_abort);

        (* Savepoint that commits *)
        let sp_ok =
          Db.savepoint tx (fun sp_tx ->
            insert_post sp_tx ~id:(post_uuid 12) ~team_slug:"acme"
              ~slug:"inner-commit" ~title:"Inner Commit";
            Ok ())
        in
        Alcotest.(check bool) "savepoint returned Ok" true (sp_ok = Ok ());
        Ok ())
    in
    Alcotest.(check bool) "outer tx committed" true (r = Ok ());
    Alcotest.(check bool) "nested Db.transaction detected" true !got_nested_tx;
    Alcotest.(check bool) "nested Db.query_find_opt detected" true !got_nested_query;
    Printf.printf "[G2-4] Nested_pool_checkout latency: %.4f ms\n%!" !nested_tx_ms;
    Alcotest.(check bool) "nested check under 1 ms" true (!nested_tx_ms < 1.0);
    let cnt = Option.value (Db.query_find_opt pool count_posts_req ()) ~default:(-1) in
    Alcotest.(check int) "outer + committed savepoint = 2 rows" 2 cnt)

let run_on_unique_suite ~label pool =
  let res =
    Db.transaction pool (fun tx ->
      insert_post tx ~id:(post_uuid 20) ~team_slug:"acme" ~slug:"unique-slug"
        ~title:"First";
      (* Duplicate wrapped in savepoint + on_unique recovers PG 25P02 *)
      let dup =
        Db.savepoint tx (fun sp_tx ->
          Db.on_unique
            ~constraint_:"posts_team_slug_key"
            ~sqlite_columns:[ "posts.team_slug"; "posts.slug" ]
            (fun () -> `Slug_taken)
            (fun () ->
              insert_post sp_tx ~id:(post_uuid 21) ~team_slug:"acme"
                ~slug:"unique-slug" ~title:"Duplicate";
              Ok ()))
      in
      Alcotest.(check bool) (label ^ ": maps duplicate to Slug_taken") true
        (dup = Error `Slug_taken);

      (* Non-matching constraint name must re-raise Db_error *)
      let re_raised = ref false in
      let _ =
        Db.savepoint tx (fun sp_tx ->
          try
            Db.on_unique
              ~constraint_:"users_email_key"
              ~sqlite_columns:[ "users.email" ]
              (fun () -> `Wrong_constraint)
              (fun () ->
                insert_post sp_tx ~id:(post_uuid 22) ~team_slug:"acme"
                  ~slug:"unique-slug" ~title:"Duplicate 2";
                Ok ())
          with Db.Db_error _ ->
            re_raised := true;
            Error `Expected_reraise)
      in
      Alcotest.(check bool) (label ^ ": unrelated constraint re-raises Db_error")
        true !re_raised;

      (* Subsequent insert on the same transaction succeeds (proving 25P02 recovery) *)
      insert_post tx ~id:(post_uuid 23) ~team_slug:"acme" ~slug:"second-valid"
        ~title:"Recovered";
      Ok ())
  in
  Alcotest.(check bool) (label ^ ": transaction commits after savepoint recovery")
    true (res = Ok ());
  let cnt = Option.value (Db.query_find_opt pool count_posts_req ()) ~default:(-1) in
  Alcotest.(check int) (label ^ ": 2 valid posts committed") 2 cnt

let test_g2_5_on_unique_pg_and_sqlite () =
  with_pg_pool ~max_size:2 ~app_name:"camavel_g2_5_pg"
    (fun ~env:_ ~clock:_ pool -> run_on_unique_suite ~label:"PostgreSQL 16" pool);
  with_sqlite_pool ~max_size:2 (fun ~env:_ ~clock:_ pool ->
    run_on_unique_suite ~label:"SQLite 3" pool)

let test_g2_10_registry_and_drain () =
  (* Touch Jobs and Notify_post_published values so module initializers run. *)
  let _ = App.Framework.Jobs.Registry.create in
  let _ = App.Jobs.Notify_post_published.spec in
  let entries = Db.Query_registry.all () in
  let count = List.length entries in
  Printf.printf "[G2-10] Registered Caqti 3 queries: %d\n%!" count;
  List.iter
    (fun (Db.Query_registry.Entry e) ->
      Printf.printf "  - %s (%s)\n%!" e.name e.module_path)
    entries;
  Alcotest.(check bool) "at least 13 queries registered" true (count >= 13);

  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  let uri = Uri.of_string (pg_url ()) in
  let app_name = "camavel_g2_10_drain" in
  let cfg = Db.default_config ~max_size:3 ~application_name:app_name uri in
  Db.Pool.with_pool ~sw ~clock ~stdenv:(env :> Eio_unix.Stdenv.base) ~config:cfg
    (fun pool ->
      (* Warm 2 connections, then hold 1 in flight for 40 ms while draining. *)
      ignore (Db.query_find_opt pool select_one_req ());
      let started, resolve_started = Eio.Promise.create () in
      let drain_ms = ref 0.0 in
      let rejected_new = ref false in
      Eio.Fiber.both
        (fun () ->
          ignore
            (Db.transaction pool (fun tx ->
               Eio.Promise.resolve resolve_started ();
               Db.find tx pg_sleep_req 0.04;
               Ok ())))
        (fun () ->
          Eio.Promise.await started;
          let t0 = Unix.gettimeofday () in
          Db.Pool.drain pool ~timeout_s:5.0;
          drain_ms := (Unix.gettimeofday () -. t0) *. 1000.0;
          try ignore (Db.query_find_opt pool select_one_req ())
          with Db.Pool_draining -> rejected_new := true);
      let st = Db.Pool.stats pool in
      Printf.printf "[G2-10] Drain elapsed: %.2f ms (in_use=%d, idle=%d)\n%!"
        !drain_ms st.in_use st.idle;
      Alcotest.(check bool) "new checkout rejected with Pool_draining" true !rejected_new;
      Alcotest.(check int) "in_use = 0 after drain" 0 st.in_use;
      Alcotest.(check int) "idle = 0 after drain" 0 st.idle;
      Alcotest.(check bool) "drain < 500 ms" true (!drain_ms < 500.0));
  (* Verify 0 backends remain in pg_stat_activity using an external observer pool. *)
  with_pg_pool ~max_size:1 ~app_name:"camavel_g2_10_observer"
    (fun ~env:_ ~clock pool ->
      Eio.Time.sleep clock 0.05;
      let leaked =
        Option.value
          (Db.query_find_opt pool app_backend_count_req app_name)
          ~default:(-1)
      in
      Printf.printf "[G2-10] Post-drain pg_stat_activity count for %s: %d\n%!"
        app_name leaked;
      Alcotest.(check int) "0 leaked PG sessions after drain" 0 leaked)

let () =
  Alcotest.run "gate2_db_tx_unit"
    [
      ( "G2-2..G2-5,G2-10",
        [
          Alcotest.test_case "G2-2 protected rollback and mid-query poison"
            `Quick test_g2_2_protected_rollback_and_poison;
          Alcotest.test_case "G2-3 escaped handle and concurrent fiber guards"
            `Quick test_g2_3_escaped_and_concurrent_guards;
          Alcotest.test_case "G2-4 nested checkout (< 1 ms) and savepoints"
            `Quick test_g2_4_nested_checkout_and_savepoints;
          Alcotest.test_case "G2-5 portable on_unique and PG 25P02 recovery"
            `Quick test_g2_5_on_unique_pg_and_sqlite;
          Alcotest.test_case "G2-10 Query_registry and Pool.drain" `Quick
            test_g2_10_registry_and_drain;
        ] );
    ]
