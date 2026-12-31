[@@@warning "-16"]

module Cache = Camavel.Cache
module Contract = Camavel_shared.Contract
module Ids = Camavel_shared.Ids

let find_migrations_dir () =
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

let is_pg_url s =
  let t = String.lowercase_ascii (String.trim s) in
  String.starts_with ~prefix:"postgres://" t
  || String.starts_with ~prefix:"postgresql://" t

let pg_url_opt () =
  let rec pick = function
    | [] -> None
    | k :: rest -> (
        match Sys.getenv_opt k with
        | Some u when is_pg_url u -> Some (String.trim u)
        | _ -> pick rest)
  in
  pick [ "TEST_DATABASE_URL"; "DATABASE_URL"; "CAMAVEL_TEST_PG_URL" ]

let seq_counter = Atomic.make 0

let next_uid () =
  let n = Atomic.fetch_and_add seq_counter 1 + 1 in
  Printf.sprintf "%d_%d_%d" (Unix.getpid ())
    (int_of_float (Unix.gettimeofday () *. 1000.0) mod 1_000_000)
    n

let skip_sqlite_returning label =
  Printf.eprintf
    "SKIP: %s omits SQLite coverage because linked SQLite %s is older than %s \
     (RETURNING is required)\n\
     %!"
    label
    (Camavel_db.Pool.sqlite_version ())
    Camavel_db.Pool.sqlite_minimum_version

let with_migrated_sqlite f =
  let path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_cache_tiers_%s.sqlite3" (next_uid ()))
  in
  let url = "sqlite3://" ^ path in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun p -> if Sys.file_exists p then try Sys.remove p with _ -> ())
        [ path; path ^ "-wal"; path ^ "-shm"; path ^ ".migrate.lock" ])
    (fun () ->
      Eio_main.run @@ fun stdenv ->
      Eio.Switch.run @@ fun sw ->
      let mdir = find_migrations_dir () in
      let _ =
        Result.get_ok
          (Camavel_migrations.Runner.up ~sw
             ~env:(stdenv :> Caqti_eio.stdenv)
             ~database_url:(Uri.of_string url)
             ~config:
               {
                 Camavel_migrations.Runner.default_config with
                 migrations_dir = mdir;
               })
      in
      let cfg =
        Camavel.Config.make_test ~database_url:url
          ~cache_driver:Camavel.Config.Sql_shared ()
      in
      Camavel.Env.with_live ~sw ~stdenv ~config:cfg (fun env1 ->
          Camavel.Env.with_live ~sw ~stdenv ~config:cfg (fun env2 ->
              Fun.protect
                ~finally:(fun () ->
                  Camavel_db.Pool.drain env1.db ~timeout_s:2.0;
                  Camavel_db.Pool.drain env2.db ~timeout_s:2.0)
                (fun () -> f ~dialect_name:"sqlite" env1 env2))))

let with_migrated_pg_opt f =
  match pg_url_opt () with
  | None -> ()
  | Some base_url ->
      let base_uri = Uri.of_string base_url in
      let admin_conninfo = Camavel_db.Pool.Admin.pg_conninfo_of_uri base_uri in
      let db_name = "camavel_cache_" ^ next_uid () in
      Result.get_ok
        (Camavel_db.Pool.Admin.pg_exec ~conninfo:admin_conninfo
           (Printf.sprintf "CREATE DATABASE %s" db_name));
      let db_url = Uri.with_path base_uri ("/" ^ db_name) |> Uri.to_string in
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
               (Printf.sprintf "DROP DATABASE IF EXISTS %s" db_name)))
        (fun () ->
          Eio_main.run @@ fun stdenv ->
          Eio.Switch.run @@ fun sw ->
          let mdir = find_migrations_dir () in
          let _ =
            Result.get_ok
              (Camavel_migrations.Runner.up ~sw
                 ~env:(stdenv :> Caqti_eio.stdenv)
                 ~database_url:(Uri.of_string db_url)
                 ~config:
                   {
                     Camavel_migrations.Runner.default_config with
                     migrations_dir = mdir;
                   })
          in
          let cfg =
            Camavel.Config.make_test ~database_url:db_url
              ~cache_driver:Camavel.Config.Sql_shared ()
          in
          Camavel.Env.with_live ~sw ~stdenv ~config:cfg (fun env1 ->
              Camavel.Env.with_live ~sw ~stdenv ~config:cfg (fun env2 ->
                  Fun.protect
                    ~finally:(fun () ->
                      Camavel_db.Pool.drain env1.db ~timeout_s:2.0;
                      Camavel_db.Pool.drain env2.db ~timeout_s:2.0)
                    (fun () -> f ~dialect_name:"postgres" env1 env2))))

let test_memory_lru_and_sql_shared () =
  (* 1. Process-local Cache.Memory LRU + TTL under Eio_mock.Clock *)
  Eio_main.run (fun _stdenv ->
      let mock_clock = Eio_mock.Clock.make () in
      Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
      let clock_res = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
      let h =
        Cache.Memory.create ~clock:clock_res ~prefix:"app" ~max_entries:2 ()
      in
      let mem = Cache.Memory.service h in
      Alcotest.(check bool)
        "memory locality is Process_local" true
        (Cache.locality mem = Cache.Process_local);
      mem.put ~key:"a" ~ttl_s:60.0 "va";
      mem.put ~key:"b" ~ttl_s:60.0 "vb";
      (* Touch 'a' so 'b' becomes LRU *)
      Alcotest.(check (option string)) "hit a" (Some "va") (mem.get ~key:"a");
      mem.put ~key:"c" ~ttl_s:60.0 "vc";
      Alcotest.(check (option string))
        "b evicted by LRU" None (mem.get ~key:"b");
      Alcotest.(check (option string))
        "a retained" (Some "va") (mem.get ~key:"a");
      Alcotest.(check (option string))
        "c retained" (Some "vc") (mem.get ~key:"c");
      let st = Cache.Memory.stats h in
      Alcotest.(check int) "entries=2" 2 st.entries;
      Alcotest.(check int64) "evictions=1" 1L st.evictions;
      Alcotest.(check bool) "hits >= 3" true (st.hits >= 3L);
      Alcotest.(check bool) "misses >= 1" true (st.misses >= 1L);

      (* Non-positive ttl_s deletes immediately *)
      mem.put ~key:"a" ~ttl_s:0.0 "gone";
      Alcotest.(check (option string)) "ttl<=0 deletes" None (mem.get ~key:"a");

      (* TTL expiry and prune_expired *)
      Eio_mock.Clock.set_time mock_clock 1_700_000_065.0;
      let pruned = Cache.Memory.prune_expired h in
      Alcotest.(check int) "pruned 1 expired entry" 1 pruned;
      Alcotest.(check (option string)) "c expired" None (mem.get ~key:"c");

      (* Key validation rejects empty, control bytes, >512 bytes *)
      List.iter
        (fun bad_key ->
          let raised =
            try
              ignore (Cache.validate_key bad_key);
              false
            with Invalid_argument _ -> true
          in
          Alcotest.(check bool) ("rejects key: " ^ bad_key) true raised)
        [ ""; "bad\000key"; "bad\nkey"; String.make 513 'x' ]);

  (* 2. Shared SQL cache across two independent Env.t instances (SQLite WAL + PG 16) *)
  let check_shared ~dialect_name (env1 : Camavel.Env.t) (env2 : Camavel.Env.t) =
    Alcotest.(check bool)
      (dialect_name ^ " env.cache locality is Shared_multi_instance")
      true
      (Cache.locality env1.cache = Cache.Shared_multi_instance);
    Alcotest.(check bool)
      (dialect_name ^ " env.local_cache locality is Process_local")
      true
      (Cache.locality env1.local_cache = Cache.Process_local);

    env1.cache.put ~key:"shared.greeting" ~ttl_s:120.0 "hello-cluster";
    Alcotest.(check (option string))
      (dialect_name ^ " env2 reads env1 put")
      (Some "hello-cluster")
      (env2.cache.get ~key:"shared.greeting");

    env2.cache.forget ~key:"shared.greeting";
    Alcotest.(check (option string))
      (dialect_name ^ " env1 sees env2 forget")
      None
      (env1.cache.get ~key:"shared.greeting");

    (* Concurrent atomic increment across env1 & env2 *)
    let n_fibers = 20 in
    let results = Array.make n_fibers 0L in
    Eio.Switch.run (fun sw ->
        for i = 0 to n_fibers - 1 do
          Eio.Fiber.fork ~sw (fun () ->
              let c = if i mod 2 = 0 then env1.cache else env2.cache in
              results.(i) <-
                c.increment ~key:"shared.counter" ~by:1L ~ttl_s:120.0)
        done);
    let max_val = Array.fold_left Int64.max 0L results in
    Alcotest.(check int64)
      (dialect_name ^ " 20 concurrent increments reach 20")
      20L max_val;

    (* prune_expired removes only expired entries *)
    let mock_clock = Eio_mock.Clock.make () in
    Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
    let clock_res = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
    let sql_mock = Cache.Sql.make ~clock:clock_res ~prefix:"prune" env1.db in
    sql_mock.put ~key:"short" ~ttl_s:10.0 "soon-gone";
    sql_mock.put ~key:"long" ~ttl_s:300.0 "still-here";
    let prune_now = Option.get (Ptime.of_float_s 1_700_000_020.0) in
    let deleted = Cache.Sql.prune_expired ~now:prune_now env1.db in
    Alcotest.(check bool)
      (dialect_name ^ " pruned >= 1 expired entry")
      true (deleted >= 1);
    Eio_mock.Clock.set_time mock_clock 1_700_000_020.0;
    Alcotest.(check (option string))
      (dialect_name ^ " short pruned")
      None
      (sql_mock.get ~key:"short");
    Alcotest.(check (option string))
      (dialect_name ^ " long kept")
      (Some "still-here") (sql_mock.get ~key:"long");

    let sql_edge = Cache.Sql.make ~clock:clock_res ~prefix:"edge" env1.db in
    sql_edge.put ~key:"zero" ~ttl_s:0.0 "gone";
    Alcotest.(check (option string))
      (dialect_name ^ " zero ttl put deletes")
      None (sql_edge.get ~key:"zero");
    Alcotest.(check int64)
      (dialect_name ^ " zero ttl increment returns by")
      3L
      (sql_edge.increment ~key:"counter" ~by:3L ~ttl_s:0.0);
    Alcotest.(check (option string))
      (dialect_name ^ " zero ttl increment not stored")
      None
      (sql_edge.get ~key:"counter");
    Alcotest.(check string)
      (dialect_name ^ " remember computes")
      "remembered"
      (sql_edge.remember ~key:"r" ~ttl_s:60.0 (fun () -> "remembered"));
    Alcotest.(check (option string))
      (dialect_name ^ " remember stored")
      (Some "remembered") (sql_edge.get ~key:"r");
    sql_edge.forget ~key:"r";
    Alcotest.(check (option string))
      (dialect_name ^ " forget removes")
      None (sql_edge.get ~key:"r");
    sql_edge.put ~key:"flush" ~ttl_s:60.0 "v";
    let other = Cache.Sql.make ~clock:clock_res ~prefix:"Edge" env1.db in
    other.put ~key:"flush" ~ttl_s:60.0 "keep";
    sql_edge.flush ();
    Alcotest.(check (option string))
      "case distinct prefix" (Some "keep") (other.get ~key:"flush");
    Alcotest.(check (option string))
      (dialect_name ^ " flush clears")
      None
      (sql_edge.get ~key:"flush");
    try
      sql_edge.put ~key:"" ~ttl_s:1.0 "v";
      Alcotest.fail (dialect_name ^ " empty sql key accepted")
    with Invalid_argument _ -> ()
  in
  if Camavel_db.Pool.sqlite_version_supported () then
    with_migrated_sqlite check_shared
  else skip_sqlite_returning "Cache.Sql SQLite parity";
  with_migrated_pg_opt check_shared;

  (* 3. Config.decode production rate-limit honesty & SCHEDULE_TIMEZONE validation *)
  let base_prod =
    [
      ("APP_ENV", "production");
      ("APP_KEY", "0123456789abcdef0123456789abcdef");
      ("APP_URL", "https://app.example.test");
      ("DATABASE_URL", "postgresql://user:pass@db.example.test:5432/app");
    ]
  in
  let res_rejected =
    Camavel.Config.decode
      (Camavel.Config.Source.of_assoc
         (("RATE_LIMIT_DRIVER", "memory") :: base_prod))
  in
  Alcotest.(check bool)
    "production rejects RATE_LIMIT_DRIVER=memory without override" true
    (Result.is_error res_rejected);
  let expected_tz =
    if Sys.file_exists "/usr/share/zoneinfo/America/Chicago" then
      "America/Chicago"
    else "-06:00"
  in
  let res_allowed =
    Camavel.Config.decode
      (Camavel.Config.Source.of_assoc
         (("RATE_LIMIT_DRIVER", "memory")
         :: ("ALLOW_MEMORY_RATE_LIMIT_IN_PRODUCTION", "true")
         :: ("SCHEDULE_TIMEZONE", expected_tz)
         :: base_prod))
  in
  let cfg_ok = Result.get_ok res_allowed in
  Alcotest.(check string)
    "schedule_timezone decoded" expected_tz
    (Camavel.Schedule.Timezone.name cfg_ok.schedule_timezone);
  let res_bad_tz =
    Camavel.Config.decode
      (Camavel.Config.Source.of_assoc
         (("SCHEDULE_TIMEZONE", "Invalid/Zone") :: base_prod))
  in
  Alcotest.(check bool)
    "invalid SCHEDULE_TIMEZONE rejected at boot" true
    (Result.is_error res_bad_tz)

type profile_role = Admin of string | Member

type cached_profile = {
  user_id : Ids.User_id.t;
  visits : Ids.Int32_count.t;
  total_bytes : int64;
  role : profile_role;
}

let role_contract : profile_role Contract.t =
  Contract.variant ~name:"ProfileRole" ~discriminator:"kind"
    [
      Contract.case ~tag:"admin"
        ~fields:
          Contract.Obj.(
            make (fun scope -> scope) |> field "scope" Contract.string Fun.id)
        ~inject:(fun s -> Admin s)
        ~project:(function Admin s -> Some s | Member -> None);
      Contract.case ~tag:"member" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Member)
        ~project:(function Member -> Some () | Admin _ -> None);
    ]

let profile_contract : cached_profile Contract.t =
  Contract.object_ ~name:"CachedProfile"
    Contract.Obj.(
      make (fun user_id visits total_bytes role ->
          { user_id; visits; total_bytes; role })
      |> field "userId" (Contract.id (module Ids.User_id)) (fun p -> p.user_id)
      |> field "visits" Contract.int32_count (fun p -> p.visits)
      |> field "totalBytes" Contract.int64_bigint (fun p -> p.total_bytes)
      |> field "role" role_contract (fun p -> p.role))

let test_typed_contract_and_schema_drift () =
  Eio_main.run (fun _stdenv ->
      let mock_clock = Eio_mock.Clock.make () in
      Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
      let clock_res = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
      let l1 = Cache.in_memory ~clock:clock_res ~max_entries:64 () in
      let l2 = Cache.in_memory ~clock:clock_res ~max_entries:64 () in
      l2.put ~key:"n" ~ttl_s:10. "5";
      let expired = l2.increment ~key:"n" ~by:3L ~ttl_s:0. in
      let expired_value = l2.get ~key:"n" in
      l2.put ~key:"n" ~ttl_s:10. "5";
      let read, signal = Eio.Promise.create () in
      let release, finish = Eio.Promise.create () in
      let lagged =
        {
          l2 with
          get =
            (fun ~key ->
              let v = l2.get ~key in
              if not (Eio.Promise.is_resolved read) then (
                Eio.Promise.resolve signal ();
                Eio.Promise.await release);
              v);
        }
      in
      let raced = Cache.Tiered.make ~l1 ~l2:lagged ~l1_max_ttl_s:5. in
      Eio.Fiber.both
        (fun () -> ignore (raced.get ~key:"n"))
        (fun () ->
          Eio.Promise.await read;
          ignore (raced.increment ~key:"n" ~by:1L ~ttl_s:10.);
          Eio.Promise.resolve finish ());
      Alcotest.(check (triple int64 (option string) (option string)))
        "counter expiry and late read" (3L, None, Some "6")
        (expired, expired_value, raced.get ~key:"n");
      let tiered = Cache.Tiered.make ~l1 ~l2 ~l1_max_ttl_s:5.0 in
      Alcotest.(check bool)
        "tiered over in_memory L2 inherits Process_local" true
        (Cache.locality tiered = Cache.Process_local);

      let uid =
        Result.get_ok
          (Ids.User_id.of_string "01950000-0000-7000-8000-000000000001")
      in
      let visits = Result.get_ok (Ids.Int32_count.of_int 42) in
      let sample : cached_profile =
        {
          user_id = uid;
          visits;
          total_bytes = 9_007_199_254_740_993L;
          role = Admin "billing";
        }
      in
      Cache.Typed.put tiered ~key:"profile:1" ~ttl_s:60.0 profile_contract
        sample;
      let got =
        match
          Cache.Typed.get_strict tiered ~key:"profile:1" profile_contract
        with
        | Ok (Some v) -> v
        | Ok None -> Alcotest.fail "Expected cached profile"
        | Error err ->
            Alcotest.failf "Unexpected decode error: %a"
              Cache.Typed.pp_decode_failure err
      in
      Alcotest.(check string)
        "user_id round-trip"
        (Ids.User_id.to_string uid)
        (Ids.User_id.to_string got.user_id);
      Alcotest.(check int32)
        "visits round-trip" 42l
        (Ids.Int32_count.to_int32 got.visits);
      Alcotest.(check int64)
        "int64_bigint round-trip" 9_007_199_254_740_993L got.total_bytes;
      Alcotest.(check bool)
        "variant round-trip" true
        (got.role = Admin "billing");

      (* Tiered L1 staleness bounded by l1_max_ttl_s = 5.0 *)
      let updated = { sample with role = Member } in
      (* Simulate sibling instance updating L2 directly *)
      Cache.Typed.put l2 ~key:"profile:1" ~ttl_s:60.0 profile_contract updated;
      (* At t+2s, L1 still serves old entry *)
      Eio_mock.Clock.set_time mock_clock 1_700_000_002.0;
      let at_t2 =
        Option.get (Cache.Typed.get tiered ~key:"profile:1" profile_contract)
      in
      Alcotest.(check bool)
        "L1 serves within l1_max_ttl_s" true
        (at_t2.role = Admin "billing");
      (* At t+6s (> l1_max_ttl_s=5.0), L1 expired and tiered reads fresh value from L2 *)
      Eio_mock.Clock.set_time mock_clock 1_700_000_006.0;
      let at_t6 =
        Option.get (Cache.Typed.get tiered ~key:"profile:1" profile_contract)
      in
      Alcotest.(check bool)
        "after l1_max_ttl_s, tiered refreshes from L2" true (at_t6.role = Member);

      (* Corrupted JSON envelope surfaces Invalid_envelope in get_strict and self-heals in get *)
      l2.put ~key:"corrupt:1" ~ttl_s:60.0 "not-json{";
      (match Cache.Typed.get_strict l2 ~key:"corrupt:1" profile_contract with
      | Error (`Invalid_envelope _) -> ()
      | _ -> Alcotest.fail "Expected Invalid_envelope");
      Alcotest.(check bool)
        "Typed.get self-heals corrupt row to None" true
        (Option.is_none (Cache.Typed.get l2 ~key:"corrupt:1" profile_contract));
      Alcotest.(check (option string))
        "corrupt row evicted" None (l2.get ~key:"corrupt:1");

      (* Schema-drifted payload surfaces Contract_mismatch in get_strict and self-heals in remember *)
      l2.put ~key:"drifted:1" ~ttl_s:60.0
        "{\"k\":\"contract\",\"c\":\"CachedProfile\",\"v\":{\"userId\":\"bad-uuid\"}}";
      (match Cache.Typed.get_strict l2 ~key:"drifted:1" profile_contract with
      | Error (`Contract_mismatch errs) when errs <> [] -> ()
      | _ -> Alcotest.fail "Expected Contract_mismatch");
      let healed =
        Cache.Typed.remember l2 ~key:"drifted:1" ~ttl_s:60.0 profile_contract
          (fun () -> updated)
      in
      Alcotest.(check bool)
        "Typed.remember self-heals drifted payload" true (healed.role = Member))

let test_single_flight_stampede_and_cancel () =
  Eio_main.run (fun stdenv ->
      let clock = Eio.Stdenv.clock stdenv in
      let cache = Cache.in_memory ~clock ~max_entries:64 () in

      (* 1. 50 concurrent fiber misses coalesce into 1 compute call *)
      let compute_calls = Atomic.make 0 in
      let results = Array.make 50 "" in
      Eio.Switch.run (fun sw ->
          for i = 0 to 49 do
            Eio.Fiber.fork ~sw (fun () ->
                results.(i) <-
                  cache.remember ~key:"hot:key" ~ttl_s:60.0 (fun () ->
                      ignore (Atomic.fetch_and_add compute_calls 1);
                      Eio.Time.sleep clock 0.03;
                      "coalesced-value"))
          done);
      Alcotest.(check int)
        "50 concurrent misses -> 1 compute call" 1 (Atomic.get compute_calls);
      Array.iter
        (fun v ->
          Alcotest.(check string) "all 50 got value" "coalesced-value" v)
        results;

      (* 2. Cache.Typed.remember also coalesces 50 concurrent misses into 1 compute *)
      let typed_calls = Atomic.make 0 in
      let typed_results = Array.make 50 "" in
      Eio.Switch.run (fun sw ->
          for i = 0 to 49 do
            Eio.Fiber.fork ~sw (fun () ->
                typed_results.(i) <-
                  Cache.Typed.remember cache ~key:"hot:typed" ~ttl_s:60.0
                    Contract.string (fun () ->
                      ignore (Atomic.fetch_and_add typed_calls 1);
                      Eio.Time.sleep clock 0.03;
                      "typed-coalesced"))
          done);
      Alcotest.(check int)
        "50 concurrent Typed.remember misses -> 1 compute" 1
        (Atomic.get typed_calls);

      (* 3. Raised exception propagates and is NOT cached *)
      let err_calls = Atomic.make 0 in
      let got_exn =
        try
          ignore
            (cache.remember ~key:"err:key" ~ttl_s:60.0 (fun () ->
                 ignore (Atomic.fetch_and_add err_calls 1);
                 failwith "upstream down"));
          false
        with Failure _ -> true
      in
      Alcotest.(check bool) "exception propagated" true got_exn;
      Alcotest.(check (option string))
        "error not cached" None (cache.get ~key:"err:key");
      let recovered =
        cache.remember ~key:"err:key" ~ttl_s:60.0 (fun () ->
            ignore (Atomic.fetch_and_add err_calls 1);
            "recovered")
      in
      Alcotest.(check string) "recomputed after error" "recovered" recovered;
      Alcotest.(check int) "err_calls=2" 2 (Atomic.get err_calls);

      (* 4. Follower timeout does NOT cancel leader *)
      let leader_started_p, leader_started_r = Eio.Promise.create () in
      let follower_timed_out = ref false in
      let leader_val = ref "" in
      Eio.Switch.run (fun sw ->
          Eio.Fiber.fork ~sw (fun () ->
              leader_val :=
                cache.remember ~key:"follower:cancel" ~ttl_s:60.0 (fun () ->
                    Eio.Promise.resolve leader_started_r ();
                    Eio.Time.sleep clock 0.08;
                    "leader-finished"));
          Eio.Fiber.fork ~sw (fun () ->
              Eio.Promise.await leader_started_p;
              match
                Eio.Time.with_timeout clock 0.01 (fun () ->
                    Ok
                      (cache.remember ~key:"follower:cancel" ~ttl_s:60.0
                         (fun () -> "should-not-run")))
              with
              | Error `Timeout -> follower_timed_out := true
              | Ok _ -> ()));
      Alcotest.(check bool) "follower timed out" true !follower_timed_out;
      Alcotest.(check string)
        "leader completed despite follower timeout" "leader-finished"
        !leader_val;

      (* 5. Leader cancellation hands leadership cleanly to a live follower *)
      let first_leader_entered_p, first_leader_entered_r =
        Eio.Promise.create ()
      in
      let handoff_calls = Atomic.make 0 in
      let follower_result = ref "" in
      let leader_cancelled = ref false in
      Eio.Switch.run (fun sw ->
          Eio.Fiber.fork ~sw (fun () ->
              match
                Eio.Time.with_timeout clock 0.02 (fun () ->
                    Ok
                      (cache.remember ~key:"leader:handoff" ~ttl_s:60.0
                         (fun () ->
                           let n = Atomic.fetch_and_add handoff_calls 1 + 1 in
                           if n = 1 then
                             Eio.Promise.resolve first_leader_entered_r ();
                           Eio.Time.sleep clock 0.2;
                           "from-leader-1")))
              with
              | Error `Timeout -> leader_cancelled := true
              | Ok _ -> ());
          Eio.Fiber.fork ~sw (fun () ->
              Eio.Promise.await first_leader_entered_p;
              follower_result :=
                cache.remember ~key:"leader:handoff" ~ttl_s:60.0 (fun () ->
                    ignore (Atomic.fetch_and_add handoff_calls 1);
                    "from-follower-promoted")));
      Alcotest.(check bool) "initial leader cancelled" true !leader_cancelled;
      Alcotest.(check string)
        "live follower took over leadership and succeeded"
        "from-follower-promoted" !follower_result;
      Alcotest.(check (option string))
        "cache populated by promoted follower" (Some "from-follower-promoted")
        (cache.get ~key:"leader:handoff"))

let test_single_flight_typed_groups () =
  Eio_main.run (fun stdenv ->
      let clock = Eio.Stdenv.clock stdenv in
      let int_group : int Cache.Single_flight.group =
        Cache.Single_flight.create ()
      in
      let str_group : string Cache.Single_flight.group =
        Cache.Single_flight.create ()
      in
      (* 1. Concurrent deduplication across distinct typed groups sharing the same key *)
      let int_calls = Atomic.make 0 in
      let str_calls = Atomic.make 0 in
      let int_results = Array.make 10 0 in
      let str_results = Array.make 10 "" in
      Eio.Switch.run (fun sw ->
          for i = 0 to 9 do
            Eio.Fiber.fork ~sw (fun () ->
                int_results.(i) <-
                  Cache.Single_flight.run int_group ~key:"shared" (fun () ->
                      ignore (Atomic.fetch_and_add int_calls 1);
                      Eio.Time.sleep clock 0.02;
                      42));
            Eio.Fiber.fork ~sw (fun () ->
                str_results.(i) <-
                  Cache.Single_flight.run str_group ~key:"shared" (fun () ->
                      ignore (Atomic.fetch_and_add str_calls 1);
                      Eio.Time.sleep clock 0.02;
                      "forty-two"))
          done);
      Alcotest.(check int)
        "int_group coalesced 10 fibers into 1 compute" 1 (Atomic.get int_calls);
      Alcotest.(check int)
        "str_group coalesced 10 fibers into 1 compute" 1 (Atomic.get str_calls);
      Array.iter
        (fun v -> Alcotest.(check int) "all int fibers got 42" 42 v)
        int_results;
      Array.iter
        (fun v ->
          Alcotest.(check string)
            "all string fibers got forty-two" "forty-two" v)
        str_results;

      (* 2. Exception propagates to both leader and concurrent followers and clears slot *)
      let err_group : int Cache.Single_flight.group =
        Cache.Single_flight.create ()
      in
      let err_started_p, err_started_r = Eio.Promise.create () in
      let err_calls = Atomic.make 0 in
      let leader_failed = ref false in
      let follower_failed = ref false in
      Eio.Switch.run (fun sw ->
          Eio.Fiber.fork ~sw (fun () ->
              try
                ignore
                  (Cache.Single_flight.run err_group ~key:"boom" (fun () ->
                       ignore (Atomic.fetch_and_add err_calls 1);
                       Eio.Promise.resolve err_started_r ();
                       Eio.Time.sleep clock 0.02;
                       failwith "single-flight-failure"))
              with Failure msg ->
                leader_failed := String.equal msg "single-flight-failure");
          Eio.Fiber.fork ~sw (fun () ->
              Eio.Promise.await err_started_p;
              try
                ignore
                  (Cache.Single_flight.run err_group ~key:"boom" (fun () -> 99))
              with Failure msg ->
                follower_failed := String.equal msg "single-flight-failure"));
      Alcotest.(check int)
        "failing compute ran once for leader and follower" 1
        (Atomic.get err_calls);
      Alcotest.(check bool) "leader received exception" true !leader_failed;
      Alcotest.(check bool) "follower received exception" true !follower_failed;
      let recovered =
        Cache.Single_flight.run err_group ~key:"boom" (fun () -> 7)
      in
      Alcotest.(check int) "slot cleared after failure" 7 recovered)

let test_cache_driver_locality_and_tiered_inheritance () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let l1 = Camavel.Cache.in_memory ~clock () in
  let store = Hashtbl.create 8 in
  let[@warning "-16"] increment ~key ?(by = 1L) ~ttl_s:_ =
    let cur =
      Hashtbl.find_opt store key |> Option.value ~default:"0" |> Int64.of_string
    in
    let nxt = Int64.add cur by in
    Hashtbl.replace store key (Int64.to_string nxt);
    nxt
  in
  let l2 =
    Camavel.Cache.Driver.make ~driver_name:"redis"
      ~locality:Camavel.Cache.Shared_multi_instance
      ~get:(fun ~key -> Hashtbl.find_opt store key)
      ~put:(fun ~key ~ttl_s:_ v -> Hashtbl.replace store key v)
      ~remember:(fun ~key ~ttl_s:_ f ->
        match Hashtbl.find_opt store key with
        | Some v -> v
        | None ->
            let v = f () in
            Hashtbl.replace store key v;
            v)
      ~forget:(fun ~key -> Hashtbl.remove store key)
      ~flush:(fun () -> Hashtbl.clear store)
      ~increment
  in
  Alcotest.(check bool)
    "custom redis driver reports Shared_multi_instance" true
    (Camavel.Cache.locality l2 = Camavel.Cache.Shared_multi_instance);
  let tiered = Camavel.Cache.Tiered.make ~l1 ~l2 ~l1_max_ttl_s:5.0 in
  Alcotest.(check string) "tiered driver_name" "tiered_redis" tiered.driver_name;
  Alcotest.(check bool)
    "tiered inherits Shared_multi_instance" true
    (Camavel.Cache.locality tiered = Camavel.Cache.Shared_multi_instance);
  (try
     ignore (Camavel.Cache.Tiered.make ~l1 ~l2 ~l1_max_ttl_s:0.0);
     Alcotest.fail "zero l1_max_ttl_s accepted"
   with Invalid_argument _ -> ());
  (try
     ignore (Camavel.Cache.Tiered.make ~l1 ~l2 ~l1_max_ttl_s:Float.nan);
     Alcotest.fail "nan l1_max_ttl_s accepted"
   with Invalid_argument _ -> ());
  tiered.put ~key:"tiered:key" ~ttl_s:10.0 "value";
  Alcotest.(check (option string))
    "tiered writes l1" (Some "value") (l1.get ~key:"tiered:key");
  Alcotest.(check (option string))
    "tiered writes l2" (Some "value") (l2.get ~key:"tiered:key");
  l1.forget ~key:"tiered:key";
  Alcotest.(check (option string))
    "tiered l2 read repopulates l1" (Some "value")
    (tiered.get ~key:"tiered:key");
  Alcotest.(check (option string))
    "tiered l1 repopulated" (Some "value") (l1.get ~key:"tiered:key");
  ignore (tiered.increment ~key:"tiered:counter" ~by:2L ~ttl_s:10.0);
  Alcotest.(check (option string))
    "tiered increment delegates to l2" (Some "2")
    (l2.get ~key:"tiered:counter");
  tiered.forget ~key:"tiered:key";
  Alcotest.(check (option string))
    "tiered forget removes l1" None (l1.get ~key:"tiered:key");
  Alcotest.(check (option string))
    "tiered forget removes l2" None (l2.get ~key:"tiered:key");
  tiered.put ~key:"tiered:flush" ~ttl_s:10.0 "v";
  tiered.flush ();
  Alcotest.(check (option string))
    "tiered flush l1" None
    (l1.get ~key:"tiered:flush");
  Alcotest.(check (option string))
    "tiered flush l2" None
    (l2.get ~key:"tiered:flush")

let test_cache_validation_and_increment () =
  Eio_main.run @@ fun _stdenv ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  Alcotest.(check (result string string))
    "validate_key with prefix" (Ok "app:key")
    (Result.map_error
       (fun _ -> "invalid")
       (Ok (Cache.validate_key ~prefix:"app" "key")));
  Alcotest.(check string)
    "validate_key empty prefix" "key"
    (Cache.validate_key ~prefix:"" "key");
  List.iter
    (fun (label, f) ->
      match f () with
      | _ -> Alcotest.fail (label ^ " was accepted")
      | exception Invalid_argument _ -> ())
    [
      ( "control prefix",
        fun () -> ignore (Cache.validate_key ~prefix:"a\001b" "key") );
      ( "combined too long",
        fun () ->
          ignore
            (Cache.validate_key ~prefix:(String.make 300 'p')
               (String.make 300 'k')) );
      ("empty key", fun () -> ignore (Cache.validate_key ""));
      ( "memory max_entries",
        fun () -> ignore (Cache.Memory.create ~clock ~max_entries:0 ()) );
      ( "memory control prefix",
        fun () -> ignore (Cache.Memory.create ~clock ~prefix:"a\001b" ()) );
      ( "empty driver name",
        fun () ->
          ignore
            (Cache.Driver.make ~driver_name:" " ~locality:Cache.Process_local
               ~get:(fun ~key:_ -> None)
               ~put:(fun ~key:_ ~ttl_s:_ _ -> ())
               ~remember:(fun ~key:_ ~ttl_s:_ f -> f ())
               ~forget:(fun ~key:_ -> ())
               ~flush:(fun () -> ())
               ~increment:(fun ~key:_ ?by:_ ~ttl_s:_ -> 0L)) );
    ];

  let mem = Cache.Memory.create ~clock ~prefix:"inc" ~max_entries:8 () in
  let svc = Cache.Memory.service mem in
  Alcotest.(check int64)
    "increment creates at by" 5L
    (svc.increment ~key:"counter" ~by:5L ~ttl_s:60.0);
  Alcotest.(check int64)
    "increment adds" 8L
    (svc.increment ~key:"counter" ~by:3L ~ttl_s:60.0);
  svc.put ~key:"non-int" ~ttl_s:60.0 "not-a-number";
  Alcotest.(check int64)
    "increment resets non-integer values" 2L
    (svc.increment ~key:"non-int" ~by:2L ~ttl_s:60.0);
  Alcotest.(check int64)
    "zero ttl increment does not persist" 7L
    (svc.increment ~key:"ephemeral" ~by:7L ~ttl_s:0.0);
  Alcotest.(check (option string))
    "ephemeral increment not stored" None (svc.get ~key:"ephemeral");
  Eio_mock.Clock.set_time mock_clock 1_700_000_100.0;
  Alcotest.(check int64)
    "expired increment restarts at by" 4L
    (svc.increment ~key:"counter" ~by:4L ~ttl_s:60.0);
  svc.forget ~key:"counter";
  Alcotest.(check (option string))
    "forget removes key" None (svc.get ~key:"counter");
  svc.put ~key:"to-flush" ~ttl_s:60.0 "v";
  svc.flush ();
  Alcotest.(check (option string))
    "flush clears memory cache" None (svc.get ~key:"to-flush");

  let custom_calls = ref 0 in
  let custom =
    Cache.Driver.make ~driver_name:"  custom  "
      ~locality:Cache.Shared_multi_instance
      ~get:(fun ~key:_ -> None)
      ~put:(fun ~key:_ ~ttl_s:_ _ -> incr custom_calls)
      ~remember:(fun ~key:_ ~ttl_s:_ f -> f ())
      ~forget:(fun ~key:_ -> ())
      ~flush:(fun () -> ())
      ~increment:(fun ~key:_ ?by:_ ~ttl_s:_ -> 0L)
  in
  Alcotest.(check string) "driver name trimmed" "custom" custom.driver_name;
  Alcotest.(check bool)
    "custom locality registered" true
    (Cache.locality custom = Cache.Shared_multi_instance);
  custom.put ~key:"x" ~ttl_s:1.0 "v";
  Alcotest.(check int) "custom put invoked" 1 !custom_calls;
  custom.remember ~key:"x" ~ttl_s:1.0 (fun () -> "one") |> ignore;
  custom.forget ~key:"x";
  custom.flush ();
  Alcotest.(check int64)
    "custom increment" 0L
    (custom.increment ~key:"x" ~by:1L ~ttl_s:1.0);

  let local_l1 = Cache.in_memory ~clock () in
  let local_l2 = Cache.in_memory ~clock () in
  let tiered_local =
    Cache.Tiered.make ~l1:local_l1 ~l2:local_l2 ~l1_max_ttl_s:5.0
  in
  Alcotest.(check bool)
    "tiered over Process_local L2 inherits Process_local" true
    (Cache.locality tiered_local = Cache.Process_local);
  let tiered_shared =
    Cache.Tiered.make ~l1:local_l1 ~l2:custom ~l1_max_ttl_s:5.0
  in
  Alcotest.(check bool)
    "tiered over Shared_multi_instance L2 inherits Shared_multi_instance" true
    (Cache.locality tiered_shared = Cache.Shared_multi_instance)

let () =
  Alcotest.run "test_cache_tiers"
    [
      ( "Memory_lru_and_sql_shared",
        [
          Alcotest.test_case
            "Cache.Memory LRU+TTL, Cache.Sql multi-instance coherence + \
             increment + prune, and Config validation"
            `Quick test_memory_lru_and_sql_shared;
          Alcotest.test_case
            "Cache.Driver locality ephemeron and Tiered inheritance" `Quick
            test_cache_driver_locality_and_tiered_inheritance;
          Alcotest.test_case
            "validation, prefixing, increment, forget, and flush" `Quick
            test_cache_validation_and_increment;
        ] );
      ( "Typed_contract_and_schema_drift",
        [
          Alcotest.test_case
            "Cache.Typed Contract.t round-trip, get_strict errors, \
             self-healing drift, and Cache.Tiered l1_max_ttl_s"
            `Quick test_typed_contract_and_schema_drift;
        ] );
      ( "Single_flight_stampede_and_cancel",
        [
          Alcotest.test_case
            "50-fiber stampede coalescing, exception non-caching, follower \
             isolation, and leader cancellation handoff"
            `Quick test_single_flight_stampede_and_cancel;
          Alcotest.test_case
            "typed Single_flight.group deduplication, distinct types on shared \
             key, and follower exception propagation"
            `Quick test_single_flight_typed_groups;
        ] );
    ]
