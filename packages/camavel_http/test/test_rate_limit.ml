module Http = Camavel_http
module Rate_limit = Http.Rate_limit
module Trusted_proxy = Http.Trusted_proxy
module Session = Http.Session
module Session_store = Http.Session_store
module Db = Camavel_db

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

let read_file path = In_channel.with_open_bin path In_channel.input_all

let split_simple_sql sql =
  String.split_on_char ';' sql
  |> List.map String.trim
  |> List.filter (fun s -> s <> "")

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

let with_sqlite_0008 f =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_rl_test_%s.sqlite3" (next_uid ()))
  in
  let uri = Uri.of_string ("sqlite3://" ^ path) in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun p -> if Sys.file_exists p then try Sys.remove p with _ -> ())
        [ path; path ^ "-wal"; path ^ "-shm" ])
    (fun () ->
      let sql =
        read_file
          (Filename.concat (find_migrations_dir ())
             "0008_create_cache_and_scheduler_locks.sqlite.sql")
      in
      Result.get_ok
        (Db.Pool.Admin.sqlite_exec_statements ~file_path:path
           ("PRAGMA journal_mode = WAL" :: "PRAGMA busy_timeout = 5000"
          :: split_simple_sql sql));
      let config = Db.Pool.default_config ~max_size:4 uri in
      Db.Pool.with_pool ~sw ~clock:stdenv#clock ~stdenv ~config (fun pool ->
          f ~dialect_name:"sqlite" ~sw ~stdenv pool))

let with_pg_0008_opt f =
  match pg_url_opt () with
  | None -> ()
  | Some base_url ->
      let base_uri = Uri.of_string base_url in
      let admin_conninfo = Db.Pool.Admin.pg_conninfo_of_uri base_uri in
      let db_name = "camavel_rl_" ^ next_uid () in
      Result.get_ok
        (Db.Pool.Admin.pg_exec ~conninfo:admin_conninfo
           (Printf.sprintf "CREATE DATABASE %s" db_name));
      let db_url = Uri.with_path base_uri ("/" ^ db_name) |> Uri.to_string in
      Fun.protect
        ~finally:(fun () ->
          ignore
            (Db.Pool.Admin.pg_exec ~conninfo:admin_conninfo
               (Printf.sprintf
                  "SELECT pg_terminate_backend(pid) FROM pg_stat_activity \
                   WHERE datname = '%s' AND pid <> pg_backend_pid()"
                  db_name));
          ignore
            (Db.Pool.Admin.pg_exec ~conninfo:admin_conninfo
               (Printf.sprintf "DROP DATABASE IF EXISTS %s" db_name)))
        (fun () ->
          let sql =
            read_file
              (Filename.concat (find_migrations_dir ())
                 "0008_create_cache_and_scheduler_locks.sql")
          in
          Result.get_ok
            (Db.Pool.Admin.pg_exec
               ~conninfo:
                 (Db.Pool.Admin.pg_conninfo_of_uri (Uri.of_string db_url))
               sql);
          Eio_main.run @@ fun stdenv ->
          Eio.Switch.run @@ fun sw ->
          let config =
            Db.Pool.default_config ~max_size:8 (Uri.of_string db_url)
          in
          Db.Pool.with_pool ~sw ~clock:stdenv#clock ~stdenv ~config (fun pool ->
              f ~dialect_name:"postgres" ~sw ~stdenv pool))

let contains_sub haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let ok_handler _req = Http.Response.text Http.Status.ok "ok"

let test_distributed_sql_and_memory_parity () =
  let run_sql_case ~dialect_name ~sw ~stdenv:_ pool =
    let mock_clock = Eio_mock.Clock.make () in
    Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
    let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
    let hmac_subkey = "0123456789abcdef0123456789abcdef" in
    (* Two independent HTTP handler instances sharing one DB pool *)
    let store_a = Rate_limit.Store.sql ~clock ~hmac_subkey pool in
    let store_b = Rate_limit.Store.sql ~clock ~hmac_subkey pool in
    let rule =
      Rate_limit.Rule.fixed_window ~name:"api.burst" ~limit:15 ~window_s:60
        ~key_by:(Rate_limit.Key_by.ip ()) ()
    in
    let handler_a = Rate_limit.middleware ~store:store_a rule ok_handler in
    let handler_b = Rate_limit.middleware ~store:store_b rule ok_handler in

    (* 40 concurrent requests across the two handler instances *)
    let statuses = Array.make 40 0 in
    let remainings = Array.make 40 None in
    let limits = Array.make 40 None in
    let resets = Array.make 40 None in
    Eio.Switch.run (fun req_sw ->
        for i = 0 to 39 do
          Eio.Fiber.fork ~sw:req_sw (fun () ->
              let h = if i mod 2 = 0 then handler_a else handler_b in
              let req =
                Http.Request.make_test ~sw ~client_addr:"198.51.100.77:54321"
                  Camavel_shared.Route.Method.GET "/api/posts"
              in
              let resp = h req in
              statuses.(i) <- Http.Response.status resp;
              limits.(i) <- Http.Response.header resp "X-RateLimit-Limit";
              remainings.(i) <-
                Http.Response.header resp "X-RateLimit-Remaining";
              resets.(i) <- Http.Response.header resp "X-RateLimit-Reset")
        done);
    let admitted =
      Array.fold_left (fun acc s -> if s = 200 then acc + 1 else acc) 0 statuses
    in
    let rejected =
      Array.fold_left (fun acc s -> if s = 429 then acc + 1 else acc) 0 statuses
    in
    Alcotest.(check int) (dialect_name ^ " 15 admitted") 15 admitted;
    Alcotest.(check int) (dialect_name ^ " 25 rejected with 429") 25 rejected;
    for i = 0 to 39 do
      Alcotest.(check (option string))
        (dialect_name ^ " X-RateLimit-Limit=15")
        (Some "15") limits.(i);
      Alcotest.(check bool)
        (dialect_name ^ " X-RateLimit-Remaining present")
        true
        (Option.is_some remainings.(i));
      Alcotest.(check (option string))
        (dialect_name ^ " X-RateLimit-Reset=1700000060")
        (Some "1700000060") resets.(i)
    done;

    (* Verify stored bucket_key is HMAC-SHA256 digest and does not expose raw IP *)
    let list_keys_req =
      Caqti_request.Infix.(
        (Caqti_type.unit ->* Caqti_type.string)
        @@ "SELECT bucket_key FROM rate_limit_windows")
    in
    let keys = Db.Query.On_pool.collect_list pool list_keys_req () in
    Alcotest.(check int)
      (dialect_name ^ " 1 stored bucket")
      1 (List.length keys);
    let stored_key = List.hd keys in
    Alcotest.(check bool)
      (dialect_name ^ " bucket_key starts with api.burst:")
      true
      (String.starts_with ~prefix:"api.burst:" stored_key);
    Alcotest.(check bool)
      (dialect_name ^ " bucket_key does not contain raw IP")
      false
      (contains_sub stored_key "198.51.100.77");
    Alcotest.(check int)
      (dialect_name ^ " bucket_key length = prefix + 64 hex")
      (String.length "api.burst:" + 64)
      (String.length stored_key);

    (* Window reset cleanly after expiry + prune_expired *)
    Eio_mock.Clock.set_time mock_clock 1_700_000_061.0;
    let req_after =
      Http.Request.make_test ~sw ~client_addr:"198.51.100.77:54321"
        Camavel_shared.Route.Method.GET "/api/posts"
    in
    let resp_after = handler_a req_after in
    Alcotest.(check int)
      (dialect_name ^ " admitted after window reset")
      200
      (Http.Response.status resp_after);
    Alcotest.(check (option string))
      (dialect_name ^ " remaining=14 after reset")
      (Some "14")
      (Http.Response.header resp_after "X-RateLimit-Remaining");

    (* Integer overflow clamping at 2_147_483_647 *)
    let huge_rule =
      Rate_limit.Rule.fixed_window ~name:"flood.clamp" ~limit:10 ~window_s:60
        ~cost:1_500_000_000 ~key_by:(Rate_limit.Key_by.ip ()) ()
    in
    let d1 = Rate_limit.Store.check store_a huge_rule ~actor_key:"ip:1.2.3.4" in
    let d2 = Rate_limit.Store.check store_a huge_rule ~actor_key:"ip:1.2.3.4" in
    Alcotest.(check bool) (dialect_name ^ " huge d1 rejected") false d1.allowed;
    Alcotest.(check bool)
      (dialect_name ^ " huge d2 clamped without DB overflow")
      false d2.allowed;

    (* prune_expired removes expired rows *)
    let prune_future = Option.get (Ptime.of_float_s 1_700_001_000.0) in
    let pruned = Rate_limit.prune_expired ~now:prune_future pool in
    Alcotest.(check bool)
      (dialect_name ^ " pruned >= 2 windows")
      true (pruned >= 2)
  in
  if Db.Pool.sqlite_version_supported () then with_sqlite_0008 run_sql_case
  else
    Printf.eprintf
      "SKIP: rate-limit SQLite coverage requires SQLite %s (RETURNING); linked \
       SQLite is %s\n\
       %!"
      Db.Pool.sqlite_minimum_version
      (Db.Pool.sqlite_version ());
  with_pg_0008_opt run_sql_case;

  (* Memory store parity with Eio_mock.Clock and overflow clamping *)
  Eio_main.run (fun _stdenv ->
      let mock_clock = Eio_mock.Clock.make () in
      Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
      let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
      let mem = Rate_limit.Store.in_memory ~clock () in
      let rule =
        Rate_limit.Rule.fixed_window ~name:"mem.test" ~limit:3 ~window_s:30
          ~key_by:(Rate_limit.Key_by.ip ()) ()
      in
      let small = Rate_limit.Store.in_memory ~clock ~max_buckets:2 () in
      let remaining actor_key =
        (Rate_limit.Store.check small rule ~actor_key).remaining
      in
      List.iter
        (fun key -> ignore (remaining key))
        [ "first"; "second"; "first"; "third" ];
      Alcotest.(check int) "retain recently used" 0 (remaining "first");
      Alcotest.(check int) "oldest was evicted" 2 (remaining "second");
      Rate_limit.Store.reset small ~limiter:"mem.test" ~actor_key:"first";
      Alcotest.(check int)
        "reset clears recency and expiry" 2 (remaining "first");
      for expected_rem = 2 downto 0 do
        let d = Rate_limit.Store.check mem rule ~actor_key:"ip:10.0.0.1" in
        Alcotest.(check bool) "mem allowed" true d.allowed;
        Alcotest.(check int) "mem remaining" expected_rem d.remaining
      done;
      let d4 = Rate_limit.Store.check mem rule ~actor_key:"ip:10.0.0.1" in
      Alcotest.(check bool) "mem 4th rejected" false d4.allowed;
      Alcotest.(check int) "mem retry_after_s=30" 30 d4.retry_after_s;
      Eio_mock.Clock.set_time mock_clock 1_700_000_031.0;
      let d5 = Rate_limit.Store.check mem rule ~actor_key:"ip:10.0.0.1" in
      Alcotest.(check bool) "mem resets after 30s" true d5.allowed;
      Alcotest.(check int) "mem remaining=2 after reset" 2 d5.remaining)

let attach_authenticated_session ~user_id_str req =
  let uid = Result.get_ok (Camavel_shared.Ids.User_id.of_string user_id_str) in
  let sess = Session.Internal.fresh_at ~now_s:1_700_000_000.0 in
  Session.set_principal sess
    (Some
       {
         Session.Principal.user_id = uid;
         email = "u@example.test";
         email_verified_at = None;
       });
  Http.Request.with_attr Session_store.Middleware.session_key sess req

let test_key_extractors_and_spoof_resistance () =
  Eio_main.run (fun _stdenv ->
      Eio.Switch.run (fun sw ->
          let mock_clock = Eio_mock.Clock.make () in
          Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
          let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
          let store = Rate_limit.Store.in_memory ~clock () in

          (* 1. Untrusted peer cannot spoof X-Forwarded-For to bypass IP limit *)
          let trusted = Result.get_ok (Trusted_proxy.parse_csv "10.0.0.0/8") in
          let ip_rule =
            Rate_limit.Rule.fixed_window ~name:"ip.spoof" ~limit:2 ~window_s:60
              ~key_by:(Rate_limit.Key_by.ip ~proxies:trusted ())
              ()
          in
          let handler =
            Trusted_proxy.middleware trusted
              (Rate_limit.middleware ~store ip_rule ok_handler)
          in
          (* Attacker from untrusted peer 203.0.113.9 rotates X-Forwarded-For *)
          let send_spoofed fake_ip =
            let req =
              Http.Request.make_test ~sw ~client_addr:"203.0.113.9:1111"
                ~headers:[ ("X-Forwarded-For", fake_ip) ]
                Camavel_shared.Route.Method.GET "/posts"
            in
            Http.Response.status (handler req)
          in
          Alcotest.(check int) "untrusted #1 ok" 200 (send_spoofed "1.1.1.1");
          Alcotest.(check int) "untrusted #2 ok" 200 (send_spoofed "2.2.2.2");
          Alcotest.(check int)
            "untrusted #3 with spoofed XFF still hits 429" 429
            (send_spoofed "3.3.3.3");

          (* Trusted reverse proxy 10.0.0.5 hops ARE honored *)
          let send_via_proxy real_client =
            let req =
              Http.Request.make_test ~sw ~client_addr:"10.0.0.5:2222"
                ~headers:[ ("X-Forwarded-For", real_client ^ ", 10.0.0.9") ]
                Camavel_shared.Route.Method.GET "/posts"
            in
            Http.Response.status (handler req)
          in
          Alcotest.(check int)
            "trusted client A #1" 200
            (send_via_proxy "198.51.100.1");
          Alcotest.(check int)
            "trusted client A #2" 200
            (send_via_proxy "198.51.100.1");
          Alcotest.(check int)
            "trusted client A #3 -> 429" 429
            (send_via_proxy "198.51.100.1");
          Alcotest.(check int)
            "trusted client B #1 -> 200" 200
            (send_via_proxy "198.51.100.2");

          (* 2. Key_by.user_or_ip isolates authenticated User_id.t quotas from guest NAT IP *)
          let nat_rule =
            Rate_limit.Rule.fixed_window ~name:"nat.iso" ~limit:1 ~window_s:60
              ~key_by:(Rate_limit.Key_by.user_or_ip ())
              ()
          in
          let nat_handler = Rate_limit.middleware ~store nat_rule ok_handler in
          let make_nat_req ?user_id () =
            let base =
              Http.Request.make_test ~sw ~client_addr:"198.51.100.50:4444"
                Camavel_shared.Route.Method.GET "/api/posts"
            in
            match user_id with
            | None -> base
            | Some uid -> attach_authenticated_session ~user_id_str:uid base
          in
          (* Guest uses up the NAT IP bucket *)
          Alcotest.(check int)
            "guest #1 ok" 200
            (Http.Response.status (nat_handler (make_nat_req ())));
          Alcotest.(check int)
            "guest #2 -> 429" 429
            (Http.Response.status (nat_handler (make_nat_req ())));
          (* Authenticated user 1 on SAME NAT IP has isolated quota *)
          let u1 = "01950000-0000-7000-8000-000000000001" in
          let u2 = "01950000-0000-7000-8000-000000000002" in
          Alcotest.(check int)
            "user1 #1 ok on saturated NAT" 200
            (Http.Response.status (nat_handler (make_nat_req ~user_id:u1 ())));
          Alcotest.(check int)
            "user1 #2 -> 429" 429
            (Http.Response.status (nat_handler (make_nat_req ~user_id:u1 ())));
          Alcotest.(check int)
            "user2 #1 ok on same NAT" 200
            (Http.Response.status (nat_handler (make_nat_req ~user_id:u2 ())));

          (* 3. Key_by.user_only bypasses guests *)
          Alcotest.(check bool)
            "user_only bypasses guest" true
            (Rate_limit.Key_by.user_only (make_nat_req ()) = `Bypass);

          (* 4. middleware_many enforces stacked burst + sustained rules *)
          let burst =
            Rate_limit.Rule.fixed_window ~name:"stack.burst" ~limit:2
              ~window_s:10 ~key_by:(Rate_limit.Key_by.ip ()) ()
          in
          let sustained =
            Rate_limit.Rule.fixed_window ~name:"stack.sustained" ~limit:4
              ~window_s:60 ~key_by:(Rate_limit.Key_by.ip ()) ()
          in
          let stacked =
            Rate_limit.middleware_many ~store [ burst; sustained ] ok_handler
          in
          let call_stack () =
            stacked
              (Http.Request.make_test ~sw ~client_addr:"192.0.2.10:5555"
                 Camavel_shared.Route.Method.GET "/api/posts")
          in
          let r1 = call_stack () in
          Alcotest.(check int) "stack #1 ok" 200 (Http.Response.status r1);
          Alcotest.(check (option string))
            "stack #1 reports strictest remaining (burst: 1)" (Some "1")
            (Http.Response.header r1 "X-RateLimit-Remaining");
          Alcotest.(check int)
            "stack #2 ok" 200
            (Http.Response.status (call_stack ()));
          (* 3rd within 10s hits burst rule *)
          let r3 = call_stack () in
          Alcotest.(check int)
            "stack #3 hits burst 429" 429 (Http.Response.status r3);
          (* Advance 11s: burst resets, sustained still has 2 left *)
          Eio_mock.Clock.set_time mock_clock 1_700_000_011.0;
          Alcotest.(check int)
            "stack #4 ok after burst reset" 200
            (Http.Response.status (call_stack ()));
          Alcotest.(check int)
            "stack #5 ok (sustained=4/4)" 200
            (Http.Response.status (call_stack ()));
          (* Advance another 11s: burst resets again, but sustained is exhausted! *)
          Eio_mock.Clock.set_time mock_clock 1_700_000_022.0;
          let r6 = call_stack () in
          Alcotest.(check int)
            "stack #6 hits sustained 429" 429 (Http.Response.status r6)))

let test_rule_validation () =
  let key_by = Rate_limit.Key_by.ip () in
  let raises label f =
    match f () with
    | _ -> Alcotest.fail (label ^ " was accepted")
    | exception Invalid_argument _ -> ()
  in
  raises "empty rule name" (fun () ->
      ignore
        (Rate_limit.Rule.fixed_window ~name:"" ~limit:1 ~window_s:60 ~key_by ()));
  raises "uppercase rule name" (fun () ->
      ignore
        (Rate_limit.Rule.fixed_window ~name:"Bad" ~limit:1 ~window_s:60 ~key_by
           ()));
  raises "zero limit" (fun () ->
      ignore
        (Rate_limit.Rule.fixed_window ~name:"ok" ~limit:0 ~window_s:60 ~key_by
           ()));
  raises "zero window" (fun () ->
      ignore
        (Rate_limit.Rule.fixed_window ~name:"ok" ~limit:1 ~window_s:0 ~key_by ()));
  raises "zero cost" (fun () ->
      ignore
        (Rate_limit.Rule.fixed_window ~name:"ok" ~limit:1 ~window_s:60 ~cost:0
           ~key_by ()));
  let per_minute =
    Rate_limit.Rule.per_minute ~name:"per.minute" ~limit:5 ~key_by
  in
  Alcotest.(check int) "per_minute window" 60 per_minute.window_s;
  let per_hour = Rate_limit.Rule.per_hour ~name:"per.hour" ~limit:5 ~key_by in
  Alcotest.(check int) "per_hour window" 3600 per_hour.window_s;
  let custom = Rate_limit.Key_by.custom (fun _ -> `Key "custom:value") in
  let req = Camavel_http.Request.make_test Camavel_http.Method.GET "/" in
  match custom req with
  | `Key "custom:value" -> ()
  | _ -> Alcotest.fail "custom key extractor mismatch"

let test_ipv6_network_key () =
  let check name want addr =
    Alcotest.(check string) name want (Trusted_proxy.throttle_key addr)
  in
  check "IPv6 maps to its /64" "2001:db8:1:2::/64" "2001:db8:1:2:aaaa::1";
  check "same /64" "2001:db8:1:2::/64" "2001:0db8:1:2:ffff:1:2:3";
  check "next /64 differs" "2001:db8:1:3::/64" "2001:db8:1:3::1";
  check "IPv4 stays individual" "203.0.113.7" "203.0.113.7";
  check "IPv4-mapped is IPv4" "203.0.113.7" "::ffff:203.0.113.7";
  check "non-address text" "unix" "unix"

let () =
  Alcotest.run "test_rate_limit"
    [
      ( "Distributed_sql_and_memory_parity",
        [
          Alcotest.test_case
            "40 concurrent requests across 2 handlers (15/60s), HMAC bucket \
             keys, overflow clamp, window reset, and prune"
            `Quick test_distributed_sql_and_memory_parity;
          Alcotest.test_case "rule validation and convenience windows" `Quick
            test_rule_validation;
        ] );
      ( "Key_extractors_and_spoof_resistance",
        [
          Alcotest.test_case
            "XFF spoof resistance, Trusted_proxy CIDRs, user_or_ip NAT \
             isolation, and stacked middleware_many"
            `Quick test_key_extractors_and_spoof_resistance;
          Alcotest.test_case "IPv6 clients share a /64 budget" `Quick
            test_ipv6_network_key;
        ] );
    ]
