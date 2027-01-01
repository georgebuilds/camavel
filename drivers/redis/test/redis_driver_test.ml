(* MIT License. Offline Eio mock + optional live REDIS_URL test suite for camavel_driver_redis. *)

open Camavel_driver_redis

let contains_sub ~haystack ~needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 || nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let wait_until ~clock ~timeout_s pred =
  let deadline = Eio.Time.now clock +. timeout_s in
  let rec loop () =
    if pred () then true
    else if Eio.Time.now clock >= deadline then false
    else (
      Eio.Time.sleep clock 0.01;
      loop ())
  in
  loop ()

(* ------------------------------------------------------------------ *)
(* Suite 1: Resp3_and_pool                                             *)
(* ------------------------------------------------------------------ *)

let test_resp3_qcheck_and_bounds () =
  let open QCheck2.Gen in
  let gen_safe_str = string_size ~gen:(char_range 'a' 'z') (int_range 0 24) in
  let gen_code =
    oneof_list [ "ERR"; "WRONGTYPE"; "NOSCRIPT"; "WRONGPASS"; "NOAUTH" ]
  in
  let rec gen_val depth =
    let leaves =
      [
        (2, map (fun s -> Resp3.Simple_string s) gen_safe_str);
        ( 2,
          let* code = gen_code in
          let+ message = gen_safe_str in
          Resp3.Simple_error { code; message } );
        (2, map (fun n -> Resp3.Integer n) int64);
        (3, map (fun s -> Resp3.Bulk_string s) (string_size (int_range 0 40)));
        (2, return Resp3.Null);
        (2, map (fun b -> Resp3.Boolean b) bool);
        ( 2,
          oneof_list
            [
              Resp3.Double 0.0;
              Resp3.Double 3.14159;
              Resp3.Double (-42.5);
              Resp3.Double Float.infinity;
              Resp3.Double Float.neg_infinity;
              Resp3.Double Float.nan;
            ] );
        (1, return (Resp3.Big_number "123456789012345678901234567890"));
        ( 1,
          let* code = gen_code in
          let+ message = gen_safe_str in
          Resp3.Bulk_error { code; message } );
        ( 1,
          let+ body = gen_safe_str in
          Resp3.Verbatim_string { format = "txt"; body } );
      ]
    in
    if depth <= 0 then oneof_weighted leaves
    else
      let sub = gen_val (depth - 1) in
      oneof_weighted
        (leaves
        @ [
            (2, map (fun xs -> Resp3.Array xs) (list_size (int_range 0 4) sub));
            (2, map (fun xs -> Resp3.Set xs) (list_size (int_range 0 3) sub));
            (2, map (fun xs -> Resp3.Push xs) (list_size (int_range 0 3) sub));
            ( 2,
              map
                (fun pairs -> Resp3.Map pairs)
                (list_size (int_range 0 3) (pair sub sub)) );
          ])
  in
  let prop =
    QCheck2.Test.make ~count:500 ~name:"resp3_value_roundtrip" (gen_val 3)
      (fun v ->
        let wire = Resp3.encode_value v in
        let r = Eio.Buf_read.of_string wire in
        match Resp3.read_value r with
        | Ok decoded -> Resp3.equal v decoded && Eio.Buf_read.at_end_of_input r
        | Error _ -> false)
  in
  QCheck2.Test.check_exn prop;

  (* RESP2 null bulk and null array compatibility *)
  (match Resp3.read_value (Eio.Buf_read.of_string "$-1\r\n") with
  | Ok Resp3.Null -> ()
  | _ -> Alcotest.fail "expected Null for RESP2 $-1");
  (match Resp3.read_value (Eio.Buf_read.of_string "*-1\r\n") with
  | Ok Resp3.Null -> ()
  | _ -> Alcotest.fail "expected Null for RESP2 *-1");

  (* Depth and bulk size bounds *)
  let deep = String.concat "" (List.init 40 (fun _ -> "*1\r\n")) ^ "_\r\n" in
  (match Resp3.read_value ~max_depth:8 (Eio.Buf_read.of_string deep) with
  | Error (Resp3.Depth_limit_exceeded 8) -> ()
  | _ -> Alcotest.fail "expected Depth_limit_exceeded");
  match
    Resp3.read_value ~max_bulk_bytes:10 (Eio.Buf_read.of_string "$64\r\n")
  with
  | Error (Resp3.Bulk_limit_exceeded 64) -> ()
  | _ -> Alcotest.fail "expected Bulk_limit_exceeded"

let test_config_redaction_tls_and_pool () =
  let secret_pw = "super_s3cr3t_valkey_pw_98765" in
  let cfg_tls =
    match
      Redis_config.of_uri
        (Uri.of_string
           (Printf.sprintf "rediss://svc:%s@redis.internal:6379/2" secret_pw))
    with
    | Ok c -> c
    | Error msg -> Alcotest.fail msg
  in
  let rendered_cfg = Format.asprintf "%a" Redis_config.pp cfg_tls in
  Alcotest.(check bool)
    "pp redacts password" false
    (contains_sub ~haystack:rendered_cfg ~needle:secret_pw);
  Alcotest.(check bool)
    "pp contains <REDACTED>" true
    (contains_sub ~haystack:rendered_cfg ~needle:Camavel.Secret.redacted);

  (* Applicative Config.Source decoding *)
  let src =
    Camavel.Config.Source.of_assoc
      [
        ("REDIS_URL", Printf.sprintf "redis://:%s@127.0.0.1:6379/1" secret_pw);
        ("REDIS_KEY_PREFIX", "app_test");
        ("REDIS_POOL_SIZE", "6");
        ("REDIS_CONNECT_TIMEOUT_MS", "2000");
        ("REDIS_COMMAND_TIMEOUT_MS", "3000");
      ]
  in
  (match Redis_config.decode src with
  | Ok c ->
      Alcotest.(check int) "decoded db" 1 c.database;
      Alcotest.(check int) "decoded pool_size" 6 c.pool_size;
      Alcotest.(check string) "decoded prefix" "app_test" c.key_prefix
  | Error errs -> Alcotest.fail (Camavel.Config.Boot_error.to_human_string errs));

  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  (* Fail closed when rediss:// lacks tls_upgrader *)
  (match Redis_client.create ~sw ~net ~clock cfg_tls with
  | Error (Redis_client.Tls_required _) -> ()
  | _ -> Alcotest.fail "expected Tls_required when rediss:// has no upgrader");

  let mock = Resp3_mock_server.start ~sw ~net ~clock ~password:secret_pw () in
  (* Wrong password fails with Auth_failed and redacts secret *)
  let bad_cfg =
    Result.get_ok
      (Redis_config.of_uri
         (Resp3_mock_server.uri ~password:"wrong_pw_xyz" mock))
  in
  (match Redis_client.create ~sw ~net ~clock bad_cfg with
  | Error (Redis_client.Auth_failed _ as err) ->
      let msg = Redis_client.error_to_string err in
      Alcotest.(check bool)
        "auth error does not echo secret" false
        (contains_sub ~haystack:msg ~needle:"wrong_pw_xyz")
  | _ -> Alcotest.fail "expected Auth_failed on wrong password");

  (* Valid HELLO 3 + AUTH + SELECT + 20-fiber pool stress over pool_size=4 *)
  let good_cfg =
    Result.get_ok
      (Redis_config.of_uri ~pool_size:4
         (Resp3_mock_server.uri ~db:3 ~password:secret_pw mock))
  in
  let client =
    match Redis_client.create ~sw ~net ~clock good_cfg with
    | Ok c -> c
    | Error err -> Alcotest.fail (Redis_client.error_to_string err)
  in
  (match Redis_client.ping client with
  | Ok "PONG" -> ()
  | Ok other -> Alcotest.fail ("unexpected PING: " ^ other)
  | Error err -> Alcotest.fail (Redis_client.error_to_string err));
  Eio.Fiber.all
    (List.init 20 (fun i () ->
         let k = Printf.sprintf "stress:%d" i in
         let v = Printf.sprintf "val:%d" i in
         Alcotest.(check bool)
           "set ok" true
           (Result.get_ok (Redis_client.set client ~px_ms:60_000L k v));
         Alcotest.(check (option string))
           "get ok" (Some v)
           (Result.get_ok (Redis_client.get client k))))

let test_cancelled_command_releases_pool () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let mock = Resp3_mock_server.start ~sw ~net ~clock () in
  let cfg =
    Result.get_ok
      (Redis_config.of_uri ~pool_size:1 (Resp3_mock_server.uri mock))
  in
  let client = Result.get_ok (Redis_client.create ~sw ~net ~clock cfg) in
  let cancelled =
    match
      Eio.Time.with_timeout clock 0.05 (fun () ->
          Ok (Redis_client.command client [ "SLEEP"; "1000" ]))
    with
    | Error `Timeout -> true
    | Ok _ -> false
  in
  Alcotest.(check bool) "command was cancelled by the deadline" true cancelled;
  match
    Eio.Time.with_timeout clock 1.0 (fun () -> Ok (Redis_client.ping client))
  with
  | Ok (Ok "PONG") -> ()
  | Ok (Ok other) -> Alcotest.fail ("unexpected PING: " ^ other)
  | Ok (Error err) -> Alcotest.fail (Redis_client.error_to_string err)
  | Error `Timeout ->
      Alcotest.fail "pool slot leaked after cancelling a Redis command"

let test_cancelled_pool_waiter_does_not_poison_mutex () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let mock = Resp3_mock_server.start ~sw ~net ~clock () in
  let cfg =
    Result.get_ok
      (Redis_config.of_uri ~pool_size:1 (Resp3_mock_server.uri mock))
  in
  let client = Result.get_ok (Redis_client.create ~sw ~net ~clock cfg) in
  let holder_done_p, holder_done_r = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      ignore (Redis_client.command client [ "SLEEP"; "120" ]);
      Eio.Promise.resolve holder_done_r ());
  Eio.Time.sleep clock 0.02;
  let waiter_cancelled =
    match
      Eio.Time.with_timeout clock 0.03 (fun () -> Ok (Redis_client.ping client))
    with
    | Error `Timeout -> true
    | Ok _ -> false
  in
  Alcotest.(check bool)
    "waiter cancelled while awaiting slot" true waiter_cancelled;
  Eio.Promise.await holder_done_p;
  match Redis_client.ping client with
  | Ok "PONG" -> ()
  | Ok other -> Alcotest.fail ("unexpected PING: " ^ other)
  | Error err -> Alcotest.fail (Redis_client.error_to_string err)

(* ------------------------------------------------------------------ *)
(* Suite 2: Cache_and_sessions                                         *)
(* ------------------------------------------------------------------ *)

type sample_item = { name : string; count : int64 }

let sample_contract : sample_item Camavel_shared.Contract.t =
  let open Camavel_shared.Contract in
  let ctor name count = { name; count } in
  object_ ~name:"RedisSampleItem"
    Obj.(
      make ctor
      |> field "name" string (fun x -> x.name)
      |> field "count" int64_bigint (fun x -> x.count))

let test_cache_and_sessions () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let mock = Resp3_mock_server.start ~sw ~net ~clock () in
  let cfg =
    Result.get_ok
      (Redis_config.of_uri ~key_prefix:"sq53" (Resp3_mock_server.uri mock))
  in
  let client = Result.get_ok (Redis_client.create ~sw ~net ~clock cfg) in

  (* 1. Redis_cache semantics *)
  let rcache = Redis_cache.create client in
  let cache = Redis_cache.to_cache rcache in
  Alcotest.(check string) "driver_name" "redis" cache.driver_name;
  Alcotest.(check bool)
    "locality is Shared_multi_instance" true
    (Camavel.Cache.locality cache = Camavel.Cache.Shared_multi_instance);
  let l1 = Camavel.Cache.in_memory ~clock () in
  let tiered = Camavel.Cache.Tiered.make ~l1 ~l2:cache ~l1_max_ttl_s:5.0 in
  Alcotest.(check string) "tiered driver_name" "tiered_redis" tiered.driver_name;
  Alcotest.(check bool)
    "tiered locality" true
    (Camavel.Cache.locality tiered = Camavel.Cache.Shared_multi_instance);

  (* Typed contract round-trip + schema mismatch eviction *)
  Camavel.Cache.Typed.put cache ~key:"item:1" ~ttl_s:60.0 sample_contract
    { name = "alpha"; count = 7L };
  (match Camavel.Cache.Typed.get cache ~key:"item:1" sample_contract with
  | Some v ->
      Alcotest.(check string) "name" "alpha" v.name;
      Alcotest.(check int64) "count" 7L v.count
  | None -> Alcotest.fail "expected cached typed item");
  cache.put ~key:"item:drift" ~ttl_s:60.0
    "{\"k\":\"contract\",\"c\":\"Old\",\"v\":{}}";
  Alcotest.(check bool)
    "drift evicted" true
    (Option.is_none
       (Camavel.Cache.Typed.get cache ~key:"item:drift" sample_contract));
  Alcotest.(check (option string))
    "drift key forgotten" None
    (cache.get ~key:"item:drift");

  (* Single-flight coalescing *)
  let calls = Atomic.make 0 in
  let results = ref [] in
  let r_mu = Eio.Mutex.create () in
  Eio.Fiber.all
    (List.init 10 (fun _ () ->
         let v =
           cache.remember ~key:"sf:key" ~ttl_s:60.0 (fun () ->
               Atomic.incr calls;
               Eio.Time.sleep clock 0.02;
               "coalesced")
         in
         Eio.Mutex.use_rw ~protect:true r_mu (fun () ->
             results := v :: !results)));
  Alcotest.(check int) "single-flight called once" 1 (Atomic.get calls);
  Alcotest.(check int) "all 10 fibers received result" 10 (List.length !results);

  (* Atomic Lua increment *)
  Alcotest.(check int64)
    "inc 1" 5L
    (cache.increment ~key:"ctr" ~by:5L ~ttl_s:60.0);
  Alcotest.(check int64)
    "inc 2" 8L
    (cache.increment ~key:"ctr" ~by:3L ~ttl_s:60.0);

  (* Namespace-scoped SCAN + UNLINK flush preserves unrelated keys *)
  ignore (Redis_client.set client "other_ns:keep" "safe");
  cache.flush ();
  Alcotest.(check (option string))
    "flushed cache key" None (cache.get ~key:"item:1");
  Alcotest.(check (option string))
    "unrelated key preserved" (Some "safe")
    (Result.get_ok (Redis_client.get client "other_ns:keep"));

  (* 2. Redis_session_store semantics *)
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
  let mclock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let user_alive = ref true in
  let uid =
    Result.get_ok
      (Camavel_shared.Ids.User_id.of_string
         "22222222-2222-4222-8222-222222222222")
  in
  let principal : Camavel_http.Session.Principal.t =
    {
      user_id = uid;
      email = "bob@camavel.test";
      email_verified_at = Some "2026-01-01T00:00:00Z";
    }
  in
  let policy : Camavel_http.Session_store.ttl_policy =
    {
      idle_ttl_s = 60;
      absolute_ttl_s = 300;
      remember_idle_ttl_s = 3600;
      remember_absolute_ttl_s = 7200;
    }
  in
  let rstore =
    Redis_session_store.create ~policy
      ~refresh_principal:(fun _ -> if !user_alive then Some principal else None)
      client
  in
  let store = Redis_session_store.to_store rstore in
  let sess = store.load_or_create ~clock:mclock ~cookie_value:None in
  let orig_cookie = Camavel_http.Session.id sess in
  Camavel_http.Session.put sess ~key:"draft" "v1";
  let persisted_cookie1 = Result.get_ok (store.persist ~clock:mclock sess) in
  Alcotest.(check string) "cookie1 matches id" orig_cookie persisted_cookie1;
  (* Assert ZERO raw cookie tokens stored in Redis keyspace or values *)
  List.iter
    (fun k ->
      Alcotest.(check bool)
        "raw cookie absent from key" false
        (contains_sub ~haystack:k ~needle:persisted_cookie1))
    (Resp3_mock_server.all_keys mock);
  List.iter
    (fun v ->
      Alcotest.(check bool)
        "raw cookie absent from value" false
        (contains_sub ~haystack:v ~needle:persisted_cookie1))
    (Resp3_mock_server.all_string_values mock);

  (* Fixation rotation deletes retired digest atomically *)
  let loaded =
    store.load_or_create ~clock:mclock ~cookie_value:(Some persisted_cookie1)
  in
  Camavel_http.Session.regenerate ~rotate_csrf:true loaded;
  Camavel_http.Session.set_principal loaded (Some principal);
  let rotated_cookie = Result.get_ok (store.persist ~clock:mclock loaded) in
  Alcotest.(check bool)
    "rotated id differs" false
    (String.equal persisted_cookie1 rotated_cookie);
  let old_reload =
    store.load_or_create ~clock:mclock ~cookie_value:(Some persisted_cookie1)
  in
  Alcotest.(check (option string))
    "old retired cookie yields fresh anonymous session" None
    (Camavel_http.Session.get old_reload ~key:"draft");
  let new_reload =
    store.load_or_create ~clock:mclock ~cookie_value:(Some rotated_cookie)
  in
  Alcotest.(check (option string))
    "new rotated cookie preserves data" (Some "v1")
    (Camavel_http.Session.get new_reload ~key:"draft");

  (* Create second session for same user and revoke all except rotated_cookie *)
  let sess2 = store.load_or_create ~clock:mclock ~cookie_value:None in
  Camavel_http.Session.set_principal sess2 (Some principal);
  Camavel_http.Session.set_remember_me sess2 true;
  let cookie2 = Result.get_ok (store.persist ~clock:mclock sess2) in
  let pending =
    store.load_or_create ~clock:mclock ~cookie_value:(Some cookie2)
  in
  let revoked =
    Result.get_ok
      (Redis_session_store.revoke_user_sessions
         ~except_token_hash:(Camavel_http.Session.sha256_token rotated_cookie)
         rstore ~user_id:uid)
  in
  Alcotest.(check int) "revoked 1 other session" 1 revoked;
  Alcotest.(check string)
    "no refresh after removal" ""
    (Result.get_ok (store.persist ~clock:mclock pending));
  let after_rev2 =
    store.load_or_create ~clock:mclock ~cookie_value:(Some cookie2)
  in
  Alcotest.(check bool)
    "revoked session cleared" true
    (Option.is_none (Camavel_http.Session.principal after_rev2));
  let after_rev1 =
    store.load_or_create ~clock:mclock ~cookie_value:(Some rotated_cookie)
  in
  Alcotest.(check bool)
    "except_token_hash preserved" true
    (Option.is_some (Camavel_http.Session.principal after_rev1));

  if Camavel_db.Pool.sqlite_version_supported () then (
    let path = Filename.temp_file "reset-hook" ".sqlite3" in
    Fun.protect
      ~finally:(fun () -> Sys.remove path)
      (fun () ->
        Camavel_db.Pool.with_pool ~sw ~clock
          ~stdenv:(env :> Eio_unix.Stdenv.base)
          ~config:
            (Camavel_db.Pool.default_config
               (Uri.of_string ("sqlite3://" ^ path)))
          (fun pool ->
            Result.get_ok
              (Camavel_db.Tx.transaction pool (fun tx ->
                   Redis_session_store.on_password_reset rstore tx ~user_id:uid;
                   Ok ()))));
    Alcotest.(check string)
      "reset hook removes remaining session" ""
      (Result.get_ok (store.persist ~clock:mclock after_rev1)));
  let s = store.load_or_create ~clock:mclock ~cookie_value:None in
  Camavel_http.Session.set_principal s (Some principal);
  let rotated_cookie = Result.get_ok (store.persist ~clock:mclock s) in
  (* Deleted user invalidates session on next load *)
  user_alive := false;
  let after_delete =
    store.load_or_create ~clock:mclock ~cookie_value:(Some rotated_cookie)
  in
  Alcotest.(check bool)
    "deleted user returns anonymous session" true
    (Option.is_none (Camavel_http.Session.principal after_delete));

  (* A dropped pooled connection is replaced, and an outage keeps the cookie *)
  user_alive := true;
  let keep = store.load_or_create ~clock:mclock ~cookie_value:None in
  Camavel_http.Session.put keep ~key:"draft" "kept";
  let keep_cookie = Result.get_ok (store.persist ~clock:mclock keep) in
  let handler =
    Camavel_http.Session_store.Middleware.wrap ~store ~clock:mclock
      ~secure_cookies:false (fun req ->
        let session =
          Camavel_http.Session_store.Middleware.require_session req
        in
        Camavel_http.Response.text Camavel_http.Status.ok
          (Option.value ~default:"signed out"
             (Camavel_http.Session.get session ~key:"draft")))
  in
  let visit () =
    let resp =
      handler
        (Camavel_http.Request.make ~meth:Camavel_http.Method.GET ~target:"/"
           ~headers:[ ("Cookie", store.cookie_name ^ "=" ^ keep_cookie) ]
           ())
    in
    ( Camavel_http.Response.status resp,
      Option.is_some (Camavel_http.Response.header resp "Set-Cookie") )
  in
  Alcotest.(check int) "session is readable" 200 (fst (visit ()));
  Resp3_mock_server.drop_clients mock;
  Alcotest.(check int) "a stale connection is retried" 200 (fst (visit ()));
  Redis_client.close client;
  Alcotest.(check (pair int bool))
    "an outage returns 503 and keeps the cookie" (503, false) (visit ());
  Alcotest.(check bool)
    "failed deletion propagates" true
    (try
       ignore (cache.increment ~key:"dead" ~by:1L ~ttl_s:0.);
       false
     with Failure _ -> true)

(* ------------------------------------------------------------------ *)
(* Suite 3: Rate_limit_broker_and_wakeup                               *)
(* ------------------------------------------------------------------ *)

let create_sqlite_jobs_schema pool =
  let exec sql =
    let req =
      Caqti_request.Infix.((Caqti_type.unit ->. Caqti_type.unit) @@ sql)
    in
    Camavel_db.Query.On_pool.exec ~name:"test.ddl" pool req ()
  in
  exec
    "CREATE TABLE jobs (id INTEGER PRIMARY KEY AUTOINCREMENT, queue TEXT NOT \
     NULL DEFAULT 'default', job_name TEXT NOT NULL, payload_version INTEGER \
     NOT NULL DEFAULT 1, payload TEXT NOT NULL, attempts INTEGER NOT NULL \
     DEFAULT 0, max_attempts INTEGER NOT NULL DEFAULT 5, available_at TEXT NOT \
     NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')), leased_until TEXT, \
     leased_by TEXT, created_at TEXT NOT NULL DEFAULT \
     (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')))";
  exec
    "CREATE TABLE failed_jobs (id INTEGER PRIMARY KEY AUTOINCREMENT, \
     original_job_id INTEGER NOT NULL UNIQUE, queue TEXT NOT NULL, job_name \
     TEXT NOT NULL, payload_version INTEGER NOT NULL, payload TEXT NOT NULL, \
     last_error TEXT NOT NULL, failed_at TEXT NOT NULL DEFAULT \
     (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')))"

let test_rate_limit_broker_and_wakeup () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let mock = Resp3_mock_server.start ~sw ~net ~clock () in
  let cfg =
    Result.get_ok
      (Redis_config.of_uri ~key_prefix:"sq53rt" (Resp3_mock_server.uri mock))
  in
  let client = Result.get_ok (Redis_client.create ~sw ~net ~clock cfg) in

  (* 1. Atomic Lua EVALSHA sliding-window rate limiter + NOSCRIPT fallback + HMAC key hygiene *)
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
  let mclock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let rl =
    Redis_rate_limit.create ~clock:mclock
      ~hmac_subkey:"hmac-test-subkey-32bytes" client
    |> Redis_rate_limit.to_store
  in
  let rule =
    Camavel_http.Rate_limit.Rule.fixed_window ~name:"api.posts" ~limit:5
      ~window_s:10 ~cost:2
      ~key_by:(Camavel_http.Rate_limit.Key_by.ip ())
      ()
  in
  let raw_actor = "user:secret-email@camavel.test" in
  let d1 = Camavel_http.Rate_limit.Store.check rl rule ~actor_key:raw_actor in
  Alcotest.(check bool) "hit 1 allowed (cost 2)" true d1.allowed;
  Alcotest.(check int) "remaining 3" 3 d1.remaining;
  (* Clear server script cache to force NOSCRIPT -> transparent EVAL fallback *)
  Resp3_mock_server.clear_scripts mock;
  let d2 = Camavel_http.Rate_limit.Store.check rl rule ~actor_key:raw_actor in
  Alcotest.(check bool) "hit 2 allowed after NOSCRIPT" true d2.allowed;
  Alcotest.(check int) "remaining 1" 1 d2.remaining;
  let d3 = Camavel_http.Rate_limit.Store.check rl rule ~actor_key:raw_actor in
  Alcotest.(check bool) "hit 3 blocked (cost 2 > rem 1)" false d3.allowed;
  Alcotest.(check int) "remaining 0" 0 d3.remaining;
  Alcotest.(check bool) "retry_after >= 1" true (d3.retry_after_s >= 1);
  (* Raw actor string MUST NOT appear in Redis keyspace *)
  List.iter
    (fun k ->
      Alcotest.(check bool)
        "raw actor absent from Redis key" false
        (contains_sub ~haystack:k ~needle:"secret-email@camavel.test"))
    (Resp3_mock_server.all_keys mock);
  (* Advance clock past window -> allowed again *)
  Eio_mock.Clock.set_time mock_clock 1_700_000_011.0;
  let d4 = Camavel_http.Rate_limit.Store.check rl rule ~actor_key:raw_actor in
  Alcotest.(check bool) "allowed after sliding window" true d4.allowed;
  Alcotest.(check int) "remaining 3 after slide" 3 d4.remaining;

  (* Multi-instance rate limiters hitting Redis in the exact same millisecond
     with seq=0 must produce distinct ZADD members so ZCARD never undercounts. *)
  let rl_inst_a =
    Redis_rate_limit.create ~clock:mclock
      ~hmac_subkey:"hmac-test-subkey-32bytes" client
    |> Redis_rate_limit.to_store
  in
  let rl_inst_b =
    Redis_rate_limit.create ~clock:mclock
      ~hmac_subkey:"hmac-test-subkey-32bytes" client
    |> Redis_rate_limit.to_store
  in
  let multi_rule =
    Camavel_http.Rate_limit.Rule.fixed_window ~name:"api.multi_node" ~limit:2
      ~window_s:10 ~cost:1
      ~key_by:(Camavel_http.Rate_limit.Key_by.ip ())
      ()
  in
  let ma =
    Camavel_http.Rate_limit.Store.check rl_inst_a multi_rule
      ~actor_key:"same-ip"
  in
  let mb =
    Camavel_http.Rate_limit.Store.check rl_inst_b multi_rule
      ~actor_key:"same-ip"
  in
  let mc =
    Camavel_http.Rate_limit.Store.check rl_inst_b multi_rule
      ~actor_key:"same-ip"
  in
  Alcotest.(check int) "instance A hit 1 remaining" 1 ma.remaining;
  Alcotest.(check int)
    "instance B hit 2 remaining (no nonce collision)" 0 mb.remaining;
  Alcotest.(check bool) "third hit blocked across instances" false mc.allowed;

  (* 2. Cross-instance Redis_broker fanout across two independent Realtime.Hubs + reconnect *)
  let client2 = Result.get_ok (Redis_client.create ~sw ~net ~clock cfg) in
  let broker1 =
    Result.get_ok (Redis_broker.create ~sw ~net ~clock client)
    |> Redis_broker.to_broker
  in
  let broker2 =
    Result.get_ok (Redis_broker.create ~sw ~net ~clock client2)
    |> Redis_broker.to_broker
  in
  let allow_all ~principal:_ ~channel:_ ~request:_ = `Allow in
  let hub1 =
    Camavel_http.Realtime.Hub.create ~broker:broker1 ~authorizer:allow_all ()
  in
  let _hub2 =
    Camavel_http.Realtime.Hub.create ~broker:broker2 ~authorizer:allow_all ()
  in
  let received : Camavel_http.Realtime.event list ref = ref [] in
  let rec_mu = Stdlib.Mutex.create () in
  let _sub =
    Result.get_ok
      (broker2.subscribe ~sw ~channel:"posts:99" ~on_event:(fun ev ->
           Stdlib.Mutex.protect rec_mu (fun () -> received := ev :: !received)))
  in
  Eio.Time.sleep clock 0.03;
  ignore
    (Camavel_http.Realtime.Hub.publish_raw hub1 ~clock ~channel:"posts:99"
       ~event_name:"post.created" ~id:"r_evt_1"
       (`Assoc [ ("v", `Int 1) ]));
  Alcotest.(check bool)
    "hub2 received hub1 event over RESP3 Push" true
    (wait_until ~clock ~timeout_s:1.5 (fun () ->
         Stdlib.Mutex.protect rec_mu (fun () -> List.length !received = 1)));

  (* Force subscriber disconnect -> verify auto-reconnect + re-subscribe *)
  Resp3_mock_server.drop_subscribers mock;
  Eio.Time.sleep clock 0.15;
  ignore
    (Camavel_http.Realtime.Hub.publish_raw hub1 ~clock ~channel:"posts:99"
       ~event_name:"post.updated" ~id:"r_evt_2"
       (`Assoc [ ("v", `Int 2) ]));
  Alcotest.(check bool)
    "hub2 received event after subscriber reconnect" true
    (wait_until ~clock ~timeout_s:2.0 (fun () ->
         Stdlib.Mutex.protect rec_mu (fun () -> List.length !received = 2)));

  (* Replay via Redis LRANGE *)
  let replayed =
    Result.get_ok
      (broker2.replay_since ~channel:"posts:99" ~last_event_id:"r_evt_1"
         ~limit:10)
  in
  Alcotest.(check int) "replayed 1 event after r_evt_1" 1 (List.length replayed);
  Alcotest.(check string) "replayed id" "r_evt_2" (List.hd replayed).id;

  (* 3. Redis_wakeup wakes an idle Camavel_db.Worker *)
  if Camavel_db.Pool.sqlite_version_supported () then (
    let tmp_db =
      Filename.concat
        (Filename.get_temp_dir_name ())
        (Printf.sprintf "camavel_redis_wakeup_%d.sqlite3" (Unix.getpid ()))
    in
    (try Unix.unlink tmp_db with Unix.Unix_error _ -> ());
    Fun.protect
      ~finally:(fun () -> try Unix.unlink tmp_db with Unix.Unix_error _ -> ())
      (fun () ->
        Camavel_db.Pool.with_pool ~sw ~clock
          ~stdenv:(env :> Eio_unix.Stdenv.base)
          ~config:
            (Camavel_db.Pool.default_config
               (Uri.of_string ("sqlite3://" ^ tmp_db)))
          (fun pool ->
            create_sqlite_jobs_schema pool;
            let ran = Atomic.make false in
            let job_spec =
              Camavel_db.Jobs.make_spec ~name:"redis.wakeup.test"
                ~queue:"default" ~payload_version:1
                ~contract:Camavel_shared.Contract.string
                ~encode_json:(fun s -> `String s)
                ~decode_json:(function
                  | `String s -> Ok s | _ -> Error "expected string")
                ~handler:(fun _pool _msg ->
                  Atomic.set ran true;
                  Ok ())
                ()
            in
            let registry = Camavel_db.Jobs.Registry.create () in
            Camavel_db.Jobs.Registry.register registry job_spec;
            let ready_p, ready_u = Eio.Promise.create () in
            let worker_stop_p, worker_stop_u = Eio.Promise.create () in
            let wcfg =
              Camavel_db.Worker.default_config ~queues:[ "default" ]
                ~concurrency:1 ~poll_interval_s:30.0 ~enable_pg_listen:false
                ~on_ready:(fun () ->
                  if not (Eio.Promise.is_resolved ready_p) then
                    Eio.Promise.resolve ready_u ())
                Camavel_db.Dialect.Sqlite
            in
            let hook = Redis_wakeup.worker_hook ~net ~clock ~config:cfg () in
            let summary_ref = ref None in
            Eio.Switch.run (fun w_sw ->
                Eio.Fiber.fork ~sw:w_sw (fun () ->
                    let s =
                      Camavel_db.Worker.run ~sw:w_sw ~clock ~stop:worker_stop_p
                        ~wakeup_hook:hook ~pool ~registry ~config:wcfg ()
                    in
                    summary_ref := Some s);
                Eio.Promise.await ready_p;
                ignore
                  (Camavel_db.Tx.transaction pool (fun tx ->
                       Ok (Camavel_db.Jobs.enqueue tx job_spec "ping")));
                ignore (Redis_wakeup.notify_queue client ~queue:"default");
                Alcotest.(check bool)
                  "job executed via redis wakeup well before 30s poll" true
                  (wait_until ~clock ~timeout_s:2.0 (fun () -> Atomic.get ran));
                Eio.Promise.resolve worker_stop_u ());
            match !summary_ref with
            | None -> Alcotest.fail "missing worker summary"
            | Some s ->
                Alcotest.(check bool)
                  "listen_wakeups >= 1" true (s.listen_wakeups >= 1);
                Alcotest.(check int) "succeeded 1 job" 1 s.succeeded)))
  else
    Printf.eprintf
      "SKIP: Redis wakeup SQLite worker coverage requires SQLite %s \
       (RETURNING); linked SQLite is %s\n\
       %!"
      Camavel_db.Pool.sqlite_minimum_version
      (Camavel_db.Pool.sqlite_version ())

let test_subscriber_heartbeat () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let mock = Resp3_mock_server.start ~sw ~net ~clock ~ignore_ping:true () in
  let config =
    Result.get_ok
      (Redis_config.of_uri ~command_timeout_s:0.05 ~key_prefix:"silent"
         (Resp3_mock_server.uri mock))
  in
  let attempts = ref 0 in
  let sub =
    Result.get_ok
      (Redis_client.Subscriber.start ~sw ~net ~clock ~config
         ~on_message:(fun ~channel:_ ~payload:_ -> ())
         ~on_reconnect:(fun ~attempt:_ ->
           incr attempts;
           if !attempts = 1 then failwith "hook unavailable")
         ())
  in
  Eio.Time.sleep clock 0.65;
  Redis_client.Subscriber.close sub;
  Alcotest.(check bool)
    "retried silent subscriber and failed hook" true (!attempts >= 2)

let test_subscriber_survives_slow_and_failing_callbacks () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let mock = Resp3_mock_server.start ~sw ~net ~clock () in
  let config =
    Result.get_ok
      (Redis_config.of_uri ~command_timeout_s:0.05 ~key_prefix:"slow"
         (Resp3_mock_server.uri mock))
  in
  let attempts = ref 0 and received = ref 0 in
  let sub =
    Result.get_ok
      (Redis_client.Subscriber.start ~sw ~net ~clock ~config
         ~on_message:(fun ~channel:_ ~payload:_ ->
           Eio.Time.sleep clock 0.3;
           incr received)
         ~on_reconnect:(fun ~attempt:_ ->
           incr attempts;
           failwith "hook unavailable")
         ())
  in
  Result.get_ok (Redis_client.Subscriber.subscribe sub "news");
  Eio.Time.sleep clock 0.02;
  let client = Result.get_ok (Redis_client.create ~sw ~net ~clock config) in
  ignore (Redis_client.command client [ "PUBLISH"; "news"; "hello" ]);
  Eio.Time.sleep clock 0.5;
  Alcotest.(check (pair int int))
    "a slow callback finishes on the same connection" (1, 0)
    (!received, !attempts);
  Resp3_mock_server.drop_subscribers mock;
  Eio.Time.sleep clock 0.6;
  Redis_client.Subscriber.close sub;
  Alcotest.(check int) "a failing hook does not reconnect again" 1 !attempts

let test_subscriber_close_during_reconnect () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let mock = Resp3_mock_server.start ~sw ~net ~clock () in
  let cfg =
    Result.get_ok
      (Redis_config.of_uri ~key_prefix:"subclose" (Resp3_mock_server.uri mock))
  in
  let reconnected_after_close = Atomic.make false in
  let closed_flag = Atomic.make false in
  let sub =
    Result.get_ok
      (Redis_client.Subscriber.start ~sw ~net ~clock ~config:cfg
         ~on_message:(fun ~channel:_ ~payload:_ -> ())
         ~on_reconnect:(fun ~attempt:_ ->
           if Atomic.get closed_flag then
             Atomic.set reconnected_after_close true)
         ())
  in
  (* Disconnect with zero active subscriptions, then close immediately *)
  Resp3_mock_server.drop_subscribers mock;
  Atomic.set closed_flag true;
  Redis_client.Subscriber.close sub;
  Eio.Time.sleep clock 0.08;
  Alcotest.(check bool)
    "on_reconnect never fired after close" false
    (Atomic.get reconnected_after_close)

let test_tls_upgrader_exception_and_cancel_closes_raw_flow () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let mock = Resp3_mock_server.start ~sw ~net ~clock () in
  let tls_uri = Uri.with_scheme (Resp3_mock_server.uri mock) (Some "rediss") in
  let cfg =
    Result.get_ok (Redis_config.of_uri ~key_prefix:"tlsclose" tls_uri)
  in
  let is_flow_closed (flow : Redis_config.flow) =
    try
      Eio.Flow.copy_string "PING\r\n" flow;
      false
    with _ -> true
  in
  (* 1. tls_upgrader raises a non-cancel exception -> Connect_failed and raw_flow closed *)
  let captured_exn_flow : Redis_config.flow option ref = ref None in
  let failing_upgrader ~sw:_ ~host:_ raw_flow =
    captured_exn_flow := Some raw_flow;
    failwith "simulated tls handshake exception"
  in
  (match
     Redis_client.create ~sw ~net ~clock ~tls_upgrader:failing_upgrader cfg
   with
  | Error (Redis_client.Connect_failed _) -> ()
  | Ok _ -> Alcotest.fail "expected Connect_failed on tls_upgrader exception"
  | Error err ->
      Alcotest.fail
        ("expected Connect_failed, got " ^ Redis_client.error_to_string err));
  let exn_flow = Option.get !captured_exn_flow in
  Alcotest.(check bool)
    "raw_flow closed when tls_upgrader raises" true (is_flow_closed exn_flow);

  (* 2. tls_upgrader cancelled -> Eio.Cancel.Cancelled propagated and raw_flow closed *)
  let captured_cancel_flow : Redis_config.flow option ref = ref None in
  let entered_p, entered_u = Eio.Promise.create () in
  let blocking_upgrader ~sw:_ ~host:_ raw_flow =
    captured_cancel_flow := Some raw_flow;
    Eio.Promise.resolve entered_u ();
    let never_p, _ = Eio.Promise.create () in
    Eio.Promise.await never_p;
    Ok raw_flow
  in
  let saw_cancel = ref false in
  Eio.Fiber.first
    (fun () ->
      try
        ignore
          (Redis_client.create ~sw ~net ~clock ~tls_upgrader:blocking_upgrader
             cfg)
      with Eio.Cancel.Cancelled _ as exn ->
        saw_cancel := true;
        raise exn)
    (fun () ->
      Eio.Promise.await entered_p;
      Eio.Fiber.yield ());
  Alcotest.(check bool) "tls_upgrader cancellation propagated" true !saw_cancel;
  let cancel_flow = Option.get !captured_cancel_flow in
  Alcotest.(check bool)
    "raw_flow closed when tls_upgrader is cancelled" true
    (is_flow_closed cancel_flow)

let test_optional_live_redis () =
  match Sys.getenv_opt "REDIS_URL" with
  | None | Some "" -> ()
  | Some raw_url ->
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let net = Eio.Stdenv.net env in
      let clock = Eio.Stdenv.clock env in
      let cfg =
        Result.get_ok
          (Redis_config.of_uri ~key_prefix:"camavel_live_sq53"
             (Uri.of_string raw_url))
      in
      let client = Result.get_ok (Redis_client.create ~sw ~net ~clock cfg) in
      Alcotest.(check string)
        "live PING" "PONG"
        (Result.get_ok (Redis_client.ping client));
      let cache = Redis_cache.create client |> Redis_cache.to_cache in
      cache.put ~key:"live_k" ~ttl_s:10.0 "live_v";
      Alcotest.(check (option string))
        "live GET" (Some "live_v") (cache.get ~key:"live_k");
      let wild =
        Redis_cache.create ~prefix:"camavel_live_sq*" client
        |> Redis_cache.to_cache
      in
      wild.put ~key:"owned" ~ttl_s:10. "value";
      wild.flush ();
      let large = 9007199254740993L in
      cache.forget ~key:"big";
      let exact = cache.increment ~key:"big" ~by:large ~ttl_s:10. in
      Alcotest.(check (triple (option string) (option string) int64))
        "literal namespace and exact counter"
        (Some "live_v", None, large)
        (cache.get ~key:"live_k", wild.get ~key:"owned", exact);
      cache.flush ()

let () =
  Alcotest.run "camavel_driver_redis"
    [
      ( "Resp3_and_pool",
        [
          Alcotest.test_case "500 QCheck2 RESP3 round-trips and safety bounds"
            `Quick test_resp3_qcheck_and_bounds;
          Loopback_case.test_case
            "Secret redaction, TLS fail-closed, AUTH, and 20-fiber pool stress"
            `Quick test_config_redaction_tls_and_pool;
          Loopback_case.test_case "cancelled command releases the pool slot"
            `Quick test_cancelled_command_releases_pool;
          Loopback_case.test_case
            "cancelled pool waiter does not poison pool mutex" `Quick
            test_cancelled_pool_waiter_does_not_poison_mutex;
        ] );
      ( "Cache_and_sessions",
        [
          Loopback_case.test_case
            "Redis_cache + Redis_session_store SHA-256 keys, rotation, and \
             revocation"
            `Quick test_cache_and_sessions;
        ] );
      ( "Rate_limit_broker_and_wakeup",
        [
          Loopback_case.test_case
            "Lua EVALSHA rate limit, multi-hub Redis_broker fanout, and \
             Redis_wakeup"
            `Quick test_rate_limit_broker_and_wakeup;
          Loopback_case.test_case "Subscriber slow and failing callbacks" `Quick
            test_subscriber_survives_slow_and_failing_callbacks;
          Loopback_case.test_case "Subscriber heartbeat" `Quick
            test_subscriber_heartbeat;
          Loopback_case.test_case
            "Subscriber close during reconnect never fires on_reconnect" `Quick
            test_subscriber_close_during_reconnect;
          Loopback_case.test_case
            "tls_upgrader exception and cancellation close raw_flow" `Quick
            test_tls_upgrader_exception_and_cancel_closes_raw_flow;
          Alcotest.test_case "Optional live REDIS_URL smoke test" `Quick
            test_optional_live_redis;
        ] );
    ]
