module Http = Camavel_http
module Session = Http.Session
module Store = Http.Session_store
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

let skip_unless_sqlite_returning () =
  if not (Db.Pool.sqlite_version_supported ()) then (
    Printf.eprintf
      "SKIP: Session store SQLite test requires SQLite %s (RETURNING); linked \
       SQLite is %s\n\
       %!"
      Db.Pool.sqlite_minimum_version
      (Db.Pool.sqlite_version ());
    Alcotest.skip ())

let with_sqlite_0001 f =
  skip_unless_sqlite_returning ();
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_sess_test_%d_%d.sqlite3" (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1_000_000.0)))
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
             "0001_create_accounts_and_sessions.sqlite.sql")
      in
      Result.get_ok
        (Db.Pool.Admin.sqlite_exec_statements ~file_path:path
           ("PRAGMA foreign_keys = ON" :: split_simple_sql sql));
      let config = Db.Pool.default_config ~max_size:2 uri in
      Db.Pool.with_pool ~sw ~clock:stdenv#clock ~stdenv ~config (fun pool ->
          f Db.Dialect.Sqlite pool))

let is_pg_url s =
  let t = String.lowercase_ascii (String.trim s) in
  String.starts_with ~prefix:"postgres://" t
  || String.starts_with ~prefix:"postgresql://" t

let first_pg_env () =
  let rec pick = function
    | [] -> None
    | k :: rest -> (
        match Sys.getenv_opt k with
        | Some u when is_pg_url u -> Some (String.trim u)
        | _ -> pick rest)
  in
  pick
    [
      "CAMAVEL_TEST_PG_URL";
      "TEST_PG_ADMIN_URL";
      "TEST_DATABASE_URL";
      "DATABASE_URL";
    ]

let pg_admin_url () =
  Option.value (first_pg_env ())
    ~default:"postgresql://postgres:postgres@127.0.0.1:5432/postgres"

let skip_unless_pg () =
  if Option.is_none (first_pg_env ()) then
    let conninfo =
      Db.Pool.Admin.pg_conninfo_of_uri (Uri.of_string (pg_admin_url ()))
    in
    match Db.Pool.Admin.pg_exec ~conninfo "SELECT 1" with
    | Ok () -> ()
    | Error _ -> Alcotest.skip ()

let with_postgres_0001 f =
  skip_unless_pg ();
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let base_uri = Uri.of_string (pg_admin_url ()) in
  let conninfo = Db.Pool.Admin.pg_conninfo_of_uri base_uri in
  let schema =
    Printf.sprintf "camavel_test_sess_%d_%d" (Unix.getpid ())
      (int_of_float (Unix.gettimeofday () *. 1_000_000.0) mod 1_000_000)
  in
  let sql =
    read_file
      (Filename.concat (find_migrations_dir ())
         "0001_create_accounts_and_sessions.sql")
  in
  Result.get_ok
    (Db.Pool.Admin.pg_exec ~conninfo
       (Printf.sprintf "CREATE SCHEMA %s; SET search_path TO %s; %s" schema
          schema sql));
  Fun.protect
    ~finally:(fun () ->
      ignore
        (Db.Pool.Admin.pg_exec ~conninfo
           (Printf.sprintf "DROP SCHEMA IF EXISTS %s CASCADE" schema)))
    (fun () ->
      let schema_uri =
        Uri.add_query_param' base_uri
          ("options", Printf.sprintf "-c search_path=%s" schema)
      in
      let config = Db.Pool.default_config ~max_size:2 schema_uri in
      Db.Pool.with_pool ~sw ~clock:stdenv#clock ~stdenv ~config (fun pool ->
          f Db.Dialect.Postgres pool))

let insert_user pool ~id ~email ~verified_at =
  let req =
    match Db.Pool.dialect pool with
    | Db.Dialect.Postgres ->
        Caqti_request.Infix.(
          Caqti_type.(t4 string string string (option string))
          ->. Caqti_type.unit
          @@ "INSERT INTO users (id, email, password_hash, email_verified_at) \
              VALUES (?::uuid, ?, ?, ?::text::timestamptz)")
    | Db.Dialect.Sqlite ->
        Caqti_request.Infix.(
          Caqti_type.(t4 string string string (option string))
          ->. Caqti_type.unit
          @@ "INSERT INTO users (id, email, password_hash, email_verified_at) \
              VALUES (?, ?, ?, ?)")
  in
  Db.Query.On_pool.exec ~name:"test.insert_user" pool req
    (id, email, "$argon2id$v=19$m=1024,t=1,p=1$stub$stub", verified_at)

let update_user_verified pool ~id ~verified_at =
  let req =
    match Db.Pool.dialect pool with
    | Db.Dialect.Postgres ->
        Caqti_request.Infix.(
          (Caqti_type.(t2 string string) ->. Caqti_type.unit)
          @@ "UPDATE users SET email_verified_at = ?::text::timestamptz WHERE \
              id = ?::uuid")
    | Db.Dialect.Sqlite ->
        Caqti_request.Infix.(
          (Caqti_type.(t2 string string) ->. Caqti_type.unit)
          @@ "UPDATE users SET email_verified_at = ? WHERE id = ?")
  in
  Db.Query.On_pool.exec ~name:"test.update_user_verified" pool req
    (verified_at, id)

let delete_user pool ~id =
  let req =
    match Db.Pool.dialect pool with
    | Db.Dialect.Postgres ->
        Caqti_request.Infix.(
          (Caqti_type.string ->. Caqti_type.unit)
          @@ "DELETE FROM users WHERE id = ?::uuid")
    | Db.Dialect.Sqlite ->
        Caqti_request.Infix.(
          (Caqti_type.string ->. Caqti_type.unit)
          @@ "DELETE FROM users WHERE id = ?")
  in
  Db.Query.On_pool.exec ~name:"test.delete_user" pool req id

let list_session_rows pool =
  let req =
    match Db.Pool.dialect pool with
    | Db.Dialect.Postgres ->
        Caqti_request.Infix.(
          (Caqti_type.unit ->* Caqti_type.(t2 string string))
          @@ "SELECT id, payload::text FROM sessions")
    | Db.Dialect.Sqlite ->
        Caqti_request.Infix.(
          (Caqti_type.unit ->* Caqti_type.(t2 string string))
          @@ "SELECT id, payload FROM sessions")
  in
  Db.Query.On_pool.collect_list ~name:"test.list_sessions" pool req ()

let contains_substring ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec loop i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  nlen = 0 || loop 0

let parse_cookie_from_response ~name resp =
  let hdrs = Http.Headers.to_list (Http.Response.headers resp) in
  List.find_map
    (fun (k, v) ->
      if String.equal (String.lowercase_ascii k) "set-cookie" then
        let pair = List.hd (String.split_on_char ';' v) in
        match String.index_opt pair '=' with
        | Some eq ->
            let n = String.trim (String.sub pair 0 eq) in
            let vl =
              String.trim
                (String.sub pair (eq + 1) (String.length pair - eq - 1))
            in
            if String.equal n name then Some (vl, v) else None
        | None -> None
      else None)
    hdrs

let run_drivers_and_sha256 _dialect pool =
  (* 1. Driver kind parsing *)
  Alcotest.(check (result string string))
    "database driver" (Ok "database")
    (Store.driver_kind_of_string "database"
    |> Result.map Store.driver_kind_to_string);
  Alcotest.(check (result string string))
    "cookie driver" (Ok "cookie")
    (Store.driver_kind_of_string "cookie"
    |> Result.map Store.driver_kind_to_string);
  Alcotest.(check (result string string))
    "memory driver" (Ok "memory")
    (Store.driver_kind_of_string "memory"
    |> Result.map Store.driver_kind_to_string);
  Alcotest.(check bool)
    "unknown driver rejected" true
    (Result.is_error (Store.driver_kind_of_string "redis"));

  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in

  (* 2. Cookie AEAD and In-Memory drivers roundtrip *)
  let codec =
    Session.Codec.create ~key_material:"0123456789abcdef0123456789abcdef"
      ~cookie_name:"camavel_session" ~ttl_s:7200 ()
  in
  List.iter
    (fun (label, store) ->
      let s = store.Session.Store.load_or_create ~clock ~cookie_value:None in
      Session.put s ~key:"k" "v";
      let ck = Result.get_ok (store.persist ~clock s) in
      let s2 = store.load_or_create ~clock ~cookie_value:(Some ck) in
      Alcotest.(check (option string))
        (label ^ " roundtrip") (Some "v") (Session.get s2 ~key:"k"))
    [
      ("cookie_aead", Store.cookie_aead ~codec ~cookie_name:"camavel_session" ());
      ("in_memory", Store.in_memory ());
    ];

  (* 3. Database driver: SHA-256 at rest and live Principal hydration *)
  let uid_s = "01950000-0000-7000-8000-000000000101" in
  let uid = Result.get_ok (Camavel_shared.Id.User_id.of_string uid_s) in
  insert_user pool ~id:uid_s ~email:"ada@example.com" ~verified_at:None;

  let db_store = Store.database ~pool () in
  let s0 = db_store.load_or_create ~clock ~cookie_value:None in
  Session.set_principal s0
    (Some
       {
         Session.Principal.user_id = uid;
         email = "ada@example.com";
         email_verified_at = None;
       });
  Session.put s0 ~key:"intended" "/posts";
  let raw_cookie = Result.get_ok (db_store.persist ~clock s0) in
  Alcotest.(check int)
    "raw cookie is 64 hex chars" 64 (String.length raw_cookie);
  let expected_digest = Session.sha256_token raw_cookie in
  let rows = list_session_rows pool in
  Alcotest.(check int) "exactly 1 session row" 1 (List.length rows);
  let stored_id, stored_payload = List.hd rows in
  Alcotest.(check string)
    "sessions.id holds SHA-256 digest" expected_digest stored_id;
  Alcotest.(check bool)
    "raw cookie not stored in sessions.id" false
    (String.equal raw_cookie stored_id);
  Alcotest.(check bool)
    "raw cookie not stored in sessions.payload" false
    (contains_substring ~haystack:stored_payload ~needle:raw_cookie);

  (* Update users.email_verified_at and verify live hydration *)
  update_user_verified pool ~id:uid_s ~verified_at:"2026-12-06T12:00:00.000000Z";
  let s_loaded =
    db_store.load_or_create ~clock ~cookie_value:(Some raw_cookie)
  in
  let p = Option.get (Session.principal s_loaded) in
  Alcotest.(check string) "hydrated email" "ada@example.com" p.email;
  Alcotest.(check bool)
    "hydrated email_verified_at updated from users row" true
    (Option.is_some p.email_verified_at);
  Alcotest.(check (option string))
    "preserved session data" (Some "/posts")
    (Session.get s_loaded ~key:"intended")

let run_fixation_rotation _dialect pool =
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let uid_s = "01950000-0000-7000-8000-000000000202" in
  let uid = Result.get_ok (Camavel_shared.Id.User_id.of_string uid_s) in
  insert_user pool ~id:uid_s ~email:"grace@example.com" ~verified_at:None;
  let principal : Session.Principal.t =
    { user_id = uid; email = "grace@example.com"; email_verified_at = None }
  in
  let store = Store.database ~pool () in
  let run_mw ?cookie handler =
    let headers =
      match cookie with
      | Some ck -> [ ("Cookie", "camavel_session=" ^ ck) ]
      | None -> []
    in
    let req = Http.Request.make_test ~headers GET "/test" in
    Store.Middleware.wrap ~store ~clock ~secure_cookies:false handler req
  in

  (* 0. Anonymous pre-transition session *)
  let r_anon =
    run_mw (fun req ->
        let s = Store.Middleware.require_session req in
        Session.put s ~key:"pre" "1";
        Http.Response.text Http.Status.ok (Session.csrf_secret s))
  in
  let ck_anon, _ =
    Option.get (parse_cookie_from_response ~name:"camavel_session" r_anon)
  in
  let csrf_anon = Http.Response.body_string r_anon in

  (* 1. Registration transition *)
  let r_reg =
    run_mw ~cookie:ck_anon (fun req ->
        let s = Store.Middleware.require_session req in
        Session.regenerate ~rotate_csrf:true s;
        Session.set_principal s (Some principal);
        Http.Response.text Http.Status.ok (Session.csrf_secret s))
  in
  let ck_reg, _ =
    Option.get (parse_cookie_from_response ~name:"camavel_session" r_reg)
  in
  let csrf_reg = Http.Response.body_string r_reg in
  Alcotest.(check bool)
    "register rotated cookie" true
    (not (String.equal ck_anon ck_reg));
  Alcotest.(check bool)
    "register rotated CSRF" true
    (not (String.equal csrf_anon csrf_reg));
  let s_replay_anon =
    store.load_or_create ~clock ~cookie_value:(Some ck_anon)
  in
  Alcotest.(check bool)
    "replaying pre-register cookie is unauthenticated" true
    (Option.is_none (Session.principal s_replay_anon));

  (* 2. Sign-in transition *)
  let r_login =
    run_mw ~cookie:ck_reg (fun req ->
        let s = Store.Middleware.require_session req in
        Session.regenerate ~rotate_csrf:true s;
        Session.set_principal s (Some principal);
        Http.Response.text Http.Status.ok (Session.csrf_secret s))
  in
  let ck_login, _ =
    Option.get (parse_cookie_from_response ~name:"camavel_session" r_login)
  in
  let csrf_login = Http.Response.body_string r_login in
  Alcotest.(check bool)
    "login rotated cookie" true
    (not (String.equal ck_reg ck_login));
  Alcotest.(check bool)
    "login rotated CSRF" true
    (not (String.equal csrf_reg csrf_login));
  Alcotest.(check bool)
    "replaying pre-login cookie is unauthenticated" true
    (Option.is_none
       (Session.principal
          (store.load_or_create ~clock ~cookie_value:(Some ck_reg))));

  (* 3. Password reset transition: revokes all user sessions + rotates caller *)
  let r_reset =
    run_mw ~cookie:ck_login (fun req ->
        let s = Store.Middleware.require_session req in
        let revoked = Store.revoke_user_sessions pool ~user_id:uid in
        Alcotest.(check bool) "revoked >= 1 user session" true (revoked >= 1);
        Session.invalidate s;
        Session.put_flash_message s ~level:`Success "Password reset.";
        Http.Response.text Http.Status.ok (Session.csrf_secret s))
  in
  let ck_reset, _ =
    Option.get (parse_cookie_from_response ~name:"camavel_session" r_reset)
  in
  let csrf_reset = Http.Response.body_string r_reset in
  Alcotest.(check bool)
    "reset rotated cookie" true
    (not (String.equal ck_login ck_reset));
  Alcotest.(check bool)
    "reset rotated CSRF" true
    (not (String.equal csrf_login csrf_reset));
  Alcotest.(check bool)
    "replaying pre-reset cookie is unauthenticated" true
    (Option.is_none
       (Session.principal
          (store.load_or_create ~clock ~cookie_value:(Some ck_login))));

  (* 4. Sign-out transition: re-login then invalidate without flash -> Max-Age=0 *)
  let r_relogin =
    run_mw (fun req ->
        let s = Store.Middleware.require_session req in
        Session.regenerate ~rotate_csrf:true s;
        Session.set_principal s (Some principal);
        Http.Response.text Http.Status.ok "in")
  in
  let ck_in, _ =
    Option.get (parse_cookie_from_response ~name:"camavel_session" r_relogin)
  in
  let r_logout =
    run_mw ~cookie:ck_in (fun req ->
        let s = Store.Middleware.require_session req in
        Session.invalidate s;
        Http.Response.text Http.Status.ok "out")
  in
  let ck_out_val, ck_out_hdr =
    Option.get (parse_cookie_from_response ~name:"camavel_session" r_logout)
  in
  Alcotest.(check string) "logout clears cookie value" "" ck_out_val;
  Alcotest.(check bool)
    "logout emits Max-Age=0" true
    (contains_substring ~haystack:ck_out_hdr ~needle:"Max-Age=0");
  Alcotest.(check bool)
    "replaying pre-logout cookie is unauthenticated" true
    (Option.is_none
       (Session.principal
          (store.load_or_create ~clock ~cookie_value:(Some ck_in))))

let run_expiry_and_pruning _dialect pool =
  let mock_clock = Eio_mock.Clock.make () in
  let t0 = 1_700_000_000.0 in
  Eio_mock.Clock.set_time mock_clock t0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let uid_s = "01950000-0000-7000-8000-000000000303" in
  let uid = Result.get_ok (Camavel_shared.Id.User_id.of_string uid_s) in
  insert_user pool ~id:uid_s ~email:"alan@example.com" ~verified_at:None;
  let principal : Session.Principal.t =
    { user_id = uid; email = "alan@example.com"; email_verified_at = None }
  in
  let store = Store.database ~pool () in

  (* 1. Standard session: sliding 2h idle + non-sliding 24h absolute *)
  let s1 = store.load_or_create ~clock ~cookie_value:None in
  Session.set_principal s1 (Some principal);
  let ck_idle = Result.get_ok (store.persist ~clock s1) in
  (* Advance 1h59m: still alive and slides idle window *)
  Eio_mock.Clock.set_time mock_clock (t0 +. 7_140.0);
  let s1_alive = store.load_or_create ~clock ~cookie_value:(Some ck_idle) in
  Alcotest.(check bool)
    "standard session alive at 1h59m" true
    (Option.is_some (Session.principal s1_alive));
  ignore (Result.get_ok (store.persist ~clock s1_alive));
  (* Advance another 2h01m -> idle expired *)
  Eio_mock.Clock.set_time mock_clock (t0 +. 7_140.0 +. 7_260.0);
  let s1_idle_exp = store.load_or_create ~clock ~cookie_value:(Some ck_idle) in
  Alcotest.(check bool)
    "standard session expired after >2h idle" true
    (Option.is_none (Session.principal s1_idle_exp));

  (* Non-sliding 24h absolute expiration even with hourly activity *)
  let t_abs = t0 +. 20_000.0 in
  Eio_mock.Clock.set_time mock_clock t_abs;
  let s_abs = store.load_or_create ~clock ~cookie_value:None in
  Session.set_principal s_abs (Some principal);
  let ck_abs = Result.get_ok (store.persist ~clock s_abs) in
  for h = 1 to 23 do
    Eio_mock.Clock.set_time mock_clock (t_abs +. float_of_int (h * 3_600));
    let cur = store.load_or_create ~clock ~cookie_value:(Some ck_abs) in
    Alcotest.(check bool)
      (Printf.sprintf "alive at hour %d" h)
      true
      (Option.is_some (Session.principal cur));
    ignore (Result.get_ok (store.persist ~clock cur))
  done;
  (* Past 24h absolute deadline: must expire despite activity at hour 23 *)
  Eio_mock.Clock.set_time mock_clock (t_abs +. 86_401.0);
  let s_abs_exp = store.load_or_create ~clock ~cookie_value:(Some ck_abs) in
  Alcotest.(check bool)
    "standard session expired past 24h non-sliding absolute cap" true
    (Option.is_none (Session.principal s_abs_exp));

  (* 2. Remember-me session: 14d idle, 30d non-sliding absolute *)
  let t_rem = t_abs +. 100_000.0 in
  Eio_mock.Clock.set_time mock_clock t_rem;
  let s_rem = store.load_or_create ~clock ~cookie_value:None in
  Session.set_principal s_rem (Some principal);
  Session.set_remember_me s_rem true;
  let ck_rem = Result.get_ok (store.persist ~clock s_rem) in
  (* Survives 10 days idle (within 14d remember idle TTL) *)
  Eio_mock.Clock.set_time mock_clock (t_rem +. 864_000.0);
  let s_rem_10d = store.load_or_create ~clock ~cookie_value:(Some ck_rem) in
  Alcotest.(check bool)
    "remember_me session alive after 10d idle" true
    (Option.is_some (Session.principal s_rem_10d));
  ignore (Result.get_ok (store.persist ~clock s_rem_10d));
  (* Touch at day 20 -> still alive *)
  Eio_mock.Clock.set_time mock_clock (t_rem +. 1_728_000.0);
  let s_rem_20d = store.load_or_create ~clock ~cookie_value:(Some ck_rem) in
  Alcotest.(check bool)
    "remember_me session alive at day 20" true
    (Option.is_some (Session.principal s_rem_20d));
  ignore (Result.get_ok (store.persist ~clock s_rem_20d));
  (* Day 30 + 1s: expires due to 30d non-sliding absolute cap *)
  Eio_mock.Clock.set_time mock_clock (t_rem +. 2_592_001.0);
  let s_rem_exp = store.load_or_create ~clock ~cookie_value:(Some ck_rem) in
  Alcotest.(check bool)
    "remember_me session expired past 30d absolute cap" true
    (Option.is_none (Session.principal s_rem_exp));

  (* 3. Prune expired removes stale rows and keeps live rows *)
  let t_prune = t_rem +. 3_000_000.0 in
  Eio_mock.Clock.set_time mock_clock t_prune;
  let s_old1 = store.load_or_create ~clock ~cookie_value:None in
  Session.set_principal s_old1 (Some principal);
  ignore (Result.get_ok (store.persist ~clock s_old1));
  let s_old2 = store.load_or_create ~clock ~cookie_value:None in
  Session.set_principal s_old2 (Some principal);
  ignore (Result.get_ok (store.persist ~clock s_old2));
  (* Advance 3h so old1 and old2 are expired, then create one live session *)
  let t_prune_later = t_prune +. 10_800.0 in
  Eio_mock.Clock.set_time mock_clock t_prune_later;
  let s_live = store.load_or_create ~clock ~cookie_value:None in
  Session.set_principal s_live (Some principal);
  let ck_live = Result.get_ok (store.persist ~clock s_live) in
  let now_pt = Option.get (Ptime.of_float_s t_prune_later) in
  let pruned = Store.prune_expired pool ~now:now_pt in
  Alcotest.(check int) "pruned 2 expired rows" 2 pruned;
  Alcotest.(check int)
    "1 live row remains" 1
    (List.length (list_session_rows pool));

  (* 4. User deletion cascades cleanly *)
  delete_user pool ~id:uid_s;
  Alcotest.(check int)
    "ON DELETE CASCADE removed user's sessions" 0
    (List.length (list_session_rows pool));
  let s_after_del = store.load_or_create ~clock ~cookie_value:(Some ck_live) in
  Alcotest.(check bool)
    "deleted user's cookie returns anonymous session" true
    (Option.is_none (Session.principal s_after_del))

let run_clean_anon_and_remember_matrix _dialect pool =
  let mock_clock = Eio_mock.Clock.make () in
  let t0 = 1_700_500_000.0 in
  Eio_mock.Clock.set_time mock_clock t0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let uid_s = "01950000-0000-7000-8000-000000000404" in
  let uid = Result.get_ok (Camavel_shared.Id.User_id.of_string uid_s) in
  insert_user pool ~id:uid_s ~email:"clean@example.com" ~verified_at:None;
  let principal : Session.Principal.t =
    { user_id = uid; email = "clean@example.com"; email_verified_at = None }
  in

  (* 1. Clean anonymous GET executes 0 SQL queries and emits no Set-Cookie *)
  let db_store = Store.database ~pool () in
  let query_count = ref 0 in
  let resp_anon =
    Db.Observer.with_observer
      (fun _ev -> incr query_count)
      (fun () ->
        let req = Http.Request.make_test GET "/public-page" in
        Store.Middleware.wrap ~store:db_store ~clock ~secure_cookies:false
          (fun _req -> Http.Response.text Http.Status.ok "hello")
          req)
  in
  Alcotest.(check int) "0 SQL queries on clean anonymous GET" 0 !query_count;
  Alcotest.(check int)
    "0 Set-Cookie headers on clean anonymous GET" 0
    (List.length
       (Http.Headers.get_all (Http.Response.headers resp_anon) "Set-Cookie"));
  Alcotest.(check int)
    "0 rows written to sessions table" 0
    (List.length (list_session_rows pool));

  List.iter
    (fun (store : Session.Store.t) ->
      let s = store.load_or_create ~clock ~cookie_value:None in
      Session.set_principal s (Some principal);
      let cookie_value = Some (Result.get_ok (store.persist ~clock s)) in
      let pending = store.load_or_create ~clock ~cookie_value in
      let logout = store.load_or_create ~clock ~cookie_value in
      Session.invalidate logout;
      ignore (Result.get_ok (store.persist ~clock logout));
      Alcotest.(check string)
        "deleted entry stays absent" ""
        (Result.get_ok (store.persist ~clock pending));
      Alcotest.(check bool)
        "no stored entry" false
        (Session.loaded_from_store (store.load_or_create ~clock ~cookie_value)))
    [ Store.in_memory (); Session.Store.in_memory (); db_store ];
  (* 2. remember_me expiry matrix across database, cookie_aead, and in_memory *)
  let codec =
    Session.Codec.create ~key_material:"0123456789abcdef0123456789abcdef"
      ~cookie_name:"camavel_session" ~ttl_s:7200 ()
  in
  let backends =
    [
      ("database", Store.database ~pool ());
      ("cookie_aead", Store.cookie_aead ~codec ~cookie_name:"camavel_session" ());
      ("in_memory", Store.in_memory ());
    ]
  in
  List.iter
    (fun (label, store) ->
      Eio_mock.Clock.set_time mock_clock t0;
      let s = store.Session.Store.load_or_create ~clock ~cookie_value:None in
      Session.set_principal s (Some principal);
      Session.set_remember_me s true;
      let ck = Result.get_ok (store.persist ~clock s) in
      (* Past 2h idle_ttl_s (+7201s) and past 15d (+1_296_000s): still authenticated *)
      Eio_mock.Clock.set_time mock_clock (t0 +. 7_201.0);
      let s_2h = store.load_or_create ~clock ~cookie_value:(Some ck) in
      Alcotest.(check bool)
        (label ^ " remember_me survives >2h idle")
        true
        (Option.is_some (Session.principal s_2h));
      Eio_mock.Clock.set_time mock_clock (t0 +. 1_296_000.0);
      let s_15d = store.load_or_create ~clock ~cookie_value:(Some ck) in
      Alcotest.(check bool)
        (label ^ " remember_me survives 15d idle (30d policy)")
        true
        (Option.is_some (Session.principal s_15d));
      let ck2 = Result.get_ok (store.persist ~clock s_15d) in
      (* Past 30d absolute cap: expired even after day-15 activity *)
      Eio_mock.Clock.set_time mock_clock (t0 +. 2_592_001.0);
      let s_30d = store.load_or_create ~clock ~cookie_value:(Some ck2) in
      Alcotest.(check bool)
        (label ^ " remember_me expires past 30d absolute cap")
        true
        (Option.is_none (Session.principal s_30d)))
    backends

let run_skip_persist _dialect pool =
  let session_activity () =
    let req =
      match Db.Pool.dialect pool with
      | Db.Dialect.Postgres ->
          Caqti_request.Infix.(
            (Caqti_type.unit ->* Caqti_type.(t2 string string))
            @@ "SELECT id, last_active_at::text FROM sessions")
      | Db.Dialect.Sqlite ->
          Caqti_request.Infix.(
            (Caqti_type.unit ->* Caqti_type.(t2 string string))
            @@ "SELECT id, last_active_at FROM sessions")
    in
    Db.Query.On_pool.collect_list ~name:"test.session_activity" pool req ()
  in
  let mock_clock = Eio_mock.Clock.make () in
  let t0 = 1_700_900_000.0 in
  Eio_mock.Clock.set_time mock_clock t0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let uid_s = "01950000-0000-7000-8000-000000000505" in
  let uid = Result.get_ok (Camavel_shared.Id.User_id.of_string uid_s) in
  insert_user pool ~id:uid_s ~email:"skip@example.com" ~verified_at:None;
  let principal : Session.Principal.t =
    { user_id = uid; email = "skip@example.com"; email_verified_at = None }
  in
  let store = Store.database ~pool () in
  let session = store.load_or_create ~clock ~cookie_value:None in
  Session.set_principal session (Some principal);
  let cookie = Result.get_ok (store.persist ~clock session) in
  let before = list_session_rows pool in
  let activity_before = session_activity () in
  let run ?(skip = false) ?(during = ignore) () =
    let req =
      Http.Request.make_test
        ~headers:[ ("Cookie", "camavel_session=" ^ cookie) ]
        GET "/api/posts"
    in
    Store.Middleware.wrap ~store ~clock ~secure_cookies:false
      ~skip_persist:(fun _ -> skip)
      (fun _req ->
        during ();
        Http.Response.text Http.Status.ok "ok")
      req
  in
  Eio_mock.Clock.set_time mock_clock (t0 +. 60.0);
  let skipped = run ~skip:true () in
  Alcotest.(check int)
    "skip_persist emits no Set-Cookie" 0
    (List.length
       (Http.Headers.get_all (Http.Response.headers skipped) "Set-Cookie"));
  Alcotest.(check (list (pair string string)))
    "skip_persist leaves the stored session untouched" before
    (list_session_rows pool);
  Alcotest.(check (list (pair string string)))
    "skip_persist leaves last_active_at untouched" activity_before
    (session_activity ());
  Eio_mock.Clock.set_time mock_clock (t0 +. 120.0);
  let persisted = run () in
  Alcotest.(check bool)
    "without skip_persist the cookie is refreshed" true
    (Option.is_some
       (parse_cookie_from_response ~name:"camavel_session" persisted));
  Alcotest.(check bool)
    "without skip_persist last_active_at changes" true
    (activity_before <> session_activity ());
  Eio_mock.Clock.set_time mock_clock (t0 +. 180.0);
  let late =
    run
      ~during:(fun () -> ignore (Store.revoke_user_sessions pool ~user_id:uid))
      ()
  in
  Alcotest.(check int)
    "a request that outlives its session leaves the cookies alone" 0
    (List.length
       (Http.Headers.get_all (Http.Response.headers late) "Set-Cookie"));
  Alcotest.(check int)
    "the revoked session is not stored again" 0
    (List.length (list_session_rows pool))

let () =
  Alcotest.run "test_session_store_db"
    [
      ( "Drivers_and_sha256_at_rest",
        [
          Alcotest.test_case "sqlite3 WAL" `Quick (fun () ->
              with_sqlite_0001 run_drivers_and_sha256);
          Alcotest.test_case "postgres 16" `Quick (fun () ->
              with_postgres_0001 run_drivers_and_sha256);
        ] );
      ( "Fixation_rotation",
        [
          Alcotest.test_case "sqlite3 WAL" `Quick (fun () ->
              with_sqlite_0001 run_fixation_rotation);
          Alcotest.test_case "postgres 16" `Quick (fun () ->
              with_postgres_0001 run_fixation_rotation);
        ] );
      ( "Expiry_and_pruning",
        [
          Alcotest.test_case "sqlite3 WAL" `Quick (fun () ->
              with_sqlite_0001 run_expiry_and_pruning);
          Alcotest.test_case "postgres 16" `Quick (fun () ->
              with_postgres_0001 run_expiry_and_pruning);
        ] );
      ( "Clean_anon_and_remember_matrix",
        [
          Alcotest.test_case "sqlite3 WAL" `Quick (fun () ->
              with_sqlite_0001 run_clean_anon_and_remember_matrix);
          Alcotest.test_case "postgres 16" `Quick (fun () ->
              with_postgres_0001 run_clean_anon_and_remember_matrix);
        ] );
      ( "Skip_persist",
        [
          Alcotest.test_case "sqlite3 WAL" `Quick (fun () ->
              with_sqlite_0001 run_skip_persist);
          Alcotest.test_case "postgres 16" `Quick (fun () ->
              with_postgres_0001 run_skip_persist);
        ] );
    ]
