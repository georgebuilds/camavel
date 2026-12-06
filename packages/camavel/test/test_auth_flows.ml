module Auth = Camavel.Auth
module Pw = Auth.Password
module Reset = Auth.Reset_token
module Session = Camavel_http.Session
module Store = Camavel_http.Session_store
module Db = Camavel_db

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

let fast_cost =
  {
    Pw.m_cost_kib = 1024;
    t_cost = 1;
    parallelism = 1;
    hash_len = 32;
    salt_len = 16;
  }

let make_repo () : Auth.repository =
  let find_by_email pool email =
    let req =
      match Db.Pool.dialect pool with
      | Db.Dialect.Postgres ->
          Caqti_request.Infix.(
            (Caqti_type.string
            ->? Caqti_type.(t4 string string string (option string)))
            @@ "SELECT id::text, email, password_hash, \
                to_char(email_verified_at AT TIME ZONE 'UTC', \
                'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"') FROM users WHERE email = \
                ?")
      | Db.Dialect.Sqlite ->
          Caqti_request.Infix.(
            (Caqti_type.string
            ->? Caqti_type.(t4 string string string (option string)))
            @@ "SELECT id, email, password_hash, email_verified_at FROM users \
                WHERE email = ?")
    in
    match
      Db.Query.On_pool.find_opt ~name:"test.find_by_email" pool req email
    with
    | None -> None
    | Some (id_s, em, ph, v_at) -> (
        match Camavel_shared.Id.User_id.of_string id_s with
        | Ok user_id ->
            Some
              {
                Auth.user_id;
                email = em;
                password_hash = ph;
                email_verified_at = v_at;
              }
        | Error _ -> None)
  in
  let find_by_id pool uid =
    let req =
      match Db.Pool.dialect pool with
      | Db.Dialect.Postgres ->
          Caqti_request.Infix.(
            (Caqti_type.string
            ->? Caqti_type.(t4 string string string (option string)))
            @@ "SELECT id::text, email, password_hash, \
                to_char(email_verified_at AT TIME ZONE 'UTC', \
                'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"') FROM users WHERE id = \
                ?::text::uuid")
      | Db.Dialect.Sqlite ->
          Caqti_request.Infix.(
            (Caqti_type.string
            ->? Caqti_type.(t4 string string string (option string)))
            @@ "SELECT id, email, password_hash, email_verified_at FROM users \
                WHERE id = ?")
    in
    match
      Db.Query.On_pool.find_opt ~name:"test.find_by_id" pool req
        (Camavel_shared.Id.User_id.to_string uid)
    with
    | None -> None
    | Some (id_s, em, ph, v_at) -> (
        match Camavel_shared.Id.User_id.of_string id_s with
        | Ok user_id ->
            Some
              {
                Auth.user_id;
                email = em;
                password_hash = ph;
                email_verified_at = v_at;
              }
        | Error _ -> None)
  in
  let insert_user tx ~user_id ~email ~password_hash =
    let req =
      match Db.Tx.dialect tx with
      | Db.Dialect.Postgres ->
          Caqti_request.Infix.(
            (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
            @@ "INSERT INTO users (id, email, password_hash) VALUES \
                (?::text::uuid, ?, ?)")
      | Db.Dialect.Sqlite ->
          Caqti_request.Infix.(
            (Caqti_type.(t3 string string string) ->. Caqti_type.unit)
            @@ "INSERT INTO users (id, email, password_hash) VALUES (?, ?, ?)")
    in
    let ph_s = Pw.to_phc_string password_hash in
    Db.Tx.savepoint_on_unique tx ~sqlite_columns:[ "users.email" ]
      ~constraint_:"users_email_key"
      (fun () -> `Email_taken)
      (fun sp_tx ->
        Db.Query.exec ~name:"test.insert_user" sp_tx req
          (Camavel_shared.Id.User_id.to_string user_id, email, ph_s);
        Ok
          {
            Auth.user_id;
            email;
            password_hash = ph_s;
            email_verified_at = None;
          })
  in
  let update_password_hash tx ~user_id ~password_hash =
    let req =
      match Db.Tx.dialect tx with
      | Db.Dialect.Postgres ->
          Caqti_request.Infix.(
            (Caqti_type.(t2 string string) ->. Caqti_type.unit)
            @@ "UPDATE users SET password_hash = ? WHERE id = ?::text::uuid")
      | Db.Dialect.Sqlite ->
          Caqti_request.Infix.(
            (Caqti_type.(t2 string string) ->. Caqti_type.unit)
            @@ "UPDATE users SET password_hash = ? WHERE id = ?")
    in
    Db.Query.exec ~name:"test.update_pw" tx req
      ( Pw.to_phc_string password_hash,
        Camavel_shared.Id.User_id.to_string user_id )
  in
  { Auth.find_by_email; find_by_id; insert_user; update_password_hash }

let list_token_hashes pool =
  let req =
    Caqti_request.Infix.(
      (Caqti_type.unit ->* Caqti_type.string)
      @@ "SELECT token_hash FROM password_reset_tokens")
  in
  Db.Query.On_pool.collect_list ~name:"test.list_token_hashes" pool req ()

let count_user_sessions pool uid_s =
  let req =
    match Db.Pool.dialect pool with
    | Db.Dialect.Postgres ->
        Caqti_request.Infix.(
          (Caqti_type.string ->! Caqti_type.int64)
          @@ "SELECT COUNT(*) FROM sessions WHERE user_id = ?::text::uuid")
    | Db.Dialect.Sqlite ->
        Caqti_request.Infix.(
          (Caqti_type.string ->! Caqti_type.int64)
          @@ "SELECT COUNT(*) FROM sessions WHERE user_id = ?")
  in
  Db.Query.On_pool.find ~name:"test.count_user_sessions" pool req uid_s

let run_password_reset_lifecycle _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  let t0 = 1_700_000_000.0 in
  Eio_mock.Clock.set_time mock_clock t0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let cfg = Camavel.Config.make_test ~session_driver:Store.Database () in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:2 stdenv#domain_mgr
  in
  let sessions = Store.database ~pool () in
  let env =
    Camavel.Env.make ~config:cfg ~clock ~fs:stdenv#fs
      ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
      ~executor_pool ~db:pool ~sessions ()
  in
  let repo = make_repo () in
  let auth = Auth.create ~env ~repo ~password_cost:fast_cost () in

  (* 1. Register user and establish two active database sessions *)
  let uid_s = "01950000-0000-7000-8000-000000000501" in
  let uid = Result.get_ok (Camavel_shared.Id.User_id.of_string uid_s) in
  let s_dev1 = sessions.load_or_create ~clock ~cookie_value:None in
  let p =
    match
      Auth.register auth ~session:s_dev1 ~client_ip:"127.0.0.1"
        ~new_user_id:(fun () -> uid)
        ~email:"Ada@Example.COM" ~password:"initial-passphrase-123"
        ~password_confirmation:"initial-passphrase-123"
    with
    | Ok p -> p
    | Error _ -> Alcotest.fail "Expected registration to succeed"
  in
  Alcotest.(check string) "email normalized" "ada@example.com" p.email;
  let ck1 = Result.get_ok (sessions.persist ~clock s_dev1) in

  let s_dev2 = sessions.load_or_create ~clock ~cookie_value:None in
  (match
     Auth.login auth ~session:s_dev2 ~client_ip:"127.0.0.1"
       ~email:"ada@example.com" ~password:"initial-passphrase-123"
       ~remember_me:true
   with
  | Ok _ -> ()
  | Error _ -> Alcotest.fail "Expected second device login to succeed");
  let ck2 = Result.get_ok (sessions.persist ~clock s_dev2) in
  Alcotest.(check int64)
    "2 active sessions before reset" 2L
    (count_user_sessions pool uid_s);

  (* 2. Issue first token, then issue second token (superseding first) *)
  let issued1 =
    match
      Auth.request_password_reset auth ~client_ip:"127.0.0.1"
        ~email:"ada@example.com"
    with
    | Ok (Some tok) -> tok
    | _ -> Alcotest.fail "Expected reset token 1"
  in
  let raw1 = Reset.expose_for_url issued1.raw_token in
  Alcotest.(check int)
    "256-bit base64url token length = 43" 43 (String.length raw1);
  Alcotest.(check string)
    "pp_raw_token redacts" "<REDACTED>"
    (Format.asprintf "%a" Reset.pp_raw_token issued1.raw_token);
  let hashes = list_token_hashes pool in
  Alcotest.(check (list string))
    "SHA-256 digest stored at rest (not raw token)"
    [ Reset.token_hash_sha256 issued1.raw_token ]
    hashes;
  Alcotest.(check bool)
    "raw token not stored in token_hash" false (List.mem raw1 hashes);

  let issued2 =
    match
      Auth.request_password_reset auth ~client_ip:"127.0.0.1"
        ~email:"ada@example.com"
    with
    | Ok (Some tok) -> tok
    | _ -> Alcotest.fail "Expected reset token 2"
  in
  let raw2 = Reset.expose_for_url issued2.raw_token in

  (* Superseded token 1 must be rejected *)
  let s_try1 = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "superseded token 1 rejected" true
    (match
       Auth.reset_password auth ~session:s_try1 ~client_ip:"127.0.0.1"
         ~raw_token:raw1 ~password:"new-passphrase-456"
         ~password_confirmation:"new-passphrase-456"
     with
    | Error `Invalid_or_expired_token -> true
    | _ -> false);

  (* 3. Concurrent two-fiber replay on token 2: exactly 1 succeeds, 1 rejected *)
  let s_race_a = sessions.load_or_create ~clock ~cookie_value:(Some ck1) in
  let s_race_b = sessions.load_or_create ~clock ~cookie_value:(Some ck2) in
  let res_a = ref None and res_b = ref None in
  Eio.Fiber.both
    (fun () ->
      res_a :=
        Some
          (Auth.reset_password auth ~session:s_race_a ~client_ip:"127.0.0.1"
             ~raw_token:raw2 ~password:"rotated-passphrase-789"
             ~password_confirmation:"rotated-passphrase-789"))
    (fun () ->
      res_b :=
        Some
          (Auth.reset_password auth ~session:s_race_b ~client_ip:"127.0.0.1"
             ~raw_token:raw2 ~password:"rotated-passphrase-999"
             ~password_confirmation:"rotated-passphrase-999"));
  let winners =
    List.filter
      (function Some (Ok ()) -> true | _ -> false)
      [ !res_a; !res_b ]
  in
  let rejected =
    List.filter
      (function Some (Error `Invalid_or_expired_token) -> true | _ -> false)
      [ !res_a; !res_b ]
  in
  Alcotest.(check int)
    "exactly 1 fiber won single-use reset" 1 (List.length winners);
  Alcotest.(check int)
    "exactly 1 fiber rejected on replay" 1 (List.length rejected);

  (* 4. Both pre-reset user sessions were revoked in SQL *)
  Alcotest.(check int64)
    "0 active sessions remain after reset" 0L
    (count_user_sessions pool uid_s);
  Alcotest.(check bool)
    "device 1 cookie unauthenticated" true
    (Option.is_none
       (Session.principal
          (sessions.load_or_create ~clock ~cookie_value:(Some ck1))));
  Alcotest.(check bool)
    "device 2 cookie unauthenticated" true
    (Option.is_none
       (Session.principal
          (sessions.load_or_create ~clock ~cookie_value:(Some ck2))));

  (* 5. Old password rejected; winning new password accepted *)
  let winning_pw =
    match !res_a with
    | Some (Ok ()) -> "rotated-passphrase-789"
    | _ -> "rotated-passphrase-999"
  in
  let s_login_old = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "old password rejected after reset" true
    (match
       Auth.login auth ~session:s_login_old ~client_ip:"127.0.0.1"
         ~email:"ada@example.com" ~password:"initial-passphrase-123"
         ~remember_me:false
     with
    | Error `Invalid_credentials -> true
    | _ -> false);
  let s_login_new = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "new password accepted after reset" true
    (Result.is_ok
       (Auth.login auth ~session:s_login_new ~client_ip:"127.0.0.1"
          ~email:"ada@example.com" ~password:winning_pw ~remember_me:false));

  (* 6. TTL expiration under Eio_mock.Clock + pruning *)
  let issued3 =
    match
      Auth.request_password_reset auth ~client_ip:"127.0.0.2"
        ~email:"ada@example.com"
    with
    | Ok (Some tok) -> tok
    | _ -> Alcotest.fail "Expected reset token 3"
  in
  let raw3 = Reset.expose_for_url issued3.raw_token in
  (* Advance past 3600s default TTL *)
  Eio_mock.Clock.set_time mock_clock (t0 +. 3_601.0);
  let s_exp = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "expired token rejected" true
    (match
       Auth.reset_password auth ~session:s_exp ~client_ip:"127.0.0.2"
         ~raw_token:raw3 ~password:"after-expiry-passphrase"
         ~password_confirmation:"after-expiry-passphrase"
     with
    | Error `Invalid_or_expired_token -> true
    | _ -> false);
  let pruned =
    Reset.prune_expired_or_consumed pool
      ~now:(Option.get (Ptime.of_float_s (t0 +. 3_601.0)))
  in
  Alcotest.(check bool) "pruned all 3 expired/consumed tokens" true (pruned = 3);

  (* 7. Per-(ip, account) login throttling blocks attacker IP without locking out
        legitimate user on another IP, and valid logins do not trigger NAT IP lockouts *)
  Eio_mock.Clock.set_time mock_clock (t0 +. 4_000.0);
  for _ = 1 to 5 do
    let s_bad = sessions.load_or_create ~clock ~cookie_value:None in
    Alcotest.(check bool)
      "attacker bad password returns Invalid_credentials" true
      (match
         Auth.login auth ~session:s_bad ~client_ip:"203.0.113.9"
           ~email:"ada@example.com" ~password:"wrong-password-123"
           ~remember_me:false
       with
      | Error `Invalid_credentials -> true
      | _ -> false)
  done;
  let s_att_6 = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "attacker 6th attempt from 203.0.113.9 is throttled" true
    (match
       Auth.login auth ~session:s_att_6 ~client_ip:"203.0.113.9"
         ~email:"ada@example.com" ~password:winning_pw ~remember_me:false
     with
    | Error (`Rate_limited _) -> true
    | _ -> false);
  let s_legit = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "legitimate owner on 198.51.100.4 still signs in cleanly" true
    (Result.is_ok
       (Auth.login auth ~session:s_legit ~client_ip:"198.51.100.4"
          ~email:"ada@example.com" ~password:winning_pw ~remember_me:false));
  for _ = 1 to 22 do
    let s_nat = sessions.load_or_create ~clock ~cookie_value:None in
    Alcotest.(check bool)
      "shared NAT valid login never triggers login_per_ip lockout" true
      (Result.is_ok
         (Auth.login auth ~session:s_nat ~client_ip:"198.51.100.4"
            ~email:"ada@example.com" ~password:winning_pw ~remember_me:false))
  done

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_auth_flows"
    [
      ( "Password_reset_lifecycle",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "reset token SHA-256, supersede, concurrent single-use, session \
           revocation, TTL, prune"
          run_password_reset_lifecycle );
    ]
