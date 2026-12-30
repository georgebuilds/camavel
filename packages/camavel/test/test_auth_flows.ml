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

let insert_legacy_user pool ~user_id ~email ~raw_password_hash =
  let req =
    match Db.Pool.dialect pool with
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
  ignore
    (Db.Tx.transaction pool (fun tx ->
         Db.Query.exec ~name:"test.insert_legacy_user" tx req
           ( Camavel_shared.Id.User_id.to_string user_id,
             email,
             raw_password_hash );
         Ok ()))

let run_legacy_password_upgrade _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  let t0 = 1_700_100_000.0 in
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

  (* Seed two migrated accounts with legacy non-Argon2id hashes (one >= 12B, one 8B Laravel password) *)
  let uid_long =
    Result.get_ok
      (Camavel_shared.Id.User_id.of_string
         "01950000-0000-7000-8000-000000000601")
  in
  let uid_short =
    Result.get_ok
      (Camavel_shared.Id.User_id.of_string
         "01950000-0000-7000-8000-000000000602")
  in
  let legacy_hash_long = "$2y$12$legacy-fixture:legacy-passphrase-123" in
  let legacy_hash_short = "$2y$12$legacy-fixture:short888" in
  insert_legacy_user pool ~user_id:uid_long ~email:"legacy@example.com"
    ~raw_password_hash:legacy_hash_long;
  insert_legacy_user pool ~user_id:uid_short ~email:"short-legacy@example.com"
    ~raw_password_hash:legacy_hash_short;

  (* 1. Without legacy_verifier, legacy hashes fail login cleanly *)
  let auth_default = Auth.create ~env ~repo ~password_cost:fast_cost () in
  let s0 = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "legacy hash rejected when legacy_verifier is omitted" true
    (match
       Auth.login auth_default ~session:s0 ~client_ip:"127.0.0.1"
         ~email:"legacy@example.com" ~password:"legacy-passphrase-123"
         ~remember_me:false
     with
    | Error `Invalid_credentials -> true
    | _ -> false);

  (* 2. With legacy_verifier, offloaded check verifies and upgrades to Argon2id *)
  let legacy_calls = Atomic.make 0 in
  let legacy_worker_domain = Atomic.make None in
  let main_domain = (Domain.self () :> int) in
  let legacy_verifier ~pool ~encoded plaintext =
    ignore (Atomic.fetch_and_add legacy_calls 1);
    Eio.Executor_pool.submit_exn pool ~weight:1.0 (fun () ->
        Atomic.set legacy_worker_domain (Some (Domain.self () :> int));
        let prefix = "$2y$12$legacy-fixture:" in
        if not (String.starts_with ~prefix encoded) then false
        else
          let expected =
            String.sub encoded (String.length prefix)
              (String.length encoded - String.length prefix)
          in
          String.equal expected plaintext)
  in
  let auth_with_legacy =
    Auth.create ~env ~repo ~password_cost:fast_cost ~legacy_verifier ()
  in

  (* Unknown email must not invoke legacy_verifier *)
  let s_unknown = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "unknown account fails without calling legacy_verifier" true
    (match
       Auth.login auth_with_legacy ~session:s_unknown ~client_ip:"127.0.0.2"
         ~email:"nobody@example.com" ~password:"legacy-passphrase-123"
         ~remember_me:false
     with
    | Error `Invalid_credentials -> true
    | _ -> false);
  Alcotest.(check int)
    "legacy_verifier not called for unknown email" 0 (Atomic.get legacy_calls);

  (* Wrong password invokes legacy_verifier, fails, and keeps legacy hash *)
  let s_wrong = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "wrong legacy password fails" true
    (match
       Auth.login auth_with_legacy ~session:s_wrong ~client_ip:"127.0.0.3"
         ~email:"legacy@example.com" ~password:"wrong-legacy-password"
         ~remember_me:false
     with
    | Error `Invalid_credentials -> true
    | _ -> false);
  Alcotest.(check int)
    "legacy_verifier called once on wrong password" 1 (Atomic.get legacy_calls);
  let still_legacy = Option.get (repo.find_by_id pool uid_long) in
  Alcotest.(check string)
    "stored hash unchanged after failed legacy login" legacy_hash_long
    still_legacy.password_hash;

  (* Correct password verifies via legacy_verifier and immediately upgrades to Argon2id *)
  let s_ok = sessions.load_or_create ~clock ~cookie_value:None in
  (match
     Auth.login auth_with_legacy ~session:s_ok ~client_ip:"127.0.0.3"
       ~email:"legacy@example.com" ~password:"legacy-passphrase-123"
       ~remember_me:false
   with
  | Ok p ->
      Alcotest.(check string)
        "logged in principal email" "legacy@example.com" p.email
  | Error _ -> Alcotest.fail "Expected legacy login to succeed");
  Alcotest.(check int)
    "legacy_verifier called on first valid legacy login" 2
    (Atomic.get legacy_calls);
  Alcotest.(check bool)
    "legacy_verifier ran on executor_pool worker domain" true
    (match Atomic.get legacy_worker_domain with
    | Some wid -> wid <> main_domain
    | None -> false);

  let upgraded = Option.get (repo.find_by_id pool uid_long) in
  Alcotest.(check bool)
    "stored hash upgraded to Argon2id v19" true
    (String.starts_with ~prefix:"$argon2id$v=19$" upgraded.password_hash);
  Alcotest.(check bool)
    "upgraded hash no longer needs rehash" false
    (Pw.needs_rehash ~target_cost:fast_cost upgraded.password_hash);

  (* Subsequent logins (both valid and invalid) use Argon2id directly and never invoke legacy_verifier *)
  let s_second = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "second login succeeds via Argon2id" true
    (Result.is_ok
       (Auth.login auth_with_legacy ~session:s_second ~client_ip:"127.0.0.3"
          ~email:"legacy@example.com" ~password:"legacy-passphrase-123"
          ~remember_me:false));
  let s_bad_after = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "wrong password after upgrade rejected via Argon2id" true
    (match
       Auth.login auth_with_legacy ~session:s_bad_after ~client_ip:"127.0.0.4"
         ~email:"legacy@example.com" ~password:"not-the-password"
         ~remember_me:false
     with
    | Error `Invalid_credentials -> true
    | _ -> false);
  Alcotest.(check int)
    "legacy_verifier never called again after upgrade" 2
    (Atomic.get legacy_calls);

  (* Short 8-byte migrated legacy password also upgrades cleanly to Argon2id *)
  let s_short = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "8-byte legacy password verifies and upgrades" true
    (Result.is_ok
       (Auth.login auth_with_legacy ~session:s_short ~client_ip:"127.0.0.5"
          ~email:"short-legacy@example.com" ~password:"short888"
          ~remember_me:false));
  let upgraded_short = Option.get (repo.find_by_id pool uid_short) in
  Alcotest.(check bool)
    "8-byte legacy hash upgraded to Argon2id v19" true
    (String.starts_with ~prefix:"$argon2id$v=19$" upgraded_short.password_hash);
  let s_short_2 = sessions.load_or_create ~clock ~cookie_value:None in
  Alcotest.(check bool)
    "upgraded 8-byte account signs in directly via Argon2id" true
    (Result.is_ok
       (Auth.login auth_default ~session:s_short_2 ~client_ip:"127.0.0.5"
          ~email:"short-legacy@example.com" ~password:"short888"
          ~remember_me:false))

let test_password_cost_plaintext_and_phc_validation () =
  let module A = Camavel.Auth.Password in
  let valid = A.owasp_production in
  (match A.validate_cost valid with
  | Ok _ -> ()
  | Error msg -> Alcotest.fail ("OWASP cost rejected: " ^ msg));
  let invalid_cost label cost =
    match A.validate_cost cost with
    | Error msg ->
        Alcotest.(check bool) (label ^ " message") true (String.length msg > 0)
    | Ok _ -> Alcotest.fail (label ^ " was accepted")
  in
  invalid_cost "small memory" { valid with m_cost_kib = 1023 };
  invalid_cost "large memory" { valid with m_cost_kib = 4_194_305 };
  invalid_cost "zero time" { valid with t_cost = 0 };
  invalid_cost "large time" { valid with t_cost = 1001 };
  invalid_cost "zero lanes" { valid with parallelism = 0 };
  invalid_cost "large lanes" { valid with parallelism = 65 };
  invalid_cost "memory below lanes"
    { valid with m_cost_kib = 1024; parallelism = 200 };
  invalid_cost "small hash" { valid with hash_len = 15 };
  invalid_cost "large hash" { valid with hash_len = 1025 };
  invalid_cost "small salt" { valid with salt_len = 15 };
  invalid_cost "large salt" { valid with salt_len = 1025 };
  (match A.validate_plain "correct horse battery staple" with
  | Ok _ -> ()
  | Error _ -> Alcotest.fail "valid password rejected");
  (match A.validate_plain "short" with
  | Error (`Too_short _) -> ()
  | _ -> Alcotest.fail "short password accepted");
  (match A.validate_plain (String.make 129 'a') with
  | Error (`Too_long _) -> ()
  | _ -> Alcotest.fail "long password accepted");
  (match A.validate_plain "has\000nul byte" with
  | Error `Contains_null_byte -> ()
  | _ -> Alcotest.fail "NUL password accepted");
  let valid_phc =
    "$argon2id$v=19$m=19456,t=2,p=1$c29tZXNhbHRzb21lc2FsdA$AAAAAAAAAAAAAAAAAAAAAA"
  in
  (match A.of_phc_string valid_phc with
  | Ok hash ->
      Alcotest.(check string) "PHC roundtrip" valid_phc (A.to_phc_string hash)
  | Error err ->
      Alcotest.fail
        ("valid PHC rejected: " ^ Format.asprintf "%a" A.pp_error err));
  List.iter
    (fun bad ->
      match A.of_phc_string bad with
      | Error err ->
          Alcotest.(check bool)
            ("malformed PHC message " ^ bad)
            true
            (String.length (Format.asprintf "%a" A.pp_error err) > 0)
      | Ok _ -> Alcotest.fail ("malformed PHC accepted: " ^ bad))
    [
      "";
      "not-a-phc";
      "$argon2i$v=19$m=19456,t=2,p=1$c29tZXNhbHRzb21lc2FsdA$AAAAAAAAAAAAAAAAAAAAAA";
      "$argon2id$v=18$m=19456,t=2,p=1$c29tZXNhbHRzb21lc2FsdA$AAAAAAAAAAAAAAAAAAAAAA";
      "$argon2id$v=19$m=abc,t=2,p=1$c29tZXNhbHRzb21lc2FsdA$AAAAAAAAAAAAAAAAAAAAAA";
      "$argon2id$v=19$m=19456,t=2,p=1$***$AAAAAAAAAAAAAAAAAAAAAA";
      "$argon2id$v=19$m=19456,t=2,p=1$c29tZXNhbHRzb21lc2FsdA$short";
      "$argon2id$v=19$m=19456,t=2,p=1";
    ]

let exec_sql pool sql =
  Db.Pool.with_connection pool (fun conn ->
      match Db.Pool.Internal.exec_oneshot conn sql with
      | Ok () -> ()
      | Error err -> failwith (Caqti_error.show err))

let count_hook_audit pool =
  let req =
    Caqti_request.Infix.(
      (Caqti_type.unit ->! Caqti_type.int64)
      @@ "SELECT COUNT(*) FROM reset_hook_audit")
  in
  Db.Query.On_pool.find ~name:"test.count_hook_audit" pool req ()

let insert_hook_audit_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->. Caqti_type.unit)
    @@ "INSERT INTO reset_hook_audit (user_id) VALUES (?)")

let with_auth_env pool f =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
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
  f env sessions clock

let run_authenticate_without_session _dialect pool =
  with_auth_env pool (fun env sessions clock ->
      let auth =
        Auth.create ~env ~repo:(make_repo ()) ~password_cost:fast_cost ()
      in
      let uid =
        Result.get_ok
          (Camavel_shared.Id.User_id.of_string
             "01950000-0000-7000-8000-000000000601")
      in
      let session = sessions.load_or_create ~clock ~cookie_value:None in
      (match
         Auth.register auth ~session ~client_ip:"127.0.0.1"
           ~new_user_id:(fun () -> uid)
           ~email:"auth-check@example.com" ~password:"authenticate-passphrase"
           ~password_confirmation:"authenticate-passphrase"
       with
      | Ok _ -> ()
      | Error _ -> Alcotest.fail "registration failed");
      let in_progress = ref false in
      let repo = make_repo () in
      let observe db email =
        let rule = Auth.Throttle.default_policy.login_per_account in
        let subject = "127.0.0.1|" ^ email in
        let key =
          Auth.Throttle.derive_bucket_key ~app_key:env.config.app_key
            ~scope:rule.scope ~subject
        in
        let req =
          Caqti_request.Infix.(
            (Caqti_type.string ->! Caqti_type.int64)
            @@ "SELECT count(*) FROM auth_rate_buckets WHERE bucket_key = ? \
                AND attempts > 0")
        in
        in_progress := Db.Query.On_pool.find db req key = 1L;
        repo.find_by_email db email
      in
      let auth =
        Auth.create ~env
          ~repo:{ repo with find_by_email = observe }
          ~password_cost:fast_cost ()
      in
      let probe = sessions.load_or_create ~clock ~cookie_value:None in
      Alcotest.(check bool)
        "probe starts anonymous" true
        (Option.is_none (Session.principal probe));
      (match
         Auth.authenticate auth ~client_ip:"127.0.0.1"
           ~email:"auth-check@example.com" ~password:"authenticate-passphrase"
       with
      | Ok acct ->
          Alcotest.(check string)
            "returns the account email" "auth-check@example.com" acct.email
      | Error _ -> Alcotest.fail "authenticate rejected a valid password");
      Alcotest.(check bool)
        "attempt reserved before account lookup" true !in_progress;
      Alcotest.(check bool)
        "authenticate does not touch the session" true
        (Option.is_none (Session.principal probe));
      (match
         Auth.authenticate auth ~client_ip:"127.0.0.1"
           ~email:"auth-check@example.com" ~password:"wrong-passphrase"
       with
      | Error `Invalid_credentials -> ()
      | _ -> Alcotest.fail "wrong password was accepted");
      match
        Auth.login auth ~session:probe ~client_ip:"127.0.0.1"
          ~email:"auth-check@example.com" ~password:"authenticate-passphrase"
          ~remember_me:false
      with
      | Ok principal ->
          Alcotest.(check bool)
            "login still binds the principal" true
            (Option.is_some (Session.principal probe));
          Alcotest.(check string)
            "principal email" "auth-check@example.com" principal.email
      | Error _ -> Alcotest.fail "login rejected a valid password")

let run_reset_hook_atomic _dialect pool =
  with_auth_env pool (fun env sessions clock ->
      exec_sql pool "CREATE TABLE reset_hook_audit (user_id TEXT NOT NULL)";
      let repo = make_repo () in
      let hook tx ~user_id =
        Db.Query.exec ~name:"test.reset_hook_audit" tx insert_hook_audit_req
          (Camavel_shared.Id.User_id.to_string user_id)
      in
      let auth =
        Auth.create ~env ~repo ~password_cost:fast_cost ~on_password_reset:hook
          ()
      in
      let uid1 =
        Result.get_ok
          (Camavel_shared.Id.User_id.of_string
             "01950000-0000-7000-8000-000000000602")
      in
      let s1 = sessions.load_or_create ~clock ~cookie_value:None in
      (match
         Auth.register auth ~session:s1 ~client_ip:"127.0.0.1"
           ~new_user_id:(fun () -> uid1)
           ~email:"hook-one@example.com" ~password:"hook-one-passphrase"
           ~password_confirmation:"hook-one-passphrase"
       with
      | Ok _ -> ()
      | Error _ -> Alcotest.fail "registration failed");
      let s2 = sessions.load_or_create ~clock ~cookie_value:None in
      (match
         Auth.login auth ~session:s2 ~client_ip:"127.0.0.1"
           ~email:"hook-one@example.com" ~password:"hook-one-passphrase"
           ~remember_me:false
       with
      | Ok _ -> ()
      | Error _ -> Alcotest.fail "login failed");
      let ck1 = Result.get_ok (sessions.persist ~clock s1) in
      ignore (Result.get_ok (sessions.persist ~clock s2));
      let issued =
        match
          Auth.request_password_reset auth ~client_ip:"127.0.0.1"
            ~email:"hook-one@example.com"
        with
        | Ok (Some issued) -> issued
        | _ -> Alcotest.fail "reset token missing"
      in
      let raw = Reset.expose_for_url issued.raw_token in
      let reset_session =
        sessions.load_or_create ~clock ~cookie_value:(Some ck1)
      in
      (match
         Auth.reset_password auth ~session:reset_session ~client_ip:"127.0.0.1"
           ~raw_token:raw ~password:"hook-one-new-passphrase"
           ~password_confirmation:"hook-one-new-passphrase"
       with
      | Ok () -> ()
      | Error _ -> Alcotest.fail "reset failed");
      Alcotest.(check int64) "hook committed once" 1L (count_hook_audit pool);
      Alcotest.(check int64)
        "sessions revoked" 0L
        (count_user_sessions pool (Camavel_shared.Id.User_id.to_string uid1));

      let uid2 =
        Result.get_ok
          (Camavel_shared.Id.User_id.of_string
             "01950000-0000-7000-8000-000000000603")
      in
      let failing_auth =
        Auth.create ~env ~repo ~password_cost:fast_cost
          ~on_password_reset:(fun _tx ~user_id:_ -> failwith "hook exploded")
          ()
      in
      let s3 = sessions.load_or_create ~clock ~cookie_value:None in
      (match
         Auth.register failing_auth ~session:s3 ~client_ip:"127.0.0.2"
           ~new_user_id:(fun () -> uid2)
           ~email:"hook-two@example.com" ~password:"hook-two-passphrase"
           ~password_confirmation:"hook-two-passphrase"
       with
      | Ok _ -> ()
      | Error _ -> Alcotest.fail "second registration failed");
      let s4 = sessions.load_or_create ~clock ~cookie_value:None in
      (match
         Auth.login failing_auth ~session:s4 ~client_ip:"127.0.0.2"
           ~email:"hook-two@example.com" ~password:"hook-two-passphrase"
           ~remember_me:false
       with
      | Ok _ -> ()
      | Error _ -> Alcotest.fail "second login failed");
      let ck2 = Result.get_ok (sessions.persist ~clock s3) in
      ignore (Result.get_ok (sessions.persist ~clock s4));
      let issued2 =
        match
          Auth.request_password_reset failing_auth ~client_ip:"127.0.0.2"
            ~email:"hook-two@example.com"
        with
        | Ok (Some issued) -> issued
        | _ -> Alcotest.fail "second reset token missing"
      in
      let raw2 = Reset.expose_for_url issued2.raw_token in
      let s5 = sessions.load_or_create ~clock ~cookie_value:(Some ck2) in
      let raised =
        match
          Auth.reset_password failing_auth ~session:s5 ~client_ip:"127.0.0.2"
            ~raw_token:raw2 ~password:"hook-two-new-passphrase"
            ~password_confirmation:"hook-two-new-passphrase"
        with
        | _ -> false
        | exception Failure msg -> String.equal msg "hook exploded"
        | exception _ -> false
      in
      Alcotest.(check bool) "failing hook propagates" true raised;
      Alcotest.(check int64)
        "session revocation rolled back" 2L
        (count_user_sessions pool (Camavel_shared.Id.User_id.to_string uid2));
      (match
         Auth.login failing_auth
           ~session:(sessions.load_or_create ~clock ~cookie_value:None)
           ~client_ip:"127.0.0.2" ~email:"hook-two@example.com"
           ~password:"hook-two-passphrase" ~remember_me:false
       with
      | Ok _ -> ()
      | Error _ -> Alcotest.fail "old password changed despite rollback");
      let retry_session = sessions.load_or_create ~clock ~cookie_value:None in
      match
        Auth.reset_password auth ~session:retry_session ~client_ip:"127.0.0.2"
          ~raw_token:raw2 ~password:"hook-two-new-passphrase"
          ~password_confirmation:"hook-two-new-passphrase"
      with
      | Ok () -> ()
      | Error _ ->
          Alcotest.fail "reset token was consumed by the rolled-back attempt")

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_auth_flows"
    [
      ( "Password_reset_lifecycle",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "reset token SHA-256, supersede, concurrent single-use, session \
           revocation, TTL, prune"
          run_password_reset_lifecycle );
      ( "Legacy_password_upgrade",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "legacy_verifier fallback and immediate transparent Argon2id upgrade"
          run_legacy_password_upgrade );
      ( "Authenticate",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "Auth.authenticate verifies credentials without touching a session"
          run_authenticate_without_session );
      ( "Reset_hook",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "reset hook commits and rolls back with session revocation"
          run_reset_hook_atomic );
      ( "Password_validation",
        [
          Alcotest.test_case
            "Argon2id cost bounds, plaintext limits, and PHC validation" `Quick
            test_password_cost_plaintext_and_phc_validation;
        ] );
    ]
