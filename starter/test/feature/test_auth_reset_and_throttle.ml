(* MIT License. Feature tests for non-enumerating forgot-password and persistent 429 auth throttling. *)

module Http = Camavel_http
module Inertia = Camavel_inertia
module Client = Camavel_test.Test_client
module Auth_harness = Camavel_test.Auth_harness
module Db = Camavel_db

let migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../database/migrations";
      "../database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate starter/database/migrations"

let header_opt headers name =
  let target = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.equal (String.lowercase_ascii k) target then Some v else None)
    headers

let list_rate_bucket_keys pool =
  let req =
    Caqti_request.Infix.(
      (Caqti_type.unit ->* Caqti_type.string)
      @@ "SELECT bucket_key FROM auth_rate_buckets")
  in
  Db.Query.On_pool.collect_list ~name:"test.list_buckets" pool req ()

let contains_sub ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec loop i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  nlen = 0 || loop 0

let make_env ~sw ~stdenv ~clock ~pool ~mail =
  let cfg =
    Camavel.Config.make_test ~asset_version:"test-v1"
      ~session_driver:Http.Session_store.Database ()
  in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:2 stdenv#domain_mgr
  in
  let sessions = Http.Session_store.database ~pool () in
  Camavel.Env.make ~config:cfg ~clock ~fs:stdenv#fs
    ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
    ~executor_pool ~db:pool ~sessions ~mail ()

let seed_user ~env ~pool ~email ~password =
  let hash =
    match
      Camavel.Auth.Password.hash ~pool:env.Camavel.Env.executor_pool
        ~cost:Auth_harness.fast_password_cost password
    with
    | Ok h -> Camavel.Auth.Password.to_phc_string h
    | Error _ -> Alcotest.fail "Failed to hash seed password"
  in
  let uid =
    Result.get_ok
      (Starter_shared.Ids.User_id.of_string
         "01950000-0000-7000-8000-000000000701")
  in
  match
    Db.Tx.transaction pool (fun tx ->
        Starter_app.Models.Accounts.create_user tx ~id:uid ~email
          ~password_hash:hash ~email_verified_at:None)
  with
  | Ok u -> u
  | Error `Email_taken -> Alcotest.fail "Duplicate seed user"

let run_non_enumerating_forgot_password _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let fake_mail = Camavel.Mail.Fake.make ~clock () in
  let env =
    make_env ~sw ~stdenv ~clock ~pool
      ~mail:(Camavel.Mail.Fake.service fake_mail)
  in
  let user =
    seed_user ~env ~pool ~email:"ada@example.com"
      ~password:"correct-passphrase-123"
  in
  let module Accounts = Starter_app.Models.Accounts in
  let repo = Accounts.auth_repository in
  let stale_repo =
    {
      repo with
      find_by_email =
        (fun db email ->
          Option.map
            (fun (a : Camavel.Auth.account_record) ->
              { a with password_hash = "legacy-before-reset" })
            (repo.find_by_email db email));
    }
  in
  let auth =
    Camavel.Auth.create ~env ~repo:stale_repo
      ~password_cost:Auth_harness.fast_password_cost
      ~legacy_verifier:(fun ~pool:_ ~encoded:_ _ -> true)
      ()
    |> Camavel.Auth.with_password_rehash Accounts.rehash
  in
  ignore
    (Camavel.Auth.authenticate auth ~client_ip:"127.0.1.9" ~email:user.email
       ~password:"old-passphrase-123");
  Alcotest.(check bool)
    "rehash preserves a concurrent reset" true
    ((Option.get (Accounts.find_by_id pool user.id)).password_hash
   = user.password_hash);
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      ~password_cost:Auth_harness.fast_password_cost env
  in

  (* Registered email *)
  let c1 = Client.make ~sw handler in
  ignore (Client.get_inertia c1 "/forgot-password");
  let r_known =
    Client.post_inertia c1 ~error_bag:"authForgot" "/forgot-password"
      (`Assoc [ ("email", `String "ada@example.com") ])
  in
  let r_known_after = Client.follow_redirect c1 ~as_inertia:true r_known in

  (* Unregistered email *)
  let c2 = Client.make ~sw handler in
  ignore (Client.get_inertia c2 "/forgot-password");
  let r_unknown =
    Client.post_inertia c2 ~error_bag:"authForgot" "/forgot-password"
      (`Assoc [ ("email", `String "nobody@example.com") ])
  in
  let r_unknown_after = Client.follow_redirect c2 ~as_inertia:true r_unknown in

  Alcotest.(check int) "identical 302 status" r_known.status r_unknown.status;
  Alcotest.(check int) "status is 302" 302 r_known.status;
  Alcotest.(check (option string))
    "identical Location header"
    (header_opt r_known.headers "Location")
    (header_opt r_unknown.headers "Location");
  let expected_flash =
    "If an account exists for that email address, we have sent a password \
     reset link."
  in
  Client.assert_inertia_flash ~key:"success" ~expected:expected_flash
    r_known_after;
  Client.assert_inertia_flash ~key:"success" ~expected:expected_flash
    r_unknown_after;

  (* The request queues mail for a worker instead of waiting for delivery. *)
  Alcotest.(check int)
    "no delivery during the request" 0
    (List.length (Camavel.Mail.Fake.sent fake_mail));
  Alcotest.(check int)
    "one mail job is queued" 1
    (Starter_test_support.Queued_mail.run env);

  (* Only registered email produced captured reset mail *)
  let sent = Camavel.Mail.Fake.sent fake_mail in
  Alcotest.(check int) "exactly 1 email captured" 1 (List.length sent);
  let _receipt, msg = List.hd sent in
  Alcotest.(check string)
    "recipient is registered user" "ada@example.com" (List.hd msg.to_).email;
  let tok =
    match Auth_harness.extract_reset_token_from_mail msg with
    | Ok t -> t
    | Error err -> Alcotest.fail err
  in
  Alcotest.(check int) "extracted token length = 43" 43 (String.length tok)

let run_persistent_throttling_429 _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  let t0 = 1_700_100_000.0 in
  Eio_mock.Clock.set_time mock_clock t0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let fake_mail = Camavel.Mail.Fake.make ~clock () in
  let env =
    make_env ~sw ~stdenv ~clock ~pool
      ~mail:(Camavel.Mail.Fake.service fake_mail)
  in
  ignore
    (seed_user ~env ~pool ~email:"ada@example.com"
       ~password:"correct-passphrase-123");
  let policy =
    {
      Camavel.Auth.Throttle.default_policy with
      login_per_account =
        { scope = "login:acct"; max_attempts = 3; window_s = 120 };
      login_per_ip = { scope = "login:ip"; max_attempts = 5; window_s = 60 };
    }
  in
  let make_app () =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      ~password_cost:Auth_harness.fast_password_cost ~throttle_policy:policy env
  in
  let c = Client.make ~sw (make_app ()) in
  ignore (Client.get_inertia c "/login");

  (* 3 bad login attempts allowed (302 invalid credentials), 4th returns 429 *)
  for _ = 1 to 3 do
    let r =
      Client.post_inertia c ~error_bag:"authLogin" "/login"
        (`Assoc
           [
             ("email", `String "ada@example.com");
             ("password", `String "wrong-passphrase-123");
             ("remember_me", `Bool false);
           ])
    in
    Client.assert_status 302 r
  done;

  (* Verify bucket_key in SQL is HMAC-keyed (does not contain raw IP or email) *)
  let keys = list_rate_bucket_keys pool in
  Alcotest.(check bool)
    "rate buckets persisted in SQL" true
    (List.length keys >= 2);
  List.iter
    (fun k ->
      Alcotest.(check bool)
        "bucket_key does not contain plaintext email" false
        (contains_sub ~haystack:k ~needle:"ada@example.com");
      Alcotest.(check bool)
        "bucket_key does not contain plaintext IP" false
        (contains_sub ~haystack:k ~needle:"127.0.0.1"))
    keys;

  (* Re-instantiate handler (simulating process restart): 4th attempt returns 429 *)
  let c_restarted = Client.make ~sw (make_app ()) in
  ignore (Client.get_inertia c_restarted "/login");
  let r_429 =
    Client.post_inertia c_restarted ~error_bag:"authLogin" "/login"
      (`Assoc
         [
           ("email", `String "ada@example.com");
           ("password", `String "wrong-passphrase-123");
           ("remember_me", `Bool false);
         ])
  in
  Client.assert_status 429 r_429;
  let retry_after =
    match header_opt r_429.headers "Retry-After" with
    | Some s -> int_of_string s
    | None -> Alcotest.fail "Missing Retry-After header on 429"
  in
  Alcotest.(check bool) "Retry-After is positive integer" true (retry_after >= 1);
  let page_429 = Client.assert_inertia_component "Auth/Login" r_429 in
  let prop_retry =
    Yojson.Safe.Util.(member "retry_after_seconds" page_429.props |> to_int)
  in
  Alcotest.(check int)
    "retry_after_seconds prop matches header" retry_after prop_retry;

  (* Advance mock clock past 120s window -> valid sign-in succeeds and clears account bucket *)
  Eio_mock.Clock.set_time mock_clock (t0 +. 121.0);
  let r_ok =
    Client.post_inertia c_restarted ~error_bag:"authLogin" "/login"
      (`Assoc
         [
           ("email", `String "ada@example.com");
           ("password", `String "correct-passphrase-123");
           ("remember_me", `Bool false);
         ])
  in
  Client.assert_status 302 r_ok;
  Client.assert_header "Location" "/posts" r_ok;

  (* Account bucket cleared on valid sign-in: fresh 3 failed attempts allowed before next 429 *)
  let c_after = Client.make ~sw (make_app ()) in
  ignore (Client.get_inertia c_after "/login");
  for _ = 1 to 3 do
    let r =
      Client.post_inertia c_after ~error_bag:"authLogin" "/login"
        (`Assoc
           [
             ("email", `String "ada@example.com");
             ("password", `String "wrong-again-123456");
             ("remember_me", `Bool false);
           ])
    in
    Client.assert_status 302 r
  done;
  let r_429_again =
    Client.post_inertia c_after ~error_bag:"authLogin" "/login"
      (`Assoc
         [
           ("email", `String "ada@example.com");
           ("password", `String "wrong-again-123456");
           ("remember_me", `Bool false);
         ])
  in
  Client.assert_status 429 r_429_again

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_auth_reset_and_throttle"
    [
      ( "Non_enumerating_forgot_password",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "identical response for registered and unregistered emails"
          run_non_enumerating_forgot_password );
      ( "Persistent_throttling_429",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "HMAC buckets, 429 Retry-After, clear on login, mock clock expiry"
          run_persistent_throttling_429 );
    ]
