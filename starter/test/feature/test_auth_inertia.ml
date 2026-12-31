(* MIT License. End-to-end Inertia v3 authentication feature tests on SQLite 3 and PostgreSQL 16. *)

module Http = Camavel_http
module Inertia = Camavel_inertia
module Client = Camavel_test.Test_client
module Auth_harness = Camavel_test.Auth_harness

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

let run_inertia_auth_flows _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  let t0 = 1_700_200_000.0 in
  Eio_mock.Clock.set_time mock_clock t0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let fake_mail = Camavel.Mail.Fake.make ~clock () in
  let env =
    make_env ~sw ~stdenv ~clock ~pool
      ~mail:(Camavel.Mail.Fake.service fake_mail)
  in
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      ~password_cost:Auth_harness.fast_password_cost env
  in
  let client = Client.make ~sw handler in

  (* 1. Unauthenticated GET /posts/create saves intended_url and redirects to /login *)
  let r_guard = Client.get client "/posts/create" in
  Client.assert_status 302 r_guard;
  Client.assert_header "Location" "/login" r_guard;
  let r_login_page = Client.follow_redirect client ~as_inertia:true r_guard in
  let login_page = Client.assert_inertia_component "Auth/Login" r_login_page in
  Alcotest.(check string)
    "intended_path prop hydrated" "/posts/create"
    Yojson.Safe.Util.(member "intended_path" login_page.props |> to_string);
  let ck_before_reg = Option.get (Client.cookie client "camavel_session") in

  (* 2. GET /register + invalid register -> authRegister error bag *)
  let r_reg_get = Client.get_inertia client "/register" in
  Client.assert_status 200 r_reg_get;
  ignore (Client.assert_inertia_component "Auth/Register" r_reg_get);

  let r_reg_bad =
    Client.post_inertia client ~error_bag:"authRegister" "/register"
      (`Assoc
         [
           ("email", `String "not-an-email");
           ("password", `String "short");
           ("password_confirmation", `String "mismatch");
         ])
  in
  Client.assert_status 302 r_reg_bad;
  let r_reg_bad_page =
    Client.follow_redirect client ~as_inertia:true r_reg_bad
  in
  Client.assert_inertia_error ~bag:"authRegister" ~field:"email"
    ~substring:"valid email" r_reg_bad_page;
  Client.assert_inertia_error ~bag:"authRegister" ~field:"password"
    ~substring:"12" r_reg_bad_page;
  Client.assert_inertia_error ~bag:"authRegister" ~field:"password_confirmation"
    ~substring:"match" r_reg_bad_page;

  (* 3. Valid POST /register creates account, rotates session cookie, honors intended_url *)
  let r_reg_ok =
    Client.post_inertia client ~error_bag:"authRegister" "/register"
      (`Assoc
         [
           ("email", `String "Ada@Example.COM");
           ("password", `String "strong-passphrase-123");
           ("password_confirmation", `String "strong-passphrase-123");
         ])
  in
  Client.assert_status 302 r_reg_ok;
  Client.assert_header "Location" "/posts/create" r_reg_ok;
  let ck_after_reg = Option.get (Client.cookie client "camavel_session") in
  Alcotest.(check bool)
    "register rotated session cookie" true
    (not (String.equal ck_before_reg ck_after_reg));

  let r_create = Client.follow_redirect client ~as_inertia:true r_reg_ok in
  Client.assert_status 200 r_create;
  let create_page = Client.assert_inertia_component "Posts/Create" r_create in
  Client.assert_inertia_flash ~key:"success" ~expected:"Account created."
    r_create;
  Alcotest.(check string)
    "shared auth.user.email hydrated" "ada@example.com"
    Yojson.Safe.Util.(
      member "auth" create_page.props
      |> member "user" |> member "email" |> to_string);

  (* 4. POST /logout invalidates session and blocks subsequent /posts *)
  let r_logout = Client.post_inertia client "/logout" (`Assoc []) in
  Client.assert_status 302 r_logout;
  Client.assert_header "Location" "/login" r_logout;
  Alcotest.(check (option string))
    "logout cleared session cookie" None
    (Client.cookie client "camavel_session");
  let r_after_logout = Client.get client "/posts" in
  Client.assert_status 302 r_after_logout;
  Client.assert_header "Location" "/login" r_after_logout;

  (* 5. Open-redirect sanitization on POST /login blocks external URLs *)
  let r_open_redir =
    Client.post_inertia client ~error_bag:"authLogin" "/login"
      (`Assoc
         [
           ("email", `String "ada@example.com");
           ("password", `String "strong-passphrase-123");
           ("remember_me", `Bool true);
           ("intended", `String "https://evil.example/steal");
         ])
  in
  Client.assert_status 302 r_open_redir;
  Client.assert_header "Location" "/posts" r_open_redir;

  (* Protocol-relative //evil.example also blocked *)
  ignore (Client.post_inertia client "/logout" (`Assoc []));
  ignore (Client.get_inertia client "/login");
  let r_proto_rel =
    Client.post_inertia client ~error_bag:"authLogin" "/login"
      (`Assoc
         [
           ("email", `String "ada@example.com");
           ("password", `String "strong-passphrase-123");
           ("remember_me", `Bool false);
           ("intended", `String "//evil.example/steal");
         ])
  in
  Client.assert_status 302 r_proto_rel;
  Client.assert_header "Location" "/posts" r_proto_rel;

  (* 6. Legacy-cost hash transparently upgraded on sign-in *)
  let upgraded_cost =
    { Auth_harness.fast_password_cost with m_cost_kib = 2048; t_cost = 2 }
  in
  let upgraded_handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      ~password_cost:upgraded_cost env
  in
  let c_upg = Client.make ~sw upgraded_handler in
  ignore (Client.get_inertia c_upg "/login");
  let r_upg_login =
    Client.post_inertia c_upg ~error_bag:"authLogin" "/login"
      (`Assoc
         [
           ("email", `String "ada@example.com");
           ("password", `String "strong-passphrase-123");
           ("remember_me", `Bool false);
         ])
  in
  Client.assert_status 302 r_upg_login;
  let stored_user =
    Option.get
      (Starter_app.Models.Accounts.find_by_email pool "ada@example.com")
  in
  Alcotest.(check bool)
    "password_hash upgraded in SQL to m=2048,t=2,p=1" true
    (String.starts_with ~prefix:"$argon2id$v=19$m=2048,t=2,p=1$"
       stored_user.password_hash);

  (* 7. End-to-end forgot-password -> mail capture -> reset-password *)
  let c_reset = Client.make ~sw handler in
  ignore (Client.get_inertia c_reset "/forgot-password");
  let r_fp =
    Client.post_inertia c_reset ~error_bag:"authForgot" "/forgot-password"
      (`Assoc [ ("email", `String "ada@example.com") ])
  in
  Client.assert_status 302 r_fp;
  Alcotest.(check bool)
    "reset mail waits for a worker" true
    (Starter_test_support.Queued_mail.run env > 0);
  let _rcpt, mail_msg =
    List.find
      (fun (_, (msg : Camavel.Mail.message)) ->
        String.ends_with ~suffix:"Reset your password" msg.subject)
      (Camavel.Mail.Fake.sent fake_mail)
  in
  let raw_token =
    Result.get_ok (Auth_harness.extract_reset_token_from_mail mail_msg)
  in
  let r_rp_get =
    Client.get_inertia c_reset
      ("/reset-password?token=" ^ raw_token ^ "&email=ada@example.com")
  in
  let rp_page = Client.assert_inertia_component "Auth/ResetPassword" r_rp_get in
  Alcotest.(check string)
    "initial_token hydrated" raw_token
    Yojson.Safe.Util.(member "initial_token" rp_page.props |> to_string);
  let r_rp_post =
    Client.post_inertia c_reset ~error_bag:"authReset" "/reset-password"
      (`Assoc
         [
           ("token", `String raw_token);
           ("password", `String "brand-new-passphrase-999");
           ("password_confirmation", `String "brand-new-passphrase-999");
         ])
  in
  Client.assert_status 302 r_rp_post;
  Client.assert_header "Location" "/login" r_rp_post;
  let r_after_rp = Client.follow_redirect c_reset ~as_inertia:true r_rp_post in
  Client.assert_inertia_flash ~key:"success"
    ~expected:"Your password has been reset. Please sign in." r_after_rp;

  (* Pre-reset authenticated client c_upg was revoked *)
  let r_revoked = Client.get c_upg "/posts" in
  Client.assert_status 302 r_revoked;
  Client.assert_header "Location" "/login" r_revoked;

  (* Auth_harness.acting_as helper seeds authenticated Test_client.t *)
  let c_acting =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock
         {
           Http.Session.Principal.user_id = stored_user.id;
           email = stored_user.email;
           email_verified_at = stored_user.email_verified_at;
         }
  in
  let r_acting = Client.get_inertia c_acting "/posts" in
  Client.assert_status 200 r_acting;
  let acting_page = Client.assert_inertia_component "Posts/Index" r_acting in
  Alcotest.(check string)
    "acting_as hydrated auth.user.email" "ada@example.com"
    Yojson.Safe.Util.(
      member "auth" acting_page.props
      |> member "user" |> member "email" |> to_string)

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_auth_inertia"
    [
      ( "Inertia_auth_flows",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "register, login, logout, intended_url sanitization, hash upgrade, \
           reset, acting_as"
          run_inertia_auth_flows );
    ]
