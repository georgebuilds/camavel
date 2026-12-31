(* MIT License. Feature tests for starter /html/* HTMX 2 auth companions and /api/* 401 JSON. *)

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

let header_opt headers name =
  let target = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.equal (String.lowercase_ascii k) target then Some v else None)
    headers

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

let run_htmx_and_api _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_300_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let fake_mail = Camavel.Mail.Fake.make ~clock () in
  let env =
    make_env ~sw ~stdenv ~clock ~pool
      ~mail:(Camavel.Mail.Fake.service fake_mail)
  in
  let policy =
    {
      Camavel.Auth.Throttle.default_policy with
      login_per_account =
        { scope = "login:acct"; max_attempts = 2; window_s = 120 };
    }
  in
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      ~password_cost:Auth_harness.fast_password_cost ~throttle_policy:policy env
  in
  let client = Client.make ~sw handler in

  (* 1. Unauthenticated /api/* returns HTTP 401 JSON *)
  let r_api_401 =
    Client.get client "/api/posts/01950000-0000-7000-8000-000000000001"
  in
  Client.assert_status 401 r_api_401;
  Alcotest.(check string)
    "API 401 JSON error" "unauthenticated"
    Yojson.Safe.Util.(
      Yojson.Safe.from_string r_api_401.body |> member "error" |> to_string);

  (* 2. GET /html/register -> full HTML page; invalid HTMX POST -> 422 #auth-form-panel fragment *)
  let r_reg_page = Client.get client "/html/register" in
  Client.assert_status 200 r_reg_page;
  Client.assert_html_contains "<!DOCTYPE html>" r_reg_page;
  Client.assert_html_contains "id=\"auth-form-panel\"" r_reg_page;

  let r_reg_422 =
    Client.post_htmx_form client ~target:"auth-form-panel" "/html/register"
      [
        ("email", "bad");
        ("password", "short");
        ("password_confirmation", "other");
      ]
  in
  Client.assert_status 422 r_reg_422;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_reg_422;
  Client.assert_html_contains "id=\"auth-form-panel\"" r_reg_422;
  Client.assert_html_contains "data-state=\"invalid\"" r_reg_422;

  (* 3. Valid HTMX POST /html/register -> 200 with HX-Redirect: /html/posts *)
  let r_reg_ok =
    Client.post_htmx_form client ~target:"auth-form-panel" "/html/register"
      [
        ("email", "grace@example.com");
        ("password", "htmx-passphrase-123");
        ("password_confirmation", "htmx-passphrase-123");
      ]
  in
  Client.assert_status 200 r_reg_ok;
  Client.assert_header "HX-Redirect" "/html/posts" r_reg_ok;

  (* 4. HTMX POST /html/logout -> 200 with HX-Redirect: /html/login *)
  let r_logout = Client.post_htmx_form client "/html/logout" [] in
  Client.assert_status 200 r_logout;
  Client.assert_header "HX-Redirect" "/html/login" r_logout;

  (* 5. HTMX POST /html/login: 422 on bad credentials, 429 + Retry-After when throttled *)
  ignore (Client.get client "/html/login");
  let r_login_422_1 =
    Client.post_htmx_form client ~target:"auth-form-panel" "/html/login"
      [ ("email", "grace@example.com"); ("password", "wrong-password-1") ]
  in
  Client.assert_status 422 r_login_422_1;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_login_422_1;
  Client.assert_html_contains "id=\"auth-form-panel\"" r_login_422_1;

  let r_login_422_2 =
    Client.post_htmx_form client ~target:"auth-form-panel" "/html/login"
      [ ("email", "grace@example.com"); ("password", "wrong-password-2") ]
  in
  Client.assert_status 422 r_login_422_2;

  let r_login_429 =
    Client.post_htmx_form client ~target:"auth-form-panel" "/html/login"
      [ ("email", "grace@example.com"); ("password", "wrong-password-3") ]
  in
  Client.assert_status 429 r_login_429;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_login_429;
  Client.assert_html_contains "id=\"auth-form-panel\"" r_login_429;
  Client.assert_html_contains "data-state=\"throttled\"" r_login_429;
  let ra =
    match header_opt r_login_429.headers "Retry-After" with
    | Some s -> int_of_string s
    | None -> Alcotest.fail "Missing Retry-After on HTMX 429"
  in
  Alcotest.(check bool) "HTMX Retry-After >= 1" true (ra >= 1);

  (* Advance clock past throttle window and sign in via HTMX -> HX-Redirect: /html/posts *)
  Eio_mock.Clock.set_time mock_clock 1_700_300_200.0;
  let r_login_ok =
    Client.post_htmx_form client ~target:"auth-form-panel" "/html/login"
      [ ("email", "grace@example.com"); ("password", "htmx-passphrase-123") ]
  in
  Client.assert_status 200 r_login_ok;
  Client.assert_header "HX-Redirect" "/html/posts" r_login_ok;

  (* 6. HTMX /html/forgot-password and /html/reset-password *)
  ignore (Client.get client "/html/forgot-password");
  let r_fp =
    Client.post_htmx_form client ~target:"auth-form-panel"
      "/html/forgot-password"
      [ ("email", "grace@example.com") ]
  in
  Client.assert_status 200 r_fp;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_fp;
  Client.assert_html_contains "id=\"auth-form-panel\"" r_fp;
  Client.assert_html_contains "password reset link" r_fp;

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

  ignore (Client.get client ("/html/reset-password?token=" ^ raw_token));
  let r_rp_bad =
    Client.post_htmx_form client ~target:"auth-form-panel"
      "/html/reset-password"
      [
        ("token", "invalid-token");
        ("password", "new-htmx-passphrase-456");
        ("password_confirmation", "new-htmx-passphrase-456");
      ]
  in
  Client.assert_status 422 r_rp_bad;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_rp_bad;
  Client.assert_html_contains "id=\"auth-form-panel\"" r_rp_bad;

  let r_rp_ok =
    Client.post_htmx_form client ~target:"auth-form-panel"
      "/html/reset-password"
      [
        ("token", raw_token);
        ("password", "new-htmx-passphrase-456");
        ("password_confirmation", "new-htmx-passphrase-456");
      ]
  in
  Client.assert_status 200 r_rp_ok;
  Client.assert_header "HX-Redirect" "/html/login" r_rp_ok

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_auth_htmx_and_api"
    [
      ( "Htmx_auth_and_api_401",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "HTMX 422/429 #auth-form-panel swaps, HX-Redirect, and API 401 JSON"
          run_htmx_and_api );
    ]
