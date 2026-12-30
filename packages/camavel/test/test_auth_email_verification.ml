module Auth = Camavel.Auth
module Email_verification = Auth.Email_verification
module Http = Camavel_http
module Session = Http.Session
module Store = Http.Session_store
module Db = Camavel_db
module User_id = Camavel_shared.Id.User_id

let migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../../starter/database/migrations";
      "../../starter/database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some dir -> dir
  | None -> failwith "Could not locate starter/database/migrations"

let insert_user pool ~user_id ~email =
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
  Db.Query.On_pool.exec ~name:"test_email_verification.insert_user" pool req
    (user_id, email, "unused-password-hash")

let fetch_verified_at pool ~user_id =
  let req =
    match Db.Pool.dialect pool with
    | Db.Dialect.Postgres ->
        Caqti_request.Infix.(
          (Caqti_type.string ->? Caqti_type.(option string))
          @@ "SELECT to_char(email_verified_at AT TIME ZONE 'UTC', \
              'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"') FROM users WHERE id = \
              ?::text::uuid")
    | Db.Dialect.Sqlite ->
        Caqti_request.Infix.(
          (Caqti_type.string ->? Caqti_type.(option string))
          @@ "SELECT email_verified_at FROM users WHERE id = ?")
  in
  match
    Db.Query.On_pool.find_opt ~name:"test_email_verification.fetch" pool req
      user_id
  with
  | Some verified_at -> verified_at
  | None -> Alcotest.fail "expected user row"

let principal user_id email : Session.Principal.t =
  {
    user_id = Result.get_ok (User_id.of_string user_id);
    email;
    email_verified_at = None;
  }

let check_verify_error label expected = function
  | Ok _ -> Alcotest.fail (label ^ ": expected verification error")
  | Error actual ->
      Alcotest.(check string)
        label expected
        (Email_verification.verify_error_to_string actual)

let run_email_verification_lifecycle _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  let t0 = 1_700_000_000.0 in
  Eio_mock.Clock.set_time mock_clock t0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let cfg =
    Camavel.Config.make_test ~app_url:"https://app.example.test/"
      ~session_driver:Store.Database ()
  in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:2 stdenv#domain_mgr
  in
  let sessions = Store.database ~pool () in
  let env =
    Camavel.Env.make ~config:cfg ~clock ~fs:stdenv#fs
      ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
      ~executor_pool ~db:pool ~sessions ()
  in
  let uid = "01950000-0000-7000-8000-000000000701" in
  let other_uid = "01950000-0000-7000-8000-000000000702" in
  let missing_uid = "01950000-0000-7000-8000-000000000703" in
  insert_user pool ~user_id:uid ~email:"ada@example.com";
  insert_user pool ~user_id:other_uid ~email:"other@example.com";
  let user = principal uid "ada@example.com" in
  let other_user = principal other_uid "other@example.com" in
  let verification = Email_verification.create ~env () in

  (* Construction rejects invalid TTLs, throttle rules, and signed origins. *)
  (match Email_verification.create ~env ~ttl_s:0 () with
  | _ -> Alcotest.fail "zero TTL should raise"
  | exception Invalid_argument _ -> ());
  let invalid_policy : Email_verification.throttle_policy =
    {
      Email_verification.default_throttle_policy with
      per_account =
        { Auth.Throttle.scope = "invalid"; max_attempts = 0; window_s = 60 };
    }
  in
  (match Email_verification.create ~env ~throttle_policy:invalid_policy () with
  | _ -> Alcotest.fail "zero throttle attempts should raise"
  | exception Invalid_argument _ -> ());
  (match
     Email_verification.create ~env ~base_url:"https://example.test/app" ()
   with
  | _ -> Alcotest.fail "base URL path should raise"
  | exception Invalid_argument _ -> ());

  (* Initial issue is unthrottled and binds user ID, email, method, and expiry. *)
  let issued =
    Option.get (Email_verification.issue verification ~principal:user)
  in
  Alcotest.(check bool)
    "absolute verification URL" true
    (String.starts_with ~prefix:"https://app.example.test/email/verify?"
       issued.url);
  let issued_uri = Uri.of_string issued.url in
  Alcotest.(check (option string))
    "signed user ID" (Some uid)
    (Uri.get_query_param issued_uri "user");
  Alcotest.(check (option string))
    "signed current email" (Some "ada@example.com")
    (Uri.get_query_param issued_uri "email");
  Alcotest.(check (option string))
    "one-hour expiry" (Some "1700003600")
    (Uri.get_query_param issued_uri "expires");
  Alcotest.(check int)
    "issued expires_at matches signed epoch" 1_700_003_600
    (int_of_float (Ptime.to_float_s issued.expires_at));
  Alcotest.(check bool)
    "already verified issue is a no-op" true
    (Option.is_none
       (Email_verification.issue verification
          ~principal:{ user with email_verified_at = Some "already" }));

  let direct_req = Http.Request.make_test Http.Method.GET issued.url in
  let anonymous = sessions.load_or_create ~clock ~cookie_value:None in
  check_verify_error "anonymous verification rejected"
    "Authentication is required to verify an email address."
    (Email_verification.verify verification ~session:anonymous direct_req);
  let user_session = sessions.load_or_create ~clock ~cookie_value:None in
  Session.set_principal user_session (Some user);
  let change_email old_email email =
    let req =
      Caqti_request.Infix.(
        (Caqti_type.(t2 string string) ->. Caqti_type.unit)
        @@ "UPDATE users SET email = ? WHERE email = ?")
    in
    Camavel_db.Query.On_pool.exec pool req (email, old_email)
  in
  change_email "ada@example.com" "changed@example.com";
  Alcotest.(check bool)
    "old link cannot verify changed address" true
    (Result.is_error
       (Email_verification.verify verification ~session:user_session direct_req));
  change_email "changed@example.com" "ada@example.com";
  let wrong_path_req =
    Uri.with_path issued_uri "/not-email-verification"
    |> Uri.to_string
    |> Http.Request.make_test Http.Method.GET
  in
  check_verify_error "verification flow is bound to its configured path"
    "Email verification link is invalid or expired."
    (Email_verification.verify verification ~session:user_session wrong_path_req);
  let other_session = sessions.load_or_create ~clock ~cookie_value:None in
  Session.set_principal other_session (Some other_user);
  check_verify_error "signed account does not match session"
    "Email verification link belongs to a different account or email address."
    (Email_verification.verify verification ~session:other_session direct_req);
  Alcotest.(check (option string))
    "mismatched account remains unverified" None
    (fetch_verified_at pool ~user_id:other_uid);

  (* In-process WAI flow: middleware hydrates the session, verification updates
     users and refreshes the same principal before the response is persisted. *)
  let app =
    Store.Middleware.wrap ~store:sessions ~clock ~secure_cookies:false
      (fun req ->
        let session = Store.Middleware.require_session req in
        match Email_verification.verify verification ~session req with
        | Ok refreshed -> (
            match Session.Verified_principal.of_principal refreshed with
            | Some verified ->
                Http.Response.text Http.Status.ok
                  (Session.Verified_principal.verified_at verified)
            | None ->
                Http.Response.text Http.Status.forbidden "still unverified")
        | Error `Unauthenticated ->
            Http.Response.text Http.Status.unauthorized "unauthenticated"
        | Error _ -> Http.Response.text Http.Status.forbidden "invalid")
  in
  let client =
    Camavel_test.Test_client.make ~sw ~base_origin:"https://app.example.test"
      app
  in
  ignore
    (Camavel_test.Auth_harness.acting_as ~store:sessions ~clock user client);
  let first = Camavel_test.Test_client.get client issued.url in
  Camavel_test.Test_client.assert_status 200 first;
  let first_timestamp = first.body in
  Alcotest.(check (option string))
    "database stores first verification timestamp" (Some first_timestamp)
    (fetch_verified_at pool ~user_id:uid);
  Alcotest.(check bool)
    "timestamp uses request clock" true
    (String.starts_with ~prefix:"2023-11-14T22:13:20" first_timestamp);
  let session_cookie =
    Option.get
      (Camavel_test.Test_client.cookie client sessions.Session.Store.cookie_name)
  in
  let reloaded =
    sessions.load_or_create ~clock ~cookie_value:(Some session_cookie)
  in
  Alcotest.(check (option string))
    "persisted session principal is verified" (Some first_timestamp)
    (Option.bind (Session.principal reloaded) (fun p -> p.email_verified_at));

  (* Valid replay is idempotent and retains the original timestamp. *)
  Eio_mock.Clock.set_time mock_clock (t0 +. 60.0);
  let replay = Camavel_test.Test_client.get client issued.url in
  Camavel_test.Test_client.assert_status 200 replay;
  Alcotest.(check string)
    "replay preserves original timestamp" first_timestamp replay.body;
  Alcotest.(check (option string))
    "database replay preserves original timestamp" (Some first_timestamp)
    (fetch_verified_at pool ~user_id:uid);

  (* Tampering and expiry are rejected by the same WAI handler. *)
  let tampered =
    Uri.add_query_param' issued_uri ("admin", "true") |> Uri.to_string
  in
  Camavel_test.Test_client.assert_status 403
    (Camavel_test.Test_client.get client tampered);
  Eio_mock.Clock.set_time mock_clock (t0 +. 3_600.0);
  Camavel_test.Test_client.assert_status 403
    (Camavel_test.Test_client.get client issued.url);
  let verified_session =
    sessions.load_or_create ~clock ~cookie_value:(Some session_cookie)
  in
  Alcotest.(check bool)
    "verified resend is an unthrottled no-op" true
    (match
       Email_verification.resend verification ~session:verified_session
         ~client_ip:"127.0.0.1"
     with
    | Ok None -> true
    | _ -> false);

  (* User-triggered resend uses persistent per-IP and per-account buckets. *)
  let short_policy : Email_verification.throttle_policy =
    {
      per_ip =
        { scope = "email_verify_test:ip"; max_attempts = 2; window_s = 60 };
      per_account =
        { scope = "email_verify_test:acct"; max_attempts = 2; window_s = 60 };
    }
  in
  let throttled =
    Email_verification.create ~env ~throttle_policy:short_policy ()
  in
  for _ = 1 to 2 do
    match
      Email_verification.resend throttled ~session:other_session
        ~client_ip:"203.0.113.10"
    with
    | Ok (Some resent) ->
        Alcotest.(check bool)
          "resend returns a signed URL" true
          (String.contains resent.url '?')
    | _ -> Alcotest.fail "expected successful resend"
  done;
  (match
     Email_verification.resend throttled ~session:other_session
       ~client_ip:"203.0.113.10"
   with
  | Error (`Rate_limited limited) ->
      Alcotest.(check bool)
        "rate limit has positive Retry-After" true
        (limited.Auth.Throttle.retry_after_s > 0)
  | _ -> Alcotest.fail "third resend should be rate limited");
  Eio_mock.Clock.set_time mock_clock (t0 +. 3_661.0);
  Alcotest.(check bool)
    "resend succeeds after fixed window" true
    (match
       Email_verification.resend throttled ~session:other_session
         ~client_ip:"203.0.113.10"
     with
    | Ok (Some _) -> true
    | _ -> false);

  (* Missing users are reported without changing any session principal. *)
  let missing_result =
    Db.Tx.transaction pool (fun tx ->
        Email_verification.mark_email_verified_tx tx
          ~now:(Option.get (Ptime.of_float_s t0))
          ~user_id:(Result.get_ok (User_id.of_string missing_uid)))
  in
  Alcotest.(check bool)
    "idempotent update reports missing account" true
    (match missing_result with
    | Error `Account_not_found -> true
    | Ok _ -> false)

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_auth_email_verification"
    [
      ( "Email_verification",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "signed link, WAI principal refresh, replay, expiry, and throttled \
           resend"
          run_email_verification_lifecycle );
    ]
