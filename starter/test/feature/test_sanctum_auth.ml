(* MIT License. Feature tests for camavel_sanctum bearer authentication, cookie
   isolation, CSRF bypass, ability enforcement, and starter wiring. *)

module Http = Camavel_http
module Client = Camavel_test.Test_client
module Auth_harness = Camavel_test.Auth_harness
module Sanctum = Camavel_sanctum
module Testing = Camavel_sanctum_testing
module Ids = Starter_shared.Ids

let migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../database/migrations";
      "../database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some dir -> dir
  | None -> failwith "Could not locate starter/database/migrations"

let read_file path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let test_migration_copy_matches_package () =
  let dir = migrations_dir () in
  Alcotest.(check string)
    "starter 0009 PostgreSQL migration matches the package SQL"
    Sanctum.Store.Migration.postgres_sql
    (read_file (Filename.concat dir "0009_create_personal_access_tokens.sql"));
  Alcotest.(check string)
    "starter 0009 SQLite migration matches the package SQL"
    Sanctum.Store.Migration.sqlite_sql
    (read_file
       (Filename.concat dir "0009_create_personal_access_tokens.sqlite.sql"))

let count_jobs pool =
  let req =
    Caqti_request.Infix.(
      (Caqti_type.unit ->! Caqti_type.int64) @@ "SELECT COUNT(*) FROM jobs")
  in
  Camavel_db.Query.On_pool.find ~name:"test.count_jobs" pool req ()

let make_env ~sw ~stdenv ~clock ~pool () =
  let cfg =
    Camavel.Config.make_test ~asset_version:"test-v1"
      ~session_driver:Http.Session_store.Database ()
  in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 stdenv#domain_mgr
  in
  let sessions = Http.Session_store.database ~pool () in
  Camavel.Env.make ~config:cfg ~clock ~fs:stdenv#fs
    ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
    ~executor_pool ~db:pool ~sessions ()

let make_handler env =
  Starter_app.Application.make_handler
    ~inertia_assets:(Camavel_inertia.Vite.test_stub ~asset_version:"test-v1" ())
    ~password_cost:Auth_harness.fast_password_cost env

let header_opt headers name =
  let target = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.equal (String.lowercase_ascii k) target then Some v else None)
    headers

let contains_substring ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec loop i =
    if nlen = 0 then true
    else if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  loop 0

let set_cookie_headers (resp : Client.test_response) =
  List.filter_map
    (fun (name, value) ->
      if String.equal (String.lowercase_ascii name) "set-cookie" then Some value
      else None)
    resp.headers

let body_json (resp : Client.test_response) = Yojson.Safe.from_string resp.body

let json_string json key =
  Yojson.Safe.Util.member key json |> Yojson.Safe.Util.to_string

let exec_sql pool sql =
  Camavel_db.Pool.with_connection pool (fun conn ->
      match Camavel_db.Pool.Internal.exec_oneshot conn sql with
      | Ok () -> ()
      | Error err ->
          Alcotest.failf "SQL failed: %s (%s)" sql (Caqti_error.show err))

let list_sessions pool =
  let req =
    match Camavel_db.Pool.dialect pool with
    | Camavel_db.Dialect.Postgres ->
        Caqti_request.Infix.(
          (Caqti_type.unit ->* Caqti_type.(t3 string string string))
          @@ "SELECT id, payload::text, last_active_at::text FROM sessions")
    | Camavel_db.Dialect.Sqlite ->
        Caqti_request.Infix.(
          (Caqti_type.unit ->* Caqti_type.(t3 string string string))
          @@ "SELECT id, payload, CAST(last_active_at AS TEXT) FROM sessions")
  in
  Camavel_db.Query.On_pool.collect_list ~name:"test.sanctum.list_sessions" pool
    req ()

let ptime_of_float value =
  match Ptime.of_float_s value with Some value -> value | None -> assert false

let add_days value days =
  match Ptime.add_span value (Ptime.Span.of_int_s (days * 86_400)) with
  | Some value -> value
  | None -> assert false

let issue ~clock ~pool ~user_id ?abilities ?created_at ?expires_at () =
  Testing.issue ~clock ~pool ~user_id ?abilities ?created_at ?expires_at ()

let bearer issued = [ Testing.authorization_header issued ]

let run_authentication_matrix _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  let now_s = 1_700_100_000.0 in
  Eio_mock.Clock.set_time mock_clock now_s;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let env = make_env ~sw ~stdenv ~clock ~pool () in
  Starter_test_support.Factories.reset_sequences ();
  let handler = make_handler env in
  let user =
    Starter_test_support.Factories.User_factory.create ~verified:true
      ~email:"sanctum-reader@example.test" pool
  in
  let post =
    Starter_test_support.Factories.Post_factory.create ~author_id:user.id
      ~slug:"sanctum-visible" ~title:"Sanctum visible post" ~status:`Draft
      ~body:"Visible only to its owner." pool
  in
  let post_path = "/api/posts/" ^ Ids.Post_id.to_string post.id in
  let issued = issue ~clock ~pool ~user_id:user.id () in
  let client = Client.make ~sw handler in

  (* Cookie request without a token still behaves as today. *)
  let anonymous = Client.get client "/api/posts" in
  Client.assert_status 401 anonymous;
  Alcotest.(check string)
    "anonymous API answer" "unauthenticated"
    (json_string (body_json anonymous) "error");

  (* A live token authenticates as its owner over a real handler. *)
  let with_token = Client.get client ~headers:(bearer issued) "/api/posts" in
  Client.assert_status 200 with_token;
  let module Store = Sanctum.Store in
  let events kind =
    Store.list_events_for_token pool ~token_id:issued.token.id ~limit:10
    |> List.filter (fun (ev : Store.event) -> ev.event = kind)
    |> List.length
  in
  Client.assert_status 200
    (Client.get client ~headers:(bearer issued) "/api/posts");
  Alcotest.(check int) "single first use" 1 (events Store.First_used);
  Alcotest.(check bool)
    "last used recorded" true
    (Option.is_some
       (Option.get (Store.find_by_lookup_id pool issued.token.lookup_id))
         .last_used_at);
  Alcotest.(check int)
    "no Set-Cookie on a bearer response" 0
    (List.length (set_cookie_headers with_token));
  Alcotest.(check bool)
    "owner's draft is visible" true
    (contains_substring ~haystack:with_token.body ~needle:"Sanctum visible post");

  (* Missing, malformed, unknown, wrong-secret, expired, and revoked tokens all
     answer the same 401 with an RFC 6750 challenge. *)
  let assert_invalid label response =
    Client.assert_status 401 response;
    let header =
      Option.value (header_opt response.headers "WWW-Authenticate") ~default:""
    in
    Alcotest.(check bool)
      (label ^ " names invalid_token")
      true
      (String.length header > 0
      && contains_substring ~haystack:header ~needle:"invalid_token");
    Alcotest.(check string)
      (label ^ " body error") "invalid_token"
      (json_string (body_json response) "error")
  in
  let malformed =
    Client.get client
      ~headers:[ ("Authorization", "Bearer not-a-token") ]
      "/api/posts"
  in
  assert_invalid "malformed" malformed;
  let repeated =
    Client.get client
      ~headers:
        [
          ("Authorization", "Bearer " ^ issued.plain);
          ("Authorization", "Bearer " ^ issued.plain);
        ]
      "/api/posts"
  in
  assert_invalid "repeated header" repeated;
  let unknown_token = Sanctum.Token.generate () in
  let unknown =
    Client.get client
      ~headers:
        [
          ( "Authorization",
            "Bearer "
            ^ Sanctum.Token.Plain.reveal (Sanctum.Token.plain unknown_token) );
        ]
      "/api/posts"
  in
  assert_invalid "unknown handle" unknown;
  let wrong_hash = Sanctum.Token.hash (Sanctum.Token.generate ()) in
  exec_sql pool
    (Printf.sprintf
       "UPDATE personal_access_tokens SET token_hash = '%s' WHERE lookup_id = \
        '%s'"
       wrong_hash issued.token.lookup_id);
  let wrong_secret = Client.get client ~headers:(bearer issued) "/api/posts" in
  assert_invalid "wrong secret" wrong_secret;
  Alcotest.(check int)
    "wrong secret event" 1
    (events Store.Refused_wrong_secret);
  (* Restore the hash so the rest of the test can use the token. *)
  exec_sql pool
    (Printf.sprintf
       "UPDATE personal_access_tokens SET token_hash = '%s' WHERE lookup_id = \
        '%s'"
       issued.token.token_hash issued.token.lookup_id);

  let expired =
    issue ~clock ~pool ~user_id:user.id
      ~created_at:(add_days (ptime_of_float now_s) (-10))
      ~expires_at:(add_days (ptime_of_float now_s) (-1))
      ()
  in
  let expired_response =
    Client.get client ~headers:(bearer expired) "/api/posts"
  in
  assert_invalid "expired" expired_response;
  let revoked = issue ~clock ~pool ~user_id:user.id () in
  (match
     Camavel_db.Tx.transaction pool (fun tx ->
         Ok
           (Sanctum.Store.revoke tx ~now:(ptime_of_float now_s)
              ~id:revoked.token.id ~reason:Sanctum.Store.Operator))
   with
  | Ok true -> ()
  | Ok false -> Alcotest.fail "revoke did not update the row"
  | Error () -> Alcotest.fail "revoke transaction failed");
  let revoked_response =
    Client.get client ~headers:(bearer revoked) "/api/posts"
  in
  assert_invalid "revoked" revoked_response;

  let same_body =
    malformed.body = unknown.body
    && malformed.body = wrong_secret.body
    && malformed.body = expired_response.body
    && malformed.body = revoked_response.body
  in
  Alcotest.(check bool)
    "every invalid-token cause has the same body" true same_body;

  (* Ability enforcement: read token on a write route, write token on a read. *)
  let read_only = issue ~clock ~pool ~user_id:user.id () in
  let forbidden =
    Client.request client ~headers:(bearer read_only) ~with_csrf:false
      Camavel_shared.Route.Method.PATCH post_path ~body:"{}"
  in
  Client.assert_status 403 forbidden;
  Alcotest.(check bool)
    "refused ability recorded" true
    (Store.list_events_for_token pool ~token_id:read_only.token.id ~limit:10
    |> List.exists (fun (ev : Store.event) -> ev.event = Store.Refused_ability)
    );
  Alcotest.(check string)
    "ability refusal error" "insufficient_scope"
    (json_string (body_json forbidden) "error");
  let challenge =
    Option.value (header_opt forbidden.headers "WWW-Authenticate") ~default:""
  in
  Alcotest.(check bool)
    "ability refusal names scope" true
    (String.length challenge > 0
    && contains_substring ~haystack:challenge ~needle:"insufficient_scope"
    && contains_substring ~haystack:challenge ~needle:"posts:write");

  (* A session passes every ability check. *)
  let principal : Http.Session.Principal.t =
    {
      user_id = user.id;
      email = user.email;
      email_verified_at = user.email_verified_at;
    }
  in
  let cookie_client =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock principal
  in
  Client.assert_status 200 (Client.get cookie_client "/api/posts");

  (* An unverified owner cannot reach a verified token route. *)
  let unverified_user =
    Starter_test_support.Factories.User_factory.create ~verified:false
      ~email:"sanctum-unverified@example.test" pool
  in
  let unverified_post =
    Starter_test_support.Factories.Post_factory.create
      ~author_id:unverified_user.id ~slug:"sanctum-unverified"
      ~title:"Sanctum unverified post" ~status:`Draft ~body:"Body." pool
  in
  let unverified_token =
    issue ~clock ~pool ~user_id:unverified_user.id
      ~abilities:[ "posts:publish" ] ()
  in
  let unverified_publish =
    Client.request client ~headers:(bearer unverified_token) ~with_csrf:false
      Camavel_shared.Route.Method.POST
      ("/api/posts/" ^ Ids.Post_id.to_string unverified_post.id ^ "/publish")
      ~body:""
  in
  Client.assert_status 403 unverified_publish;
  Alcotest.(check string)
    "unverified token route answer" "email_unverified"
    (json_string (body_json unverified_publish) "error");

  (* Outside every token scope a bearer header is ignored: 401, not token data. *)
  let outside =
    Client.get client ~headers:(bearer issued)
      ("/api/posts/" ^ Ids.Post_id.to_string post.id ^ "/attachments")
  in
  Client.assert_status 401 outside;
  Alcotest.(check string)
    "outside scope is unauthenticated" "unauthenticated"
    (json_string (body_json outside) "error");

  Alcotest.(check int)
    "no jobs were created by the matrix" 0
    (Int64.to_int (count_jobs pool))

let run_cookie_isolation_and_csrf _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  let now_s = 1_700_200_000.0 in
  Eio_mock.Clock.set_time mock_clock now_s;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let env = make_env ~sw ~stdenv ~clock ~pool () in
  Starter_test_support.Factories.reset_sequences ();
  let handler = make_handler env in
  let cookie_user =
    Starter_test_support.Factories.User_factory.create ~verified:true
      ~email:"sanctum-cookie@example.test" pool
  in
  let token_user =
    Starter_test_support.Factories.User_factory.create ~verified:true
      ~email:"sanctum-token@example.test" pool
  in
  let cookie_post =
    Starter_test_support.Factories.Post_factory.create ~author_id:cookie_user.id
      ~slug:"sanctum-cookie-draft" ~title:"Cookie owner draft" ~status:`Draft
      ~body:"Cookie body." pool
  in
  let token_post =
    Starter_test_support.Factories.Post_factory.create ~author_id:token_user.id
      ~slug:"sanctum-token-draft" ~title:"Token owner draft" ~status:`Draft
      ~body:"Token body." pool
  in
  let token_post_path = "/api/posts/" ^ Ids.Post_id.to_string token_post.id in
  let cookie_principal : Http.Session.Principal.t =
    {
      user_id = cookie_user.id;
      email = cookie_user.email;
      email_verified_at = cookie_user.email_verified_at;
    }
  in
  let issued =
    issue ~clock ~pool ~user_id:token_user.id
      ~abilities:[ "posts:read"; "posts:publish" ]
      ()
  in
  let client =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock cookie_principal
  in
  let sessions_before = list_sessions pool in
  Alcotest.(check int) "cookie session exists" 1 (List.length sessions_before);

  (* A bearer credential wins over a presented cookie, and the cookie is not
     refreshed: no Set-Cookie and no session write. *)
  let mixed = Client.get client ~headers:(bearer issued) "/api/posts" in
  Client.assert_status 200 mixed;
  Alcotest.(check int)
    "mixed bearer/cookie response has no Set-Cookie" 0
    (List.length (set_cookie_headers mixed));
  let mixed_body = mixed.body in
  Alcotest.(check bool)
    "token owner's draft is visible" true
    (contains_substring ~haystack:mixed_body ~needle:"Token owner draft");
  Alcotest.(check bool)
    "cookie owner's draft is not visible" false
    (contains_substring ~haystack:mixed_body ~needle:"Cookie owner draft");
  Alcotest.(check (list (triple string string string)))
    "stale cookie session is untouched" sessions_before (list_sessions pool);

  (* A failed bearer request does not fall back to the valid cookie. *)
  let failed =
    Client.get client
      ~headers:[ ("Authorization", "Bearer definitely-not-a-token") ]
      "/api/posts"
  in
  Client.assert_status 401 failed;
  Alcotest.(check string)
    "failed bearer is invalid_token, not cookie data" "invalid_token"
    (json_string (body_json failed) "error");
  Alcotest.(check (list (triple string string string)))
    "failed bearer leaves the cookie session untouched" sessions_before
    (list_sessions pool);

  (* A bearer POST succeeds without CSRF even with the stale cookie present. *)
  let published =
    Client.request client ~headers:(bearer issued) ~with_csrf:false
      Camavel_shared.Route.Method.POST
      (token_post_path ^ "/publish")
      ~body:""
  in
  Client.assert_status 200 published;
  Alcotest.(check int)
    "bearer POST has no Set-Cookie" 0
    (List.length (set_cookie_headers published));

  (* A cookie POST without CSRF still fails. *)
  let cookie_patch =
    Client.request client ~with_csrf:false Camavel_shared.Route.Method.PATCH
      ("/api/posts/" ^ Ids.Post_id.to_string cookie_post.id)
      ~body:{|{"title":"Changed by cookie"}|}
  in
  Client.assert_status 419 cookie_patch;

  (* Tear-down: when the cookie's session row is gone, a bearer request works
     and does not recreate or clear a session cookie. *)
  ignore
    (Camavel_http.Session_store.revoke_user_sessions pool
       ~user_id:cookie_user.id);
  Alcotest.(check int)
    "session row removed" 0
    (List.length (list_sessions pool));
  let after_teardown =
    Client.get client ~headers:(bearer issued) "/api/posts"
  in
  Client.assert_status 200 after_teardown;
  Alcotest.(check int)
    "torn-down session emits no Set-Cookie" 0
    (List.length (set_cookie_headers after_teardown));
  Alcotest.(check int)
    "torn-down session is not recreated" 0
    (List.length (list_sessions pool))

let run_session_persistence _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  let now_s = 1_700_300_000.0 in
  Eio_mock.Clock.set_time mock_clock now_s;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let env = make_env ~sw ~stdenv ~clock ~pool () in
  let client = Client.make ~sw (make_handler env) in
  let password = "strong-passphrase-123" in
  let password_hash =
    Camavel.Auth.Password.hash ~pool:env.executor_pool
      ~cost:Auth_harness.fast_password_cost password
    |> Result.get_ok |> Camavel.Auth.Password.to_phc_string
  in
  let user =
    Starter_test_support.Factories.User_factory.create ~password_hash pool
  in
  let issued =
    issue ~clock ~pool ~user_id:user.id ~abilities:[ "posts:read" ] ()
  in
  let session_cookie () = Client.cookie client "camavel_session" in
  let session_ids () = List.map (fun (id, _, _) -> id) (list_sessions pool) in

  let guest = Client.get client "/posts/create" in
  Client.assert_status 302 guest;
  Client.assert_header "Location" "/login" guest;
  ignore (Client.follow_redirect client ~as_inertia:true guest);
  let guest_cookie = Option.get (session_cookie ()) in
  let guest_ids = session_ids () in
  Alcotest.(check int)
    "browser persists guest session" 1 (List.length guest_ids);
  let login =
    Client.post_inertia client "/login"
      (`Assoc [ ("email", `String user.email); ("password", `String password) ])
  in
  Client.assert_status 302 login;
  Client.assert_header "Location" "/posts/create" login;
  let logged_in_cookie = Option.get (session_cookie ()) in
  Alcotest.(check bool)
    "login rotates session cookie" true
    (guest_cookie <> logged_in_cookie);
  let active_ids = session_ids () in
  Alcotest.(check int) "one authenticated session" 1 (List.length active_ids);
  Alcotest.(check bool)
    "login replaces guest session row" true (guest_ids <> active_ids);
  Client.assert_status 200 (Client.get client "/posts");

  let sessions_before = list_sessions pool in
  Eio_mock.Clock.set_time mock_clock (now_s +. 60.);
  let api_response = Client.get client ~headers:(bearer issued) "/api/posts" in
  Client.assert_status 200 api_response;
  Alcotest.(check (list string))
    "bearer response sets no cookies" []
    (set_cookie_headers api_response);
  Alcotest.(check (list (triple string string string)))
    "bearer request leaves session payload and activity unchanged"
    sessions_before (list_sessions pool);

  let logout = Client.post_inertia client "/logout" (`Assoc []) in
  Client.assert_status 302 logout;
  Client.assert_header "Location" "/login" logout;
  Alcotest.(check (option string))
    "logout clears session cookie" None (session_cookie ());
  Alcotest.(check (list string))
    "logout removes session row" [] (session_ids ());
  let logged_out = Client.get client "/posts" in
  Client.assert_status 302 logged_out;
  Client.assert_header "Location" "/login" logged_out

let run_password_reset dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  let now_s = 1_700_400_000.0 in
  Eio_mock.Clock.set_time mock_clock now_s;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let env = make_env ~sw ~stdenv ~clock ~pool () in
  let create = Starter_test_support.Factories.User_factory.create in
  let user = create ~verified:true pool in
  let other = create ~verified:true pool in
  let store = env.sessions in
  let reset_url = ref None in
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:
        (Camavel_inertia.Vite.test_stub ~asset_version:"test-v1" ())
      ~password_cost:Auth_harness.fast_password_cost
      ~notify_password_reset:(fun ~tx:_ ~user_id:_ ~email:_ ~reset_url:url ->
        reset_url := Some url)
      env
  in
  let browser =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store ~clock
         {
           Http.Session.Principal.user_id = user.id;
           email = user.email;
           email_verified_at = user.email_verified_at;
         }
  in
  let issue_for user_id = (issue ~clock ~pool ~user_id ()).token in
  let active = [ issue_for user.id; issue_for user.id ] in
  let existing = issue_for user.id in
  let unrelated = issue_for other.id in
  let module Store = Sanctum.Store in
  let prior = ptime_of_float now_s in
  let now = ptime_of_float (now_s +. 60.) in
  Result.get_ok
    (Camavel_db.Tx.transaction pool (fun tx ->
         Alcotest.(check bool)
           "fixture already revoked" true
           (Store.revoke tx ~now:prior ~id:existing.id ~reason:Store.Operator);
         Ok ()));
  Eio_mock.Clock.set_time mock_clock (now_s +. 60.);
  let check_row (token : Store.token) ~at ~reason =
    let current = Option.get (Store.find_by_id pool token.id) in
    Alcotest.(check (option string))
      "stored revocation timestamp"
      (Option.map Ptime.to_rfc3339 at)
      (Option.map Ptime.to_rfc3339 current.revoked_at);
    Alcotest.(check bool)
      "stored revocation reason" true
      (current.revoked_reason = reason)
  in
  let revocations (token : Store.token) =
    Store.list_events_for_token pool ~token_id:token.id ~limit:10
    |> List.filter (fun (event : Store.event) -> event.event = Store.Revoked)
  in
  let check_no_revocation token =
    Alcotest.(check int)
      "no reset audit event" 0
      (List.length (revocations token))
  in
  let reset_client = Client.make ~sw handler in
  ignore (Client.get_inertia reset_client "/forgot-password");
  Client.post_inertia reset_client "/forgot-password"
    (`Assoc [ ("email", `String user.email) ])
  |> Client.assert_status 302;
  let url = Uri.of_string (Option.get !reset_url) in
  let token = Option.get (Uri.get_query_param url "token") in
  ignore (Client.get_inertia reset_client (Uri.path_and_query url));
  let new_password = "new-password-12345" in
  let submit_reset () =
    Client.post_inertia reset_client ~error_bag:"authReset" "/reset-password"
      (`Assoc
         [
           ("token", `String token);
           ("password", `String new_password);
           ("password_confirmation", `String new_password);
         ])
  in

  (* Force a real database error after the token rows have been updated. *)
  (match dialect with
  | Camavel_db.Dialect.Sqlite ->
      exec_sql pool
        "CREATE TRIGGER reject_reset_audit BEFORE INSERT ON \
         personal_access_token_events WHEN NEW.event = 'revoked' BEGIN SELECT \
         RAISE(ABORT, 'fixture audit failure'); END"
  | Camavel_db.Dialect.Postgres ->
      exec_sql pool
        "ALTER TABLE personal_access_token_events ADD CONSTRAINT \
         reject_reset_audit CHECK (event <> 'revoked')");
  Client.assert_status 500 (submit_reset ());
  let stored_user () =
    Result.get_ok (Starter_app.Models.Accounts.find_by_id_or_fail pool user.id)
  in
  Alcotest.(check bool)
    "password hash rolled back" true
    ((stored_user ()).password_hash = user.password_hash);
  Client.assert_status 200 (Client.get browser "/posts");
  List.iter
    (fun token ->
      check_row token ~at:None ~reason:None;
      check_no_revocation token)
    active;

  (match dialect with
  | Camavel_db.Dialect.Sqlite -> exec_sql pool "DROP TRIGGER reject_reset_audit"
  | Camavel_db.Dialect.Postgres ->
      exec_sql pool
        "ALTER TABLE personal_access_token_events DROP CONSTRAINT \
         reject_reset_audit");
  (* Retrying the same reset proves that consumption also rolled back. *)
  let response = submit_reset () in
  Client.assert_status 302 response;
  Client.assert_header "Location" "/login" response;
  Client.follow_redirect reset_client ~as_inertia:true response
  |> Client.assert_inertia_flash ~key:"success"
       ~expected:"Your password has been reset. Please sign in.";
  let revoked_session = Client.get browser "/posts" in
  Client.assert_status 302 revoked_session;
  Client.assert_header "Location" "/login" revoked_session;
  let login = Client.make ~sw handler in
  ignore (Client.get_inertia login "/login");
  let signed_in =
    Client.post_inertia login "/login"
      (`Assoc
         [ ("email", `String user.email); ("password", `String new_password) ])
  in
  Client.assert_status 302 signed_in;
  Client.assert_status 200 (Client.get login "/posts");
  List.iter
    (fun (token : Store.token) ->
      check_row token ~at:(Some now) ~reason:(Some Store.Password_reset);
      match revocations token with
      | [ event ] ->
          Alcotest.(check bool)
            "audit identifies the changed token and its owner" true
            (event.token_id = Some token.id
            && event.user_id = Some user.id
            && event.lookup_id = Some token.lookup_id);
          Alcotest.(check string)
            "audit actor" "system:password_reset" event.actor;
          Alcotest.(check string)
            "audit reason" "password_reset"
            Yojson.Safe.Util.(event.detail |> member "reason" |> to_string);
          Alcotest.(check bool)
            "audit timestamp" true
            (Ptime.equal event.occurred_at now)
      | _ -> Alcotest.fail "expected exactly one revocation audit event")
    active;
  check_row existing ~at:(Some prior) ~reason:(Some Store.Operator);
  check_no_revocation existing;
  check_row unrelated ~at:None ~reason:None;
  check_no_revocation unrelated

let run_failure_limit _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  let now_s = 1_700_100_000.0 in
  Eio_mock.Clock.set_time mock_clock now_s;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let env = make_env ~sw ~stdenv ~clock ~pool () in
  let user =
    Starter_test_support.Factories.User_factory.create ~verified:true
      ~email:"sanctum-budget@example.test" pool
  in
  let issued = issue ~clock ~pool ~user_id:user.id () in
  let module Throttle = Camavel.Auth.Throttle in
  let rule = Sanctum.Rate.failure_rule in
  let subject = "198.51.100.10" in
  let bucket_key =
    Throttle.derive_bucket_key ~app_key:env.config.app_key ~scope:rule.scope
      ~subject
  in
  let reset_at =
    ptime_of_float (now_s +. float_of_int rule.window_s)
    |> Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6
  in
  exec_sql pool
    (Printf.sprintf
       "INSERT INTO auth_rate_buckets (bucket_key, attempts, reset_at) VALUES \
        ('%s', %d, '%s')"
       bucket_key (rule.max_attempts - 1) reset_at);
  let lookups = ref 0 in
  let find_token lookup_id =
    incr lookups;
    Sanctum.Store.find_by_lookup_id pool lookup_id
  in
  let principal_of_user_id user_id =
    Some
      {
        Http.Session.Principal.user_id;
        email = user.email;
        email_verified_at = user.email_verified_at;
      }
  in
  let authenticate =
    Sanctum.Middleware.authenticate_with_failure_limit ~pool
      ~app_key:env.config.app_key ~clock ~find_token ~principal_of_user_id ()
  in
  let next req =
    let status =
      if Option.is_some (Sanctum.Credential.get req) then Http.Status.ok
      else Http.Status.no_content
    in
    Http.Response.empty status
  in
  let call ~peer ~proxies headers =
    Http.Request.make_test ~sw ~client_addr:peer ~headers Http.Method.GET
      "/api/posts"
    |> Http.Trusted_proxy.middleware proxies (authenticate next)
  in
  let trusted headers =
    call ~peer:"127.0.0.1" ~proxies:Http.Trusted_proxy.loopback_only
      (("X-Forwarded-For", subject) :: headers)
  in
  let check_status label expected (response : Http.Response.t) =
    Alcotest.(check int) label expected response.status
  in
  check_status "success with one failure left" 200 (trusted (bearer issued));
  check_status "last failure" 401 (trusted [ ("Authorization", "Bearer") ]);
  Alcotest.(check int)
    "only the valid attempt queried the token store" 1 !lookups;
  lookups := 0;
  let throttled = trusted (bearer issued) in
  check_status "exhausted address" 429 throttled;
  Alcotest.(check string)
    "throttled error" "rate_limited"
    (json_string
       (Yojson.Safe.from_string (Http.Response.body_string throttled))
       "error");
  Alcotest.(check int) "no token lookup after exhaustion" 0 !lookups;
  Alcotest.(check (option string))
    "retry after"
    (Some (string_of_int rule.window_s))
    (Http.Headers.get throttled.headers "Retry-After");
  Alcotest.(check (option string))
    "private throttled response" (Some "no-store, private")
    (Http.Headers.get throttled.headers "Cache-Control");
  check_status "no bearer bypasses the exhausted bucket" 204 (trusted []);
  check_status
    "untrusted forwarding is ignored and another peer can authenticate" 200
    (call ~peer:"198.51.100.11" ~proxies:Http.Trusted_proxy.loopback_only
       (("X-Forwarded-For", subject) :: bearer issued));
  let handler = make_handler env in
  let dispatch path headers =
    Http.Request.make_test ~sw ~client_addr:subject ~headers Http.Method.GET
      path
    |> handler
  in
  check_status "matched starter token route uses the same budget" 429
    (dispatch "/api/posts" (bearer issued));
  check_status "unmatched starter route bypasses the bucket" 404
    (dispatch "/api/no-such-route" (bearer issued));
  check_status "health route bypasses the bucket" 200
    (dispatch "/healthz" (bearer issued));
  Eio_mock.Clock.set_time mock_clock (now_s +. float_of_int rule.window_s);
  check_status "bearer succeeds when the failure window expires" 200
    (trusted (bearer issued));
  let admitted = dispatch "/api/posts" (bearer issued) in
  check_status "starter accepts bearer after the window expires" 200 admitted;
  Alcotest.(check (option string))
    "authenticated API quota" (Some "120")
    (Http.Headers.get admitted.headers "X-RateLimit-Limit")

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_sanctum_auth"
    [
      ( "migration_copy",
        [
          Alcotest.test_case "0009 matches the package SQL" `Quick
            test_migration_copy_matches_package;
        ] );
      ( "Authentication_and_abilities",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "token authentication matrix" run_authentication_matrix );
      ( "Prelookup_failure_limit",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "exhausted client bypasses token lookup" run_failure_limit );
      ( "Cookie_isolation_and_csrf",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "bearer cookies and CSRF" run_cookie_isolation_and_csrf );
      ( "Password_reset",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "atomic password, session, token and audit updates" run_password_reset
      );
      ( "Session_persistence",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "browser session lifecycle and authorized bearer request"
          run_session_persistence );
    ]
