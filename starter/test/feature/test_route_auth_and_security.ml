(* MIT License. Dual-dialect end-to-end feature tests for route access levels, service policy re-verification, CSRF, headers, HSTS, and leak guard. *)

module Http = Camavel_http
module Inertia = Camavel_inertia
module Patch = Camavel_shared.Patch
module Client = Camavel_test.Test_client
module Auth_harness = Camavel_test.Auth_harness
module D = Starter_app.Domain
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
  | Some d -> d
  | None -> failwith "Could not locate starter/database/migrations"

let must_ok = function Ok v -> v | Error msg -> Alcotest.fail msg

let count_jobs pool =
  let req =
    Caqti_request.Infix.(
      (Caqti_type.unit ->! Caqti_type.int64) @@ "SELECT COUNT(*) FROM jobs")
  in
  Camavel_db.Query.On_pool.find ~name:"test.count_jobs" pool req ()

let make_env ~sw ~stdenv ~clock ~pool ?trusted_proxies ?hsts_max_age_s () =
  let cfg =
    Camavel.Config.make_test ~asset_version:"test-v1"
      ~session_driver:Http.Session_store.Database ?trusted_proxies
      ?hsts_max_age_s ()
  in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 stdenv#domain_mgr
  in
  let sessions = Http.Session_store.database ~pool () in
  Camavel.Env.make ~config:cfg ~clock ~fs:stdenv#fs
    ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
    ~executor_pool ~db:pool ~sessions ()

let header_opt headers name =
  let target = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.equal (String.lowercase_ascii k) target then Some v else None)
    headers

(* ---- 1. Route_access_levels ---- *)

let run_route_access_levels _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_400_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let env = make_env ~sw ~stdenv ~clock ~pool () in
  Starter_test_support.Factories.reset_sequences ();
  let verified_author =
    Starter_test_support.Factories.User_factory.create ~verified:true
      ~email:"verified-author@example.com" pool
  in
  let unverified_author =
    Starter_test_support.Factories.User_factory.create ~verified:false
      ~email:"unverified-author@example.com" pool
  in
  let ver_post =
    Starter_test_support.Factories.Post_factory.create
      ~author_id:verified_author.id ~slug:"route-matrix-ver"
      ~title:"Route Matrix Verified Post" ~status:`Draft
      ~body:"Testing access levels." pool
  in
  let unver_post =
    Starter_test_support.Factories.Post_factory.create
      ~author_id:unverified_author.id ~slug:"route-matrix-unver"
      ~title:"Route Matrix Unverified Post" ~status:`Draft
      ~body:"Testing access levels." pool
  in
  let ver_pid_s = Ids.Post_id.to_string ver_post.id in
  let unver_pid_s = Ids.Post_id.to_string unver_post.id in
  let unverified_principal : Http.Session.Principal.t =
    {
      user_id = unverified_author.id;
      email = unverified_author.email;
      email_verified_at = None;
    }
  in
  let verified_principal : Http.Session.Principal.t =
    {
      user_id = verified_author.id;
      email = verified_author.email;
      email_verified_at = verified_author.email_verified_at;
    }
  in
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      ~password_cost:Auth_harness.fast_password_cost env
  in

  (* Build 3 clients: Anon, Unverified, Verified *)
  let c_anon = Client.make ~sw handler in
  let c_unver =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock unverified_principal
  in
  let c_ver =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock verified_principal
  in

  (* Seed CSRF cookie for anonymous Web/Inertia POST checks *)
  let r_pub_anon = Client.get c_anon "/healthz" in
  Client.assert_status 200 r_pub_anon;
  Client.assert_status 200 (Client.get c_unver "/healthz");
  Client.assert_status 200 (Client.get c_ver "/healthz");
  Client.assert_status 200 (Client.get_inertia c_anon "/healthz");
  Client.assert_status 200 (Client.get_inertia c_unver "/healthz");
  Client.assert_status 200 (Client.get_inertia c_ver "/healthz");

  (* Authenticated route: Web & Inertia *)
  let edit_ver_url = "/posts/" ^ ver_pid_s ^ "/edit" in
  let edit_unver_url = "/posts/" ^ unver_pid_s ^ "/edit" in
  let r_edit_anon_web = Client.get c_anon edit_ver_url in
  Client.assert_status 302 r_edit_anon_web;
  Client.assert_header "Location" "/login" r_edit_anon_web;
  Client.assert_header "Vary" "X-Inertia" r_edit_anon_web;
  (* Verify auth.intended_url was recorded and hydrated on /login *)
  let r_login_after =
    Client.follow_redirect c_anon ~as_inertia:true r_edit_anon_web
  in
  let login_page = Client.assert_inertia_component "Auth/Login" r_login_after in
  Alcotest.(check string)
    "auth.intended_url hydrated" edit_ver_url
    Yojson.Safe.Util.(member "intended_path" login_page.props |> to_string);

  let r_edit_anon_inertia = Client.get_inertia c_anon edit_ver_url in
  Client.assert_status 302 r_edit_anon_inertia;
  Client.assert_header "Location" "/login" r_edit_anon_inertia;
  Client.assert_header "Vary" "X-Inertia" r_edit_anon_inertia;

  Client.assert_status 200 (Client.get c_unver edit_unver_url);
  Client.assert_status 200 (Client.get_inertia c_unver edit_unver_url);
  Client.assert_status 200 (Client.get c_ver edit_ver_url);
  Client.assert_status 200 (Client.get_inertia c_ver edit_ver_url);

  (* Verified route: Web & Inertia *)
  let pub_ver_url = "/posts/" ^ ver_pid_s ^ "/publish" in
  let pub_unver_url = "/posts/" ^ unver_pid_s ^ "/publish" in
  let r_pub_anon_web = Client.post_form c_anon pub_ver_url [] in
  Alcotest.(check bool)
    "anon Web POST verified route redirects 302/303" true
    (r_pub_anon_web.status = 302 || r_pub_anon_web.status = 303);
  Client.assert_header "Location" "/login" r_pub_anon_web;

  let r_pub_anon_inertia = Client.post_inertia c_anon pub_ver_url (`Assoc []) in
  Client.assert_status 302 r_pub_anon_inertia;
  Client.assert_header "Location" "/login" r_pub_anon_inertia;

  let r_pub_unver_web = Client.post_form c_unver pub_unver_url [] in
  Client.assert_status 403 r_pub_unver_web;
  Client.assert_header "X-Camavel-Auth-Reason" "email_unverified"
    r_pub_unver_web;
  Client.assert_header "Vary" "X-Inertia" r_pub_unver_web;

  let r_pub_unver_inertia =
    Client.post_inertia c_unver pub_unver_url (`Assoc [])
  in
  Client.assert_status 403 r_pub_unver_inertia;
  Client.assert_header "X-Camavel-Auth-Reason" "email_unverified"
    r_pub_unver_inertia;
  Client.assert_header "Vary" "X-Inertia" r_pub_unver_inertia;

  let r_pub_ver_inertia = Client.post_inertia c_ver pub_ver_url (`Assoc []) in
  Client.assert_status 302 r_pub_ver_inertia;
  Client.assert_header "Location" edit_ver_url r_pub_ver_inertia;

  (* API access levels: Public, Authenticated, Verified x Anon, Unverified, Verified *)
  let api_show_ver_url = "/api/posts/" ^ ver_pid_s in
  let api_show_unver_url = "/api/posts/" ^ unver_pid_s in
  let api_pub_ver_url = "/api/posts/" ^ ver_pid_s ^ "/publish" in
  let api_pub_unver_url = "/api/posts/" ^ unver_pid_s ^ "/publish" in
  let c_api_anon = Client.make ~sw handler in
  let r_api_auth_anon = Client.get c_api_anon api_show_ver_url in
  Client.assert_status 401 r_api_auth_anon;
  Alcotest.(check string)
    "API 401 error" "unauthenticated"
    Yojson.Safe.Util.(
      Yojson.Safe.from_string r_api_auth_anon.body
      |> member "error" |> to_string);

  let r_api_ver_anon =
    Client.post_json c_api_anon ~with_csrf:false api_pub_ver_url (`Assoc [])
  in
  Client.assert_status 401 r_api_ver_anon;

  Client.assert_status 200 (Client.get c_unver api_show_unver_url);
  let r_api_ver_unver =
    Client.post_json c_unver api_pub_unver_url (`Assoc [])
  in
  Client.assert_status 403 r_api_ver_unver;
  Alcotest.(check string)
    "API unverified 403 error" "email_unverified"
    Yojson.Safe.Util.(
      Yojson.Safe.from_string r_api_ver_unver.body
      |> member "error" |> to_string);

  Client.assert_status 200 (Client.get c_ver api_show_ver_url);
  let r_api_ver_ok = Client.post_json c_ver api_pub_ver_url (`Assoc []) in
  Client.assert_status 200 r_api_ver_ok;

  (* Direct Router.Web.sanitize_intended_target & pop_intended_url open-redirect rejection *)
  Alcotest.(check (option string))
    "valid relative target" (Some "/posts/create?tab=1")
    (Http.Router.Web.sanitize_intended_target "/posts/create?tab=1");
  List.iter
    (fun evil ->
      Alcotest.(check (option string))
        ("rejects open redirect / disallowed target: " ^ evil)
        None
        (Http.Router.Web.sanitize_intended_target evil))
    [
      "//evil.example";
      "//evil.example/phish";
      "/\\evil.example";
      "https://evil.example/steal";
      "/login";
      "/login?next=/posts";
      "/logout";
      "/register";
      "/forgot-password";
      "/reset-password";
      "/_dev/mail";
      "/posts\r\nSet-Cookie: evil=1";
    ];

  let sess = Http.Session.Internal.fresh_at ~now_s:1_700_400_000.0 in
  Http.Session.put sess ~key:Http.Router.Web.intended_url_session_key
    "//evil.example/steal";
  Alcotest.(check string)
    "pop_intended_url rejects poisoned session target" "/posts"
    (Http.Router.Web.pop_intended_url sess ~fallback:"/posts");
  Http.Session.put sess ~key:Http.Router.Web.intended_url_session_key
    "/posts/123/edit";
  Alcotest.(check string)
    "pop_intended_url returns valid target once" "/posts/123/edit"
    (Http.Router.Web.pop_intended_url sess ~fallback:"/posts");
  Alcotest.(check string)
    "pop_intended_url clears after first pop" "/posts"
    (Http.Router.Web.pop_intended_url sess ~fallback:"/posts")

(* ---- 2. Service_policy_recheck ---- *)

let run_service_policy_recheck _dialect pool =
  Eio_main.run @@ fun _stdenv ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_500_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  Starter_test_support.Factories.reset_sequences ();
  let author =
    Starter_test_support.Factories.User_factory.create
      ~email:"svc-author@example.com" pool
  in
  let intruder =
    Starter_test_support.Factories.User_factory.create
      ~email:"svc-intruder@example.com" pool
  in
  let post =
    Starter_test_support.Factories.Post_factory.create ~author_id:author.id
      ~slug:"svc-recheck-post" ~title:"Original Title" ~status:`Draft
      ~body:"Original body." pool
  in
  let author_unver : Http.Session.Principal.t =
    { user_id = author.id; email = author.email; email_verified_at = None }
  in
  let author_ver : Http.Session.Principal.t =
    {
      user_id = author.id;
      email = author.email;
      email_verified_at = Some "2026-12-05T10:00:00Z";
    }
  in
  let intruder_ver : Http.Session.Principal.t =
    {
      user_id = intruder.id;
      email = intruder.email;
      email_verified_at = Some "2026-12-05T10:00:00Z";
    }
  in
  let vp_author =
    Option.get (Http.Session.Verified_principal.of_principal author_ver)
  in
  let vp_intruder =
    Option.get (Http.Session.Verified_principal.of_principal intruder_ver)
  in

  let patch : D.Posts.validated_patch =
    {
      title = Patch.Set (must_ok (D.Posts.Post_title.parse "Hijacked Title"));
      slug = Patch.Keep;
      subtitle = Patch.Keep;
      body = Patch.Keep;
      expected_version = post.version;
    }
  in

  let team_acme = must_ok (Ids.Team_slug.of_string "acme") in
  let team_beta = must_ok (Ids.Team_slug.of_string "beta") in

  (* 1. Non-author calling update_post directly gets Error (`Forbidden _), version unchanged, 0 jobs *)
  (match
     Starter_app.Services.Publishing_service.update_post ~clock ~db:pool
       ~principal:intruder_ver ~active_team:team_acme ~post_id:post.id patch
   with
  | Error (`Forbidden _) -> ()
  | _ -> Alcotest.fail "Expected Error (`Forbidden _) on non-author update_post");
  (* Cross-team author calling update_post gets Error (`Forbidden _) *)
  (match
     Starter_app.Services.Publishing_service.update_post ~clock ~db:pool
       ~principal:author_ver ~active_team:team_beta ~post_id:post.id patch
   with
  | Error (`Forbidden _) -> ()
  | _ -> Alcotest.fail "Expected Error (`Forbidden _) on cross-team update_post");
  let after_upd =
    Option.get (Starter_app.Models.Publishing.find_post pool post.id)
  in
  Alcotest.(check int32)
    "version unchanged after forbidden update" 1l
    (Ids.Int32_count.to_int32 after_upd.version);
  Alcotest.(check string)
    "title unchanged after forbidden update" "Original Title"
    (D.Posts.Post_title.to_string after_upd.title);
  Alcotest.(check int64)
    "0 jobs enqueued after forbidden update" 0L (count_jobs pool);

  (* 1b. Author editing a Draft post succeeds without enqueuing Notify_post_published *)
  let draft_patch : D.Posts.validated_patch =
    {
      title = Patch.Set (must_ok (D.Posts.Post_title.parse "Draft Revision"));
      slug = Patch.Keep;
      subtitle = Patch.Keep;
      body = Patch.Keep;
      expected_version = post.version;
    }
  in
  let draft_updated =
    match
      Starter_app.Services.Publishing_service.update_post ~clock ~db:pool
        ~principal:author_unver ~active_team:team_acme ~post_id:post.id
        draft_patch
    with
    | Ok p -> p
    | Error _ -> Alcotest.fail "Expected author draft edit to succeed"
  in
  Alcotest.(check int32)
    "draft edit bumped version to 2" 2l
    (Ids.Int32_count.to_int32 draft_updated.version);
  Alcotest.(check int64)
    "draft edit enqueues 0 notify_post_published jobs" 0L (count_jobs pool);

  (* 2. Verified non-author or cross-team author calling publish_post gets Error (`Forbidden _), status still Draft, 0 jobs *)
  (match
     Starter_app.Services.Publishing_service.publish_post ~clock ~db:pool
       ~verified:vp_intruder ~active_team:team_acme ~post_id:post.id
   with
  | Error (`Forbidden _) -> ()
  | _ ->
      Alcotest.fail "Expected Error (`Forbidden _) on non-author publish_post");
  (match
     Starter_app.Services.Publishing_service.publish_post ~clock ~db:pool
       ~verified:vp_author ~active_team:team_beta ~post_id:post.id
   with
  | Error (`Forbidden _) -> ()
  | _ ->
      Alcotest.fail "Expected Error (`Forbidden _) on cross-team publish_post");
  let after_pub_deny =
    Option.get (Starter_app.Models.Publishing.find_post pool post.id)
  in
  Alcotest.(check int32)
    "version still 2 after forbidden publish" 2l
    (Ids.Int32_count.to_int32 after_pub_deny.version);
  Alcotest.(check bool)
    "status still Draft" true
    (match after_pub_deny.status with
    | D.Posts.Post_status.Draft -> true
    | _ -> false);
  Alcotest.(check int64) "0 jobs after forbidden publish" 0L (count_jobs pool);

  (* 3. Non-author or cross-team author calling delete_post gets Error (`Forbidden _), post still exists *)
  (match
     Starter_app.Services.Publishing_service.delete_post ~db:pool
       ~principal:intruder_ver ~active_team:team_acme ~post_id:post.id
   with
  | Error (`Forbidden _) -> ()
  | _ -> Alcotest.fail "Expected Error (`Forbidden _) on non-author delete_post");
  (match
     Starter_app.Services.Publishing_service.delete_post ~db:pool
       ~principal:author_ver ~active_team:team_beta ~post_id:post.id
   with
  | Error (`Forbidden _) -> ()
  | _ -> Alcotest.fail "Expected Error (`Forbidden _) on cross-team delete_post");
  Alcotest.(check bool)
    "post still exists after forbidden delete" true
    (Option.is_some (Starter_app.Models.Publishing.find_post pool post.id));

  (* 4. Verified author publish_post succeeds, bumps version to 3, enqueues 1 job *)
  let published =
    match
      Starter_app.Services.Publishing_service.publish_post ~clock ~db:pool
        ~verified:vp_author ~active_team:team_acme ~post_id:post.id
    with
    | Ok p -> p
    | Error _ ->
        Alcotest.fail "Expected verified author publish_post to succeed"
  in
  Alcotest.(check int32)
    "published version = 3" 3l
    (Ids.Int32_count.to_int32 published.version);
  Alcotest.(check bool)
    "status is Published" true
    (match published.status with
    | D.Posts.Post_status.Published _ -> true
    | _ -> false);
  Alcotest.(check int64) "1 job enqueued atomically" 1L (count_jobs pool);

  (* 5. Unverified author cannot delete a published post; verified author can *)
  (match
     Starter_app.Services.Publishing_service.delete_post ~db:pool
       ~principal:author_unver ~active_team:team_acme ~post_id:post.id
   with
  | Error (`Forbidden _) -> ()
  | _ ->
      Alcotest.fail
        "Expected unverified author delete of published post to fail");
  Alcotest.(check bool)
    "published post preserved after unverified delete attempt" true
    (Option.is_some (Starter_app.Models.Publishing.find_post pool post.id));

  (match
     Starter_app.Services.Publishing_service.delete_post ~db:pool
       ~principal:author_ver ~active_team:team_acme ~post_id:post.id
   with
  | Ok () -> ()
  | Error _ -> Alcotest.fail "Expected verified author delete_post to succeed");
  Alcotest.(check bool)
    "post deleted after verified author delete" true
    (Option.is_none (Starter_app.Models.Publishing.find_post pool post.id))

(* ---- 3. Edge_security_and_leak_guard ---- *)

let run_edge_security_and_leak_guard _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_600_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let tp = Result.get_ok (Http.Trusted_proxy.parse_csv "10.0.0.0/8") in
  let env =
    make_env ~sw ~stdenv ~clock ~pool ~trusted_proxies:tp
      ~hsts_max_age_s:31_536_000 ()
  in
  Starter_test_support.Factories.reset_sequences ();
  let author =
    Starter_test_support.Factories.User_factory.create
      ~email:"edge-author@example.com" pool
  in
  let post =
    Starter_test_support.Factories.Post_factory.create ~author_id:author.id
      ~slug:"edge-sec-post" ~title:"Edge Security" ~body:"Body." pool
  in
  let pid_s = Ids.Post_id.to_string post.id in
  let principal : Http.Session.Principal.t =
    {
      user_id = author.id;
      email = author.email;
      email_verified_at = Some "2026-12-05T10:00:00Z";
    }
  in
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      env
  in
  let client =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock principal
  in

  (* 1. Session-backed PATCH /api/posts/:id without CSRF token returns 419; with CSRF returns 200 *)
  let api_url = "/api/posts/" ^ pid_s in
  let r_no_csrf =
    Client.patch_json client ~with_csrf:false api_url
      (`Assoc [ ("title", `String "Should Fail 419"); ("version", `Int 1) ])
  in
  Client.assert_status 419 r_no_csrf;
  let r_ok_csrf =
    Client.patch_json client api_url
      (`Assoc [ ("title", `String "CSRF Verified Update"); ("version", `Int 1) ])
  in
  Client.assert_status 200 r_ok_csrf;

  (* 2. Security headers present on Inertia and API responses *)
  let r_posts = Client.get_inertia client "/posts" in
  Client.assert_status 200 r_posts;
  Alcotest.(check (option string))
    "nosniff present" (Some "nosniff")
    (header_opt r_posts.headers "X-Content-Type-Options");
  Alcotest.(check (option string))
    "X-Frame-Options DENY" (Some "DENY")
    (header_opt r_posts.headers "X-Frame-Options");
  Alcotest.(check (option string))
    "Referrer-Policy" (Some "strict-origin-when-cross-origin")
    (header_opt r_posts.headers "Referrer-Policy");
  Alcotest.(check bool)
    "CSP present" true
    (Option.is_some (header_opt r_posts.headers "Content-Security-Policy"));
  Alcotest.(check (option string))
    "authenticated Cache-Control" (Some "no-store, private")
    (header_opt r_posts.headers "Cache-Control");

  (* 3. Conditional HSTS via trusted proxy X-Forwarded-Proto: https vs untrusted peer *)
  let req_trusted_https =
    Http.Request.make_test ~sw ~client_addr:"10.0.1.5:44000"
      ~headers:[ ("X-Forwarded-Proto", "https") ]
      GET "/healthz"
  in
  let resp_trusted_https = handler req_trusted_https in
  Alcotest.(check (option string))
    "trusted proxy HTTPS emits HSTS"
    (Some "max-age=31536000; includeSubDomains")
    (Http.Response.header resp_trusted_https "Strict-Transport-Security");

  let req_untrusted_https =
    Http.Request.make_test ~sw ~client_addr:"203.0.113.5:44000"
      ~headers:[ ("X-Forwarded-Proto", "https") ]
      GET "/healthz"
  in
  let resp_untrusted_https = handler req_untrusted_https in
  Alcotest.(check (option string))
    "untrusted proxy HTTPS omits HSTS" None
    (Http.Response.header resp_untrusted_https "Strict-Transport-Security");

  (* 4. Response_leak_guard traps accidental APP_KEY emission in Test mode *)
  let leak_guard = Camavel.Error_boundary.leak_guard_of_config env.config in
  let sec_cfg : Http.Security.config =
    {
      trusted_proxies = tp;
      headers = Http.Security.Headers_policy.default ~hsts_max_age_s:0 ();
      default_max_body_bytes = 65_536;
      leak_guard;
    }
  in
  let leaky_app =
    Camavel.Error_boundary.wrap ~app_env:env.config.app_env ~clock:env.clock
      ~scrubber:(Camavel.Error_boundary.make_scrubber env.config)
      (Http.Security.middleware sec_cfg (fun _req ->
           Http.Response.text Http.Status.ok
             ("oops: " ^ Camavel.Secret.expose_for_crypto env.config.app_key)))
  in
  let trapped =
    try
      ignore (leaky_app (Http.Request.make_test ~sw GET "/debug"));
      false
    with Http.Security.Response_leak_guard.Secret_leak_detected _ -> true
  in
  Alcotest.(check bool) "leak guard trapped APP_KEY in Test mode" true trapped

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_route_auth_and_security"
    [
      ( "Route_access_levels",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "9-way Public/Authenticated/Verified x Anon/Unverified/Verified \
           matrix across Web, Inertia, and API + intended_url sanitization"
          run_route_access_levels );
      ( "Service_policy_recheck",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "Publishing_service re-verifies Post_policy inside Tx.t and rolls \
           back without side effects"
          run_service_policy_recheck );
      ( "Edge_security_and_leak_guard",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "session API CSRF, security headers, conditional HSTS, and \
           Response_leak_guard"
          run_edge_security_and_leak_guard );
    ]
