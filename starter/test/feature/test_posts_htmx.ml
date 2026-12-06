(* MIT License. End-to-end /html/posts server-HTML, HTMX 2 fragment swap, and progressive fallback tests. *)

module Http = Camavel_http
module Inertia = Camavel_inertia
module Client = Camavel_test.Test_client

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

let with_test_pool f =
  let mdir = migrations_dir () in
  match Sys.getenv_opt "DATABASE_URL" with
  | Some url
    when String.starts_with ~prefix:"postgres://" url
         || String.starts_with ~prefix:"postgresql://" url ->
      Camavel_test.Db_harness.with_postgres_pool ~admin_url:url
        ~migrations_dir:mdir (fun pool _uri -> f pool)
  | _ ->
      Camavel_test.Db_harness.with_sqlite_pool ~migrations_dir:mdir
        (fun pool _uri -> f pool)

let make_env ~sw ~stdenv ~pool =
  let cfg = Camavel.Config.make_test ~asset_version:"test-v1" () in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 stdenv#domain_mgr
  in
  let sessions = Http.Session.Store.in_memory () in
  Camavel.Env.make ~config:cfg ~clock:stdenv#clock ~fs:stdenv#fs
    ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
    ~executor_pool ~db:pool ~sessions ()

let make_client_with_login ~sw env ~principal =
  let app_handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      env
  in
  let wrapped (req : Http.Request.t) =
    match (Http.Request.meth req, Http.Request.path req) with
    | GET, "/__test/login" -> (
        let session =
          env.sessions.load_or_create ~clock:env.clock ~cookie_value:None
        in
        Http.Session.set_principal session (Some principal);
        match env.sessions.persist ~clock:env.clock session with
        | Error _ -> Http.Response.empty Http.Status.internal_server_error
        | Ok raw_cookie ->
            Http.Response.redirect ~status:Http.Status.found "/html/posts"
            |> Http.Response.add_set_cookie
                 (Http.Session.cookie_header
                    ~cookie_name:env.sessions.cookie_name
                    ~max_age_s:env.sessions.ttl_s ~secure:false raw_cookie)
            |> Http.Response.add_set_cookie
                 (Http.Csrf.xsrf_cookie_header ~secure:false session))
    | _ -> app_handler req
  in
  Client.make ~sw wrapped

let test_htmx_companion_and_progressive_enhancement () =
  with_test_pool @@ fun pool ->
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  Starter_test_support.Factories.reset_sequences ();
  let author =
    Starter_test_support.Factories.User_factory.create ~email:"ada@example.com"
      pool
  in
  let principal : Http.Session.Principal.t =
    {
      user_id = author.id;
      email = author.email;
      email_verified_at = author.email_verified_at;
    }
  in
  let env = make_env ~sw ~stdenv ~pool in
  let client = make_client_with_login ~sw env ~principal in

  (* 1. Unauthenticated HTMX request receives HX-Redirect: /login *)
  let r_unauth_hx = Client.get_htmx client "/html/posts" in
  Client.assert_status 200 r_unauth_hx;
  Client.assert_header "HX-Redirect" "/login" r_unauth_hx;

  (* 2. Authenticate and load full /html/posts page *)
  ignore (Client.get client "/__test/login");
  let r_index = Client.get client "/html/posts" in
  Client.assert_status 200 r_index;
  Client.assert_html_contains "<!DOCTYPE html>" r_index;
  Client.assert_html_contains "/assets/htmx.min.js" r_index;
  Client.assert_html_contains "id=\"posts-workspace\"" r_index;
  Client.assert_html_contains "ada@example.com" r_index;

  (* 3. Missing CSRF rejected with 419 *)
  let r_419 =
    Client.post_htmx_form client ~with_csrf:false "/html/posts"
      [ ("title", "Blocked"); ("slug", "blocked"); ("body", "Body") ]
  in
  Client.assert_status 419 r_419;

  (* 4. Invalid HTMX POST /html/posts returns 422 fragment without DOCTYPE *)
  let r_422_create =
    Client.post_htmx_form client ~target:"posts-workspace" "/html/posts"
      [ ("title", ""); ("slug", "BAD!"); ("subtitle", ""); ("body", "") ]
  in
  Client.assert_status 422 r_422_create;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_422_create;
  Client.assert_html_contains "id=\"posts-workspace\"" r_422_create;
  Client.assert_html_contains "Title is required." r_422_create;

  (* 5. Valid HTMX POST /html/posts returns 200 fragment with new post *)
  let r_200_create =
    Client.post_htmx_form client ~target:"posts-workspace" "/html/posts"
      [
        ("title", "HTMX Companion Post");
        ("slug", "htmx-companion-post");
        ("subtitle", "First subtitle");
        ("body", "Zero PPX HTML body.");
      ]
  in
  Client.assert_status 200 r_200_create;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_200_create;
  Client.assert_html_contains "Post created." r_200_create;
  Client.assert_html_contains "HTMX Companion Post" r_200_create;

  let posts =
    Starter_app.Models.Publishing.list_posts_by_team pool
      (Result.get_ok (Starter_shared.Ids.Team_slug.of_string "acme"))
  in
  Alcotest.(check int) "1 post created" 1 (List.length posts);
  let post = List.hd posts in
  let pid_str = Starter_shared.Ids.Post_id.to_string post.id in
  let edit_path = "/html/posts/" ^ pid_str ^ "/edit" in
  let update_path = "/html/posts/" ^ pid_str in

  (* 6. GET /html/posts/:post_id/edit renders full page with _method=PATCH and _csrf *)
  let r_edit = Client.get client edit_path in
  Client.assert_status 200 r_edit;
  Client.assert_html_contains "<!DOCTYPE html>" r_edit;
  Client.assert_html_contains "id=\"post-edit-panel\"" r_edit;
  Client.assert_html_contains "name=\"_method\" value=\"PATCH\"" r_edit;
  Client.assert_html_contains "name=\"_csrf\"" r_edit;
  Client.assert_html_contains "hx-patch=\"" r_edit;

  (* 7. Invalid HTMX PATCH returns 422 partial without DOCTYPE *)
  let r_422_edit =
    Client.patch_htmx_form client ~target:"post-edit-panel" update_path
      [
        ("version", "1");
        ("title", "   ");
        ("subtitle_mode", "set");
        ("subtitle", "");
        ("body", "Still valid body");
      ]
  in
  Client.assert_status 422 r_422_edit;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_422_edit;
  Client.assert_html_contains "data-state=\"invalid\"" r_422_edit;
  Client.assert_html_contains "Title is required." r_422_edit;
  Client.assert_html_contains "aria-invalid=\"true\"" r_422_edit;

  (* 8. Valid HTMX PATCH with subtitle_mode=clear returns 200 partial and clears subtitle *)
  let r_200_clear =
    Client.patch_htmx_form client ~target:"post-edit-panel" update_path
      [
        ("version", "1");
        ("title", "HTMX Updated Title");
        ("subtitle_mode", "clear");
        ("subtitle", "ignored");
        ("body", "Updated via HTMX PATCH.");
      ]
  in
  Client.assert_status 200 r_200_clear;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_200_clear;
  Client.assert_html_contains "Post updated." r_200_clear;
  Client.assert_html_contains "Version: 2" r_200_clear;
  Client.assert_html_contains "Current subtitle: &lt;null&gt;" r_200_clear;

  (* 9. Stale version HTMX PATCH returns 409 partial with reload link and no DOCTYPE *)
  let r_409 =
    Client.patch_htmx_form client ~target:"post-edit-panel" update_path
      [
        ("version", "1");
        ("title", "Stale HTMX Write");
        ("subtitle_mode", "keep");
        ("body", "Stale body");
      ]
  in
  Client.assert_status 409 r_409;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_409;
  Client.assert_html_contains "data-state=\"conflict\"" r_409;
  Client.assert_html_contains "Reload latest version" r_409;

  (* 10. Non-HTMX progressive-enhancement fallback: POST with _method=PATCH and _csrf -> 303 *)
  let csrf_str = Option.get (Client.xsrf_token client) in
  let r_prog =
    Client.post_form client ~with_csrf:false
      ~headers:[ ("Origin", "http://127.0.0.1:8000") ]
      update_path
      [
        ("_csrf", csrf_str);
        ("_method", "PATCH");
        ("version", "2");
        ("title", "Progressive Fallback Title");
        ("subtitle_mode", "set");
        ("subtitle", "Restored Subtitle");
        ("body", "Submitted without JavaScript.");
      ]
  in
  Client.assert_status 303 r_prog;
  Client.assert_header "Location" edit_path r_prog;
  let r_after_prog = Client.follow_redirect client r_prog in
  Client.assert_status 200 r_after_prog;
  Client.assert_html_contains "<!DOCTYPE html>" r_after_prog;
  Client.assert_html_contains "Post updated." r_after_prog;
  Client.assert_html_contains "Version: 3" r_after_prog;
  Client.assert_html_contains "Current subtitle: Restored Subtitle" r_after_prog

let () =
  Alcotest.run "test_posts_htmx"
    [
      ( "htmx_and_progressive_enhancement",
        [
          Alcotest.test_case
            "/html/posts HTMX 200/422/409/419 swaps and POST _method=PATCH \
             fallback"
            `Quick test_htmx_companion_and_progressive_enhancement;
        ] );
    ]
