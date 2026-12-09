(* MIT License. End-to-end Inertia v3 Posts CRUD and JSON API feature tests on SQLite 3 and PostgreSQL 16. *)

module Http = Camavel_http
module Inertia = Camavel_inertia
module Client = Camavel_test.Test_client
module Auth_harness = Camavel_test.Auth_harness
module Ids = Starter_shared.Ids
module Api_paths = Starter_shared.Api_paths
module Web_paths = Starter_shared.Web_paths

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

let count_jobs pool =
  let req =
    Caqti_request.Infix.(
      (Caqti_type.unit ->! Caqti_type.int64) @@ "SELECT COUNT(*) FROM jobs")
  in
  Camavel_db.Query.On_pool.find ~name:"test.count_jobs" pool req ()

let make_env ~sw ~stdenv ~pool =
  let cfg = Camavel.Config.make_test ~asset_version:"test-v1" () in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 stdenv#domain_mgr
  in
  let sessions = Http.Session.Store.in_memory () in
  Camavel.Env.make ~config:cfg ~clock:stdenv#clock ~fs:stdenv#fs
    ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
    ~executor_pool ~db:pool ~sessions ()

let make_handler ?posts_per_page env =
  Starter_app.Application.make_handler ?posts_per_page
    ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
    env

let test_inertia_crud_and_api _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  Starter_test_support.Factories.reset_sequences ();
  let author =
    Starter_test_support.Factories.User_factory.create ~email:"ada@example.com"
      pool
  in
  let other_user =
    Starter_test_support.Factories.User_factory.create ~email:"bob@example.com"
      pool
  in
  let author_principal : Http.Session.Principal.t =
    {
      user_id = author.id;
      email = author.email;
      email_verified_at = author.email_verified_at;
    }
  in
  let other_principal : Http.Session.Principal.t =
    {
      user_id = other_user.id;
      email = other_user.email;
      email_verified_at = other_user.email_verified_at;
    }
  in
  let env = make_env ~sw ~stdenv ~pool in
  let handler = make_handler env in
  let anon_client = Client.make ~sw handler in

  (* 1. Unauthenticated /posts redirects to /login; /api/posts and /api/posts/:id return 401 *)
  let r_unauth = Client.get_route anon_client Web_paths.posts_index () in
  Client.assert_status 302 r_unauth;
  Client.assert_header "Location" "/login" r_unauth;
  Client.assert_status 401
    (Client.get_route anon_client Api_paths.api_posts_index ());
  let r_api_401 =
    Client.get anon_client "/api/posts/01950000-0000-7000-8000-000000000001"
  in
  Client.assert_status 401 r_api_401;

  (* 2. Authenticate via Auth_harness.acting_as and verify empty Posts/Index initial HTML boot *)
  let client =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock:env.clock
         author_principal
  in
  let r_empty = Client.get_route client Web_paths.posts_index () in
  Client.assert_status 200 r_empty;
  Client.assert_header "Vary" "X-Inertia" r_empty;
  Client.assert_html_contains "<div id=\"app\"></div>" r_empty;
  Client.assert_html_contains
    "<script type=\"application/json\" data-page=\"app\">" r_empty;
  let empty_page = Client.assert_inertia_component "Posts/Index" r_empty in
  Alcotest.(check int)
    "empty total_count = 0" 0
    Yojson.Safe.Util.(member "total_count" empty_page.props |> to_int);
  Alcotest.(check bool) "index big_integers true" true empty_page.big_integers;
  Alcotest.(check bool)
    "index preserve_big_integers true" true empty_page.preserve_big_integers;

  (* 3. GET /posts/create renders Posts/Create (not swallowed by /posts/:post_id) *)
  let r_create_page = Client.get_inertia client "/posts/create" in
  Client.assert_status 200 r_create_page;
  ignore (Client.assert_inertia_component "Posts/Create" r_create_page);

  (* 4. Missing CSRF token rejected with 419 *)
  let r_419 =
    Client.post_inertia client ~with_csrf:false "/posts"
      (`Assoc
         [
           ("title", `String "No CSRF");
           ("slug", `String "no-csrf");
           ("subtitle", `Null);
           ("body", `String "Body");
           ("publish_now", `Bool false);
         ])
  in
  Client.assert_status 419 r_419;

  (* 5. Invalid create accumulates all field errors in postCreate error bag *)
  let r_bad_create =
    Client.post_inertia client ~error_bag:"postCreate" "/posts"
      (`Assoc
         [
           ("title", `String "   ");
           ("slug", `String "BAD SLUG!");
           ("subtitle", `String (String.make 185 'a'));
           ("body", `String "");
           ("publish_now", `Bool false);
         ])
  in
  Client.assert_status 302 r_bad_create;
  let r_bad_page =
    Client.follow_redirect client ~as_inertia:true r_bad_create
  in
  Client.assert_status 200 r_bad_page;
  Client.assert_inertia_error ~bag:"postCreate" ~field:"title"
    ~substring:"required" r_bad_page;
  Client.assert_inertia_error ~bag:"postCreate" ~field:"slug"
    ~substring:"lowercase" r_bad_page;
  Client.assert_inertia_error ~bag:"postCreate" ~field:"subtitle"
    ~substring:"180" r_bad_page;
  Client.assert_inertia_error ~bag:"postCreate" ~field:"body"
    ~substring:"required" r_bad_page;

  (* 6. Valid create with publish_now=true inserts post and enqueues job atomically *)
  Alcotest.(check int64) "0 jobs initially" 0L (count_jobs pool);
  let r_store =
    Client.post_inertia client ~error_bag:"postCreate" "/posts"
      (`Assoc
         [
           ("title", `String "Direct-style </script> Post");
           ("slug", `String "direct-style-post");
           ("subtitle", `String "Initial subtitle");
           ("body", `String "Built with Eio.");
           ("publish_now", `Bool true);
         ])
  in
  Client.assert_status 302 r_store;
  Alcotest.(check int64) "1 job enqueued atomically" 1L (count_jobs pool);
  let r_edit = Client.follow_redirect client ~as_inertia:true r_store in
  Client.assert_status 200 r_edit;
  let edit_page = Client.assert_inertia_component "Posts/Edit" r_edit in
  Client.assert_inertia_flash ~key:"success" ~expected:"Post created." r_edit;
  let post_id_str =
    Yojson.Safe.Util.(member "post" edit_page.props |> member "id" |> to_string)
  in
  let update_url =
    Yojson.Safe.Util.(member "update_url" edit_page.props |> to_string)
  in
  Alcotest.(check int)
    "initial version = 1" 1
    Yojson.Safe.Util.(
      member "post" edit_page.props |> member "version" |> to_int);
  Alcotest.(check string)
    "initial revision_seq = 2^53 + 1" "9007199254740993"
    Yojson.Safe.Util.(
      member "post" edit_page.props
      |> member "revision_seq" |> member "$bigint" |> to_string);

  (* 7. Duplicate slug caught by Tx.on_unique -> postCreate slug error *)
  let r_dup =
    Client.post_inertia client ~error_bag:"postCreate" "/posts"
      (`Assoc
         [
           ("title", `String "Another Post");
           ("slug", `String "direct-style-post");
           ("subtitle", `Null);
           ("body", `String "Body");
           ("publish_now", `Bool false);
         ])
  in
  Client.assert_status 302 r_dup;
  let r_dup_page = Client.follow_redirect client ~as_inertia:true r_dup in
  Client.assert_inertia_error ~bag:"postCreate" ~field:"slug"
    ~substring:"already taken" r_dup_page;

  (* 8. 3-state Patch.t Keep: omit subtitle -> subtitle stays "Initial subtitle", version 1 -> 2 *)
  let r_keep =
    Client.patch_inertia client ~error_bag:"postEdit" update_url
      (`Assoc [ ("title", `String "Updated Title"); ("version", `Int 1) ])
  in
  Client.assert_status 303 r_keep;
  let r_after_keep = Client.follow_redirect client ~as_inertia:true r_keep in
  let page_keep = Client.assert_inertia_component "Posts/Edit" r_after_keep in
  Client.assert_inertia_flash ~key:"success" ~expected:"Post updated."
    r_after_keep;
  Alcotest.(check string)
    "Patch.Keep preserved subtitle" "Initial subtitle"
    Yojson.Safe.Util.(
      member "post" page_keep.props |> member "subtitle" |> to_string);
  Alcotest.(check int)
    "version incremented to 2" 2
    Yojson.Safe.Util.(
      member "post" page_keep.props |> member "version" |> to_int);
  Alcotest.(check int64) "2 jobs enqueued total" 2L (count_jobs pool);

  (* 9. 3-state Patch.t Clear: subtitle = null -> subtitle becomes null, version 2 -> 3 *)
  let r_clear =
    Client.patch_inertia client ~error_bag:"postEdit" update_url
      (`Assoc [ ("subtitle", `Null); ("version", `Int 2) ])
  in
  Client.assert_status 303 r_clear;
  let r_after_clear = Client.follow_redirect client ~as_inertia:true r_clear in
  let page_clear = Client.assert_inertia_component "Posts/Edit" r_after_clear in
  Alcotest.(check bool)
    "Patch.Clear nulled subtitle" true
    Yojson.Safe.Util.(
      member "post" page_clear.props |> member "subtitle" = `Null);
  Alcotest.(check int)
    "version incremented to 3" 3
    Yojson.Safe.Util.(
      member "post" page_clear.props |> member "version" |> to_int);

  (* 10. 3-state Patch.t Set: subtitle = "New sub" -> set, version 3 -> 4 *)
  let r_set =
    Client.patch_inertia client ~error_bag:"postEdit" update_url
      (`Assoc [ ("subtitle", `String "New sub"); ("version", `Int 3) ])
  in
  Client.assert_status 303 r_set;
  let r_after_set = Client.follow_redirect client ~as_inertia:true r_set in
  let page_set = Client.assert_inertia_component "Posts/Edit" r_after_set in
  Alcotest.(check string)
    "Patch.Set set subtitle" "New sub"
    Yojson.Safe.Util.(
      member "post" page_set.props |> member "subtitle" |> to_string);
  Alcotest.(check int)
    "version incremented to 4" 4
    Yojson.Safe.Util.(
      member "post" page_set.props |> member "version" |> to_int);

  (* 11. Cannot clear required title -> 303 with postEdit.title error *)
  let r_clear_req =
    Client.patch_inertia client ~error_bag:"postEdit" update_url
      (`Assoc [ ("title", `Null); ("version", `Int 4) ])
  in
  Client.assert_status 303 r_clear_req;
  let r_clear_req_page =
    Client.follow_redirect client ~as_inertia:true r_clear_req
  in
  Client.assert_inertia_error ~bag:"postEdit" ~field:"title"
    ~substring:"cannot be cleared" r_clear_req_page;

  (* 12. Stale optimistic version conflict -> 303 with postEdit.version error; DB untouched *)
  let jobs_before_conflict = count_jobs pool in
  let r_conflict =
    Client.patch_inertia client ~error_bag:"postEdit" update_url
      (`Assoc [ ("title", `String "Stale Write"); ("version", `Int 1) ])
  in
  Client.assert_status 303 r_conflict;
  let r_conflict_page =
    Client.follow_redirect client ~as_inertia:true r_conflict
  in
  Client.assert_inertia_error ~bag:"postEdit" ~field:"version"
    ~substring:"updated elsewhere" r_conflict_page;
  Alcotest.(check int64)
    "conflict did not enqueue job" jobs_before_conflict (count_jobs pool);
  let pid = Result.get_ok (Ids.Post_id.of_string post_id_str) in
  let stored = Option.get (Starter_app.Models.Publishing.find_post pool pid) in
  Alcotest.(check string)
    "DB title untouched" "Updated Title"
    (Starter_app.Domain.Posts.Post_title.to_string stored.title);
  Alcotest.(check int32)
    "DB version still 4" 4l
    (Ids.Int32_count.to_int32 stored.version);

  (* 13. 409 Conflict on X-Inertia-Version mismatch *)
  let r_409 = Client.get_inertia client ~version:"stale-ver" "/posts" in
  Client.assert_status 409 r_409;
  Client.assert_header "X-Inertia-Location" "/posts" r_409;
  Client.assert_header "Vary" "X-Inertia" r_409;

  (* 14. GET /api/posts and GET /api/posts/:post_id enforce Post_policy.view *)
  let r_api_index = Client.get_route client Api_paths.api_posts_index () in
  Client.assert_status 200 r_api_index;
  let idx_json = Yojson.Safe.from_string r_api_index.body in
  Alcotest.(check int)
    "GET /api/posts lists 1 visible published post" 1
    Yojson.Safe.Util.(member "total_count" idx_json |> to_int);

  let r_api_ok = Client.get_route client Api_paths.api_posts_show pid in
  Client.assert_status 200 r_api_ok;
  let api_json = Yojson.Safe.from_string r_api_ok.body in
  Alcotest.(check string)
    "API revision_seq = 2^53 + 4" "9007199254740996"
    Yojson.Safe.Util.(
      member "revision_seq" api_json |> member "$bigint" |> to_string);
  let r_api_404 =
    Client.get client "/api/posts/01950000-0000-7000-8000-000000009999"
  in
  Client.assert_status 404 r_api_404;

  (* Non-author teammate can view published post via GET /api/posts/:id (200),
     but receives 403 on another author's unpublished draft post *)
  let other_client =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock:env.clock
         other_principal
  in
  let r_teammate_pub =
    Client.get_route other_client Api_paths.api_posts_show pid
  in
  Client.assert_status 200 r_teammate_pub;

  let draft_post =
    Starter_test_support.Factories.Post_factory.create ~author_id:author.id
      ~slug:"private-author-draft" ~title:"Author Draft" ~status:`Draft pool
  in
  let r_teammate_draft =
    Client.get_route other_client Api_paths.api_posts_show draft_post.id
  in
  Client.assert_status 403 r_teammate_draft;
  let r_teammate_list =
    Client.get_route other_client Api_paths.api_posts_index ()
  in
  Client.assert_status 200 r_teammate_list;
  Alcotest.(check int)
    "GET /api/posts hides other author's draft from teammate" 1
    Yojson.Safe.Util.(
      Yojson.Safe.from_string r_teammate_list.body
      |> member "total_count" |> to_int);
  let r_teammate_inertia =
    Client.get_route_inertia other_client Web_paths.posts_index ()
  in
  Client.assert_status 200 r_teammate_inertia;
  let teammate_index =
    Client.assert_inertia_component "Posts/Index" r_teammate_inertia
  in
  let teammate_titles =
    Yojson.Safe.Util.(
      member "posts" teammate_index.props
      |> to_list
      |> List.map (fun post -> member "title" post |> to_string))
  in
  Alcotest.(check bool)
    "Inertia index hides other author's draft from teammate" false
    (List.mem "Author Draft" teammate_titles);

  (* 15. POSTS_PER_PAGE limits GET /posts and GET /api/posts *)
  ignore
    (Starter_test_support.Factories.Post_factory.create ~author_id:author.id
       ~slug:"extra-post-1" ~title:"Extra 1"
       ~status:(`Published "2026-12-05T12:00:00Z") pool);
  ignore
    (Starter_test_support.Factories.Post_factory.create ~author_id:author.id
       ~slug:"extra-post-2" ~title:"Extra 2"
       ~status:(`Published "2026-12-05T13:00:00Z") pool);
  let limited_handler = make_handler ~posts_per_page:2 env in
  let limited_client =
    Client.make ~sw limited_handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock:env.clock
         author_principal
  in
  let r_lim =
    Client.get_route_inertia limited_client Web_paths.posts_index ()
  in
  let lim_page = Client.assert_inertia_component "Posts/Index" r_lim in
  Alcotest.(check int)
    "POSTS_PER_PAGE=2 caps Inertia index to 2 posts" 2
    Yojson.Safe.Util.(member "posts" lim_page.props |> to_list |> List.length);
  let r_lim_api =
    Client.get_route limited_client Api_paths.api_posts_index ()
  in
  Client.assert_status 200 r_lim_api;
  Alcotest.(check int)
    "POSTS_PER_PAGE=2 caps GET /api/posts to 2 posts" 2
    Yojson.Safe.Util.(
      Yojson.Safe.from_string r_lim_api.body |> member "total_count" |> to_int)

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_posts_inertia"
    [
      ( "inertia_and_api_crud",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "full Inertia v3 CRUD, 3-state Patch, optimistic lock, jobs, CSRF, \
           POSTS_PER_PAGE, and JSON API"
          test_inertia_crud_and_api );
    ]
