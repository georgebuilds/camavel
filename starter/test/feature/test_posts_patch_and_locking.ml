(* MIT License. Dual-dialect 3-state Patch, optimistic lock races, 409 responses, and conflict rebase journey tests. *)

module Http = Camavel_http
module Inertia = Camavel_inertia
module Client = Camavel_test.Test_client
module D = Starter_app.Domain
module Ids = Starter_shared.Ids
module Patch = Camavel_shared.Patch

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

let make_env ~sw ~stdenv ~pool =
  let cfg = Camavel.Config.make_test ~asset_version:"test-v1" () in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 stdenv#domain_mgr
  in
  let sessions = Http.Session.Store.in_memory () in
  Camavel.Env.make ~config:cfg ~clock:stdenv#clock ~fs:stdenv#fs
    ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
    ~executor_pool ~db:pool ~sessions ()

let make_authenticated_client ~sw env ~principal =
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
            Http.Response.redirect ~status:Http.Status.found "/posts"
            |> Http.Response.add_set_cookie
                 (Http.Session.cookie_header
                    ~cookie_name:env.sessions.cookie_name
                    ~max_age_s:env.sessions.ttl_s ~secure:false raw_cookie)
            |> Http.Response.add_set_cookie
                 (Http.Csrf.xsrf_cookie_header ~secure:false session))
    | _ -> app_handler req
  in
  let client = Client.make ~sw wrapped in
  let r_login = Client.get client "/__test/login" in
  Client.assert_status 302 r_login;
  client

let setup_author_and_post pool =
  Starter_test_support.Factories.reset_sequences ();
  let author =
    Starter_test_support.Factories.User_factory.create ~email:"ada@example.com"
      pool
  in
  let post =
    Starter_test_support.Factories.Post_factory.create ~author_id:author.id
      ~slug:"patch-lock-post" ~title:"Initial Title"
      ~subtitle:(Some "Original Subtitle") ~body:"Initial body text." pool
  in
  let principal : Http.Session.Principal.t =
    {
      user_id = author.id;
      email = author.email;
      email_verified_at = author.email_verified_at;
    }
  in
  (principal, post)

(* Three-state Patch: Set "Deck A" -> Keep (stays "Deck A") -> Clear (becomes NULL) -> Keep (stays NULL)
   across JSON API, Inertia, and HTMX forms on both SQLite 3 and PostgreSQL 16 *)
let test_three_state_patch _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let principal, post = setup_author_and_post pool in
  let env = make_env ~sw ~stdenv ~pool in
  let client = make_authenticated_client ~sw env ~principal in
  let pid_str = Ids.Post_id.to_string post.id in
  let api_url = "/api/posts/" ^ pid_str in
  let inertia_url = "/posts/" ^ pid_str in
  let htmx_url = "/html/posts/" ^ pid_str in

  (* 1. JSON API: Set subtitle = "Deck A" (title/slug/body Keep) -> v2 *)
  let r1 =
    Client.patch_json client api_url
      (`Assoc [ ("subtitle", `String "Deck A"); ("version", `Int 1) ])
  in
  Client.assert_status 200 r1;
  let j1 = Yojson.Safe.from_string r1.body in
  Alcotest.(check string)
    "API Set subtitle -> Deck A" "Deck A"
    Yojson.Safe.Util.(member "subtitle" j1 |> to_string);
  Alcotest.(check string)
    "API untouched title preserved" "Initial Title"
    Yojson.Safe.Util.(member "title" j1 |> to_string);
  Alcotest.(check int)
    "version -> 2" 2
    Yojson.Safe.Util.(member "version" j1 |> to_int);

  (* 2. Inertia: Keep subtitle (omitted), Set title -> subtitle stays "Deck A", v3 *)
  let r2 =
    Client.patch_inertia client ~error_bag:"postEdit" inertia_url
      (`Assoc [ ("title", `String "Keep Sub Title"); ("version", `Int 2) ])
  in
  Client.assert_status 303 r2;
  let p2 = Option.get (Starter_app.Models.Publishing.find_post pool post.id) in
  Alcotest.(check (option string))
    "Inertia Keep preserved Deck A" (Some "Deck A")
    (Option.map D.Posts.Post_subtitle.to_string p2.subtitle);
  Alcotest.(check string)
    "Inertia Set updated title" "Keep Sub Title"
    (D.Posts.Post_title.to_string p2.title);
  Alcotest.(check int32) "version -> 3" 3l (Ids.Int32_count.to_int32 p2.version);

  (* 3. HTMX: Clear subtitle (subtitle_mode=clear) -> SQL NULL, v4 *)
  let r3 =
    Client.patch_htmx_form client ~target:"post-edit-panel" htmx_url
      [ ("version", "3"); ("subtitle_mode", "clear"); ("subtitle", "ignored") ]
  in
  Client.assert_status 200 r3;
  let p3 = Option.get (Starter_app.Models.Publishing.find_post pool post.id) in
  Alcotest.(check (option string))
    "HTMX Clear set subtitle to NULL" None
    (Option.map D.Posts.Post_subtitle.to_string p3.subtitle);
  Alcotest.(check string)
    "HTMX Clear preserved title" "Keep Sub Title"
    (D.Posts.Post_title.to_string p3.title);
  Alcotest.(check int32) "version -> 4" 4l (Ids.Int32_count.to_int32 p3.version);

  (* 4. JSON API: Keep subtitle (omitted), Set body -> subtitle stays NULL, v5 *)
  let r4 =
    Client.patch_json client api_url
      (`Assoc [ ("body", `String "Body after null."); ("version", `Int 4) ])
  in
  Client.assert_status 200 r4;
  let j4 = Yojson.Safe.from_string r4.body in
  Alcotest.(check bool)
    "API Keep kept subtitle NULL" true
    Yojson.Safe.Util.(member "subtitle" j4 = `Null);
  Alcotest.(check string)
    "API Set updated body" "Body after null."
    Yojson.Safe.Util.(member "body" j4 |> to_string);
  Alcotest.(check int)
    "version -> 5" 5
    Yojson.Safe.Util.(member "version" j4 |> to_int);

  (* 5. JSON API: Clear on required field returns 422 validation_failed *)
  let r_bad =
    Client.patch_json client api_url
      (`Assoc [ ("title", `Null); ("version", `Int 5) ])
  in
  Client.assert_status 422 r_bad;
  let j_bad = Yojson.Safe.from_string r_bad.body in
  Alcotest.(check string)
    "422 validation_failed" "validation_failed"
    Yojson.Safe.Util.(member "error" j_bad |> to_string)

(* Optimistic lock race: race two concurrent updates from version = 1; exactly 1 commits at v2 + 1 job,
   and 1 rolls back with Version_conflict and 0 extra jobs *)
let test_optimistic_lock_race _dialect pool =
  Eio_main.run @@ fun _stdenv ->
  let _principal, post = setup_author_and_post pool in
  Alcotest.(check int64) "0 jobs before race" 0L (count_jobs pool);
  let v1 = must_ok (Ids.Int32_count.of_int 1) in
  let make_patch new_title : D.Posts.validated_patch =
    {
      title = Patch.Set (must_ok (D.Posts.Post_title.parse new_title));
      slug = Patch.Keep;
      subtitle = Patch.Keep;
      body = Patch.Keep;
      expected_version = v1;
    }
  in
  let attempt label =
    Camavel_db.Tx.transaction pool (fun tx ->
        match
          Starter_app.Models.Publishing.update_post_tx tx
            ~now_iso:"2026-12-05T11:00:00Z" ~post_id:post.id (make_patch label)
        with
        | Ok updated ->
            ignore
              (Camavel_db.Jobs.enqueue tx
                 Starter_app.Jobs.Notify_post_published.spec
                 {
                   post_id = updated.id;
                   author_id = updated.author_id;
                   version = Ids.Int32_count.to_int32 updated.version;
                 });
            Ok updated
        | Error err -> Error err)
  in
  let r1, r2 =
    Eio.Fiber.pair
      (fun () -> attempt "Fiber A Winner")
      (fun () -> attempt "Fiber B Winner")
  in
  let wins, conflicts =
    List.fold_left
      (fun (ws, cs) -> function
        | Ok p -> (p :: ws, cs)
        | Error (`Version_conflict c) -> (ws, c :: cs)
        | Error _ -> Alcotest.fail "Unexpected non-conflict error in lock race")
      ([], []) [ r1; r2 ]
  in
  Alcotest.(check int) "exactly 1 commit" 1 (List.length wins);
  Alcotest.(check int) "exactly 1 Version_conflict" 1 (List.length conflicts);
  let winner = List.hd wins in
  let conflict = List.hd conflicts in
  Alcotest.(check int32)
    "winner version = 2" 2l
    (Ids.Int32_count.to_int32 winner.version);
  Alcotest.(check int32)
    "conflict expected_version = 1" 1l
    (Ids.Int32_count.to_int32 conflict.expected_version);
  Alcotest.(check int32)
    "conflict actual_version = 2" 2l
    (Ids.Int32_count.to_int32 conflict.actual_version);
  Alcotest.(check int64) "exactly 1 job enqueued" 1L (count_jobs pool)

(* Conflict responses: verify stale-version responses across API 409 JSON, Inertia 303 + flash.conflict,
   and HTMX 409 fragment with HX-Reswap: outerHTML *)
let test_conflict_responses _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let principal, post = setup_author_and_post pool in
  let env = make_env ~sw ~stdenv ~pool in
  let client = make_authenticated_client ~sw env ~principal in
  let pid_str = Ids.Post_id.to_string post.id in
  let api_url = "/api/posts/" ^ pid_str in
  let inertia_url = "/posts/" ^ pid_str in
  let htmx_url = "/html/posts/" ^ pid_str in

  (* Advance post from v1 to v2 *)
  let r_bump =
    Client.patch_json client api_url
      (`Assoc [ ("subtitle", `Null); ("version", `Int 1) ])
  in
  Client.assert_status 200 r_bump;

  (* 1. API /api/posts/:post_id -> 409 Conflict JSON with expectedVersion, actualVersion, latest *)
  let r_api_409 =
    Client.patch_json client api_url
      (`Assoc [ ("title", `String "Stale API Title"); ("version", `Int 1) ])
  in
  Client.assert_status 409 r_api_409;
  let j409 = Yojson.Safe.from_string r_api_409.body in
  Alcotest.(check string)
    "API error = version_conflict" "version_conflict"
    Yojson.Safe.Util.(member "error" j409 |> to_string);
  Alcotest.(check int)
    "API expectedVersion = 1" 1
    Yojson.Safe.Util.(member "expectedVersion" j409 |> to_int);
  Alcotest.(check int)
    "API actualVersion = 2" 2
    Yojson.Safe.Util.(member "actualVersion" j409 |> to_int);
  Alcotest.(check int)
    "API latest.version = 2" 2
    Yojson.Safe.Util.(member "latest" j409 |> member "version" |> to_int);
  Alcotest.(check bool)
    "API latest.subtitle = null" true
    Yojson.Safe.Util.(member "latest" j409 |> member "subtitle" = `Null);

  (* 2. Inertia /posts/:post_id -> 303 See Other with postEdit.version + top-level flash.conflict *)
  let r_inertia_303 =
    Client.patch_inertia client ~error_bag:"postEdit" inertia_url
      (`Assoc [ ("title", `String "Stale Inertia Title"); ("version", `Int 1) ])
  in
  Client.assert_status 303 r_inertia_303;
  let r_inertia_edit =
    Client.follow_redirect client ~as_inertia:true r_inertia_303
  in
  Client.assert_status 200 r_inertia_edit;
  Client.assert_inertia_error ~bag:"postEdit" ~field:"version"
    ~substring:"updated elsewhere" r_inertia_edit;
  let page = Client.assert_inertia_component "Posts/Edit" r_inertia_edit in
  let conflict_flash =
    match page.flash with
    | Some f -> Yojson.Safe.Util.member "conflict" f
    | None -> Alcotest.fail "Expected top-level flash.conflict on Inertia page"
  in
  Alcotest.(check string)
    "flash.conflict.resource = post" "post"
    Yojson.Safe.Util.(member "resource" conflict_flash |> to_string);
  Alcotest.(check string)
    "flash.conflict.id matches post_id" pid_str
    Yojson.Safe.Util.(member "id" conflict_flash |> to_string);
  Alcotest.(check int)
    "flash.conflict.expectedVersion = 1" 1
    Yojson.Safe.Util.(member "expectedVersion" conflict_flash |> to_int);
  Alcotest.(check int)
    "flash.conflict.actualVersion = 2" 2
    Yojson.Safe.Util.(member "actualVersion" conflict_flash |> to_int);

  (* 3. HTMX /html/posts/:post_id -> 409 HTML fragment with HX-Reswap: outerHTML *)
  let r_htmx_409 =
    Client.patch_htmx_form client ~target:"post-edit-panel" htmx_url
      [
        ("version", "1");
        ("title", "Stale HTMX Title");
        ("subtitle_mode", "keep");
      ]
  in
  Client.assert_status 409 r_htmx_409;
  Client.assert_header "HX-Reswap" "outerHTML" r_htmx_409;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_htmx_409;
  Client.assert_html_contains "data-state=\"conflict\"" r_htmx_409;
  Client.assert_html_contains "Version: 2" r_htmx_409

(* End-to-end two-tab conflict rebase journey:
   Tab A clears subtitle (v1 -> v2);
   Tab B submits stale title edit (v1, subtitle Keep) -> gets conflict state;
   Tab B rebases onto v2 -> commits v3 with Tab B's title while preserving Tab A's NULL subtitle *)
let test_conflict_rebase_journey _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let principal, post = setup_author_and_post pool in
  let env = make_env ~sw ~stdenv ~pool in
  let tab_a = make_authenticated_client ~sw env ~principal in
  let tab_b = make_authenticated_client ~sw env ~principal in
  let pid_str = Ids.Post_id.to_string post.id in
  let edit_url = "/posts/" ^ pid_str ^ "/edit" in
  let update_url = "/posts/" ^ pid_str in
  let api_url = "/api/posts/" ^ pid_str in

  (* Both tabs load v1 *)
  let pa0 =
    Client.assert_inertia_component "Posts/Edit"
      (Client.get_inertia tab_a edit_url)
  in
  let pb0 =
    Client.assert_inertia_component "Posts/Edit"
      (Client.get_inertia tab_b edit_url)
  in
  Alcotest.(check int)
    "Tab A sees v1" 1
    Yojson.Safe.Util.(member "post" pa0.props |> member "version" |> to_int);
  Alcotest.(check int)
    "Tab B sees v1" 1
    Yojson.Safe.Util.(member "post" pb0.props |> member "version" |> to_int);

  (* Tab A clears subtitle -> v2 *)
  let r_a =
    Client.patch_inertia tab_a ~error_bag:"postEdit" update_url
      (`Assoc [ ("subtitle", `Null); ("version", `Int 1) ])
  in
  Client.assert_status 303 r_a;
  let r_a_edit = Client.follow_redirect tab_a ~as_inertia:true r_a in
  let pa1 = Client.assert_inertia_component "Posts/Edit" r_a_edit in
  Alcotest.(check int)
    "Tab A moved post to v2" 2
    Yojson.Safe.Util.(member "post" pa1.props |> member "version" |> to_int);
  Alcotest.(check bool)
    "Tab A cleared subtitle to null" true
    Yojson.Safe.Util.(member "post" pa1.props |> member "subtitle" = `Null);

  (* Tab B submits stale title edit at v1 with subtitle omitted (Keep) *)
  let r_b_conflict =
    Client.patch_inertia tab_b ~error_bag:"postEdit" update_url
      (`Assoc [ ("title", `String "Rebased Tab B Title"); ("version", `Int 1) ])
  in
  Client.assert_status 303 r_b_conflict;
  let r_b_page = Client.follow_redirect tab_b ~as_inertia:true r_b_conflict in
  let pb1 = Client.assert_inertia_component "Posts/Edit" r_b_page in
  let next_version =
    match pb1.flash with
    | Some f ->
        Yojson.Safe.Util.(
          member "conflict" f |> member "actualVersion" |> to_int)
    | None -> Alcotest.fail "Expected conflict flash on Tab B"
  in
  Alcotest.(check int) "Tab B conflict actualVersion = 2" 2 next_version;

  (* Tab B rebases onto v2 (subtitle still omitted = Keep) -> commits v3 *)
  let r_b_rebase =
    Client.patch_inertia tab_b ~error_bag:"postEdit" update_url
      (`Assoc
         [
           ("title", `String "Rebased Tab B Title");
           ("version", `Int next_version);
         ])
  in
  Client.assert_status 303 r_b_rebase;
  let r_b_final = Client.follow_redirect tab_b ~as_inertia:true r_b_rebase in
  let pb2 = Client.assert_inertia_component "Posts/Edit" r_b_final in
  Client.assert_inertia_flash ~key:"success" ~expected:"Post updated." r_b_final;
  Alcotest.(check int)
    "Rebased post at v3" 3
    Yojson.Safe.Util.(member "post" pb2.props |> member "version" |> to_int);
  Alcotest.(check string)
    "Tab B title persisted" "Rebased Tab B Title"
    Yojson.Safe.Util.(member "post" pb2.props |> member "title" |> to_string);
  Alcotest.(check bool)
    "Tab A NULL subtitle preserved after Tab B rebase" true
    Yojson.Safe.Util.(member "post" pb2.props |> member "subtitle" = `Null);

  (* Confirm via GET /api/posts/:post_id *)
  let r_api = Client.get tab_b api_url in
  Client.assert_status 200 r_api;
  let j_api = Yojson.Safe.from_string r_api.body in
  Alcotest.(check int)
    "API version = 3" 3
    Yojson.Safe.Util.(member "version" j_api |> to_int);
  Alcotest.(check string)
    "API title = Rebased Tab B Title" "Rebased Tab B Title"
    Yojson.Safe.Util.(member "title" j_api |> to_string);
  Alcotest.(check bool)
    "API subtitle = null" true
    Yojson.Safe.Util.(member "subtitle" j_api = `Null)

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_posts_patch_and_locking"
    [
      ( "Three_state_patch",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "3-state Patch Set/Keep/Clear/Keep across API, Inertia, and HTMX"
          test_three_state_patch );
      ( "Optimistic_lock_race",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "concurrent optimistic lock race commits 1 winner and rolls back \
           conflict without enqueuing jobs"
          test_optimistic_lock_race );
      ( "Conflict_responses",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "stale version returns 409 JSON, Inertia 303 + flash.conflict, and \
           HTMX 409 + HX-Reswap"
          test_conflict_responses );
      ( "Conflict_rebase_journey",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "Tab A Clear subtitle -> Tab B conflict -> Tab B rebase preserves \
           NULL subtitle at v3"
          test_conflict_rebase_journey );
    ]
