(* MIT License. Dual-dialect SQLite 3 and PostgreSQL 16 Changelog Melange pilot feature suite. *)

module Http = Camavel_http
module Inertia = Camavel_inertia
module Client = Camavel_test.Test_client
module Auth_harness = Camavel_test.Auth_harness
module Patch = Camavel_shared.Patch
module Ids = Camavel_shared.Ids
module Releases_contract = Changelog_shared.Releases_contract
module Web_paths = Changelog_shared.Web_paths
module Api_paths = Changelog_shared.Api_paths

let migrations_dir () =
  let candidates =
    [
      "../../database/migrations";
      "../database/migrations";
      "database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate database/migrations"

let count_jobs pool =
  let req =
    Caqti_request.Infix.(
      (Caqti_type.unit ->! Caqti_type.int64) @@ "SELECT COUNT(*) FROM jobs")
  in
  Camavel_db.Query.On_pool.find ~name:"changelog_test.count_jobs" pool req ()

let make_env ~sw ~stdenv ~pool =
  let cfg = Camavel.Config.make_test ~asset_version:"changelog-test-v1" () in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 stdenv#domain_mgr
  in
  let sessions = Http.Session.Store.in_memory () in
  Camavel.Env.make ~config:cfg ~clock:stdenv#clock ~fs:stdenv#fs
    ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
    ~executor_pool ~db:pool ~sessions ()

let make_handler env =
  Changelog_app.Application.make_handler
    ~inertia_assets:
      (Inertia.Vite.test_stub ~asset_version:"changelog-test-v1" ())
    env

let principal_of_user (u : Changelog_app.Models.Accounts.user) :
    Http.Session.Principal.t =
  { user_id = u.id; email = u.email; email_verified_at = u.email_verified_at }

let test_contract_roundtrip () =
  let id =
    Result.get_ok
      (Releases_contract.Release_id.of_string
         "01939b54-7c20-7000-8000-000000000201")
  in
  let ch_id =
    Result.get_ok
      (Releases_contract.Channel_id.of_string
         "01939b54-7c20-7000-8000-000000000040")
  in
  let dto : Releases_contract.release_dto =
    {
      id;
      channel_id = ch_id;
      channel_slug = "stable";
      semver_tag = "v0.2.0";
      title = "Direct Contract Release";
      breaking_notes = Some "Drop old flags";
      highlights_md = "- Fast boot";
      state = Published;
      view_count = 9007199254740995L;
      version = Ids.Int32_count.one;
      published_at = Some "2026-12-01T00:00:00Z";
    }
  in
  let encoded = Http.Contract_yojson.encode Releases_contract.release_dto dto in
  match Http.Contract_yojson.decode Releases_contract.release_dto encoded with
  | Error errs ->
      Alcotest.fail
        (Printf.sprintf "Contract decode failed (%d errors)" (List.length errs))
  | Ok decoded ->
      Alcotest.(check int64)
        "64-bit view_count preserved above 2^53-1" 9007199254740995L
        decoded.view_count;
      Alcotest.(check string)
        "semver_tag roundtrips" "v0.2.0" decoded.semver_tag

let test_changelog_end_to_end _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  Changelog_test_support.Factories.reset_sequences ();
  let env = make_env ~sw ~stdenv ~pool in
  let handler = make_handler env in

  let maint_a =
    Changelog_test_support.Factories.User_factory.create
      ~email:"maint@stable.test" pool
  in
  let editor_a =
    Changelog_test_support.Factories.User_factory.create
      ~email:"editor@stable.test" pool
  in
  let outsider =
    Changelog_test_support.Factories.User_factory.create
      ~email:"other@nightly.test" pool
  in

  let stable_id =
    Changelog_app.Models.Changelog.new_channel_id ~clock:env.clock ()
  in
  let nightly_id =
    Changelog_app.Models.Changelog.new_channel_id ~clock:env.clock ()
  in
  ignore
    (Camavel_db.Tx.transaction pool (fun tx ->
         let stable =
           Changelog_app.Models.Changelog.create_channel_tx tx ~id:stable_id
             ~slug:"stable" ~name:"Stable Channel"
         in
         let nightly =
           Changelog_app.Models.Changelog.create_channel_tx tx ~id:nightly_id
             ~slug:"nightly" ~name:"Nightly Channel"
         in
         Changelog_app.Models.Changelog.add_membership_tx tx
           ~channel_id:stable.id ~user_id:maint_a.id
           ~role:Releases_contract.Maintainer;
         Changelog_app.Models.Changelog.add_membership_tx tx
           ~channel_id:stable.id ~user_id:editor_a.id
           ~role:Releases_contract.Editor;
         Changelog_app.Models.Changelog.add_membership_tx tx
           ~channel_id:nightly.id ~user_id:outsider.id
           ~role:Releases_contract.Maintainer;
         Ok ()));

  let anon = Client.make ~sw handler in
  let maint_client =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock:env.clock
         (principal_of_user maint_a)
  in
  let editor_client =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock:env.clock
         (principal_of_user editor_a)
  in
  let outsider_client =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock:env.clock
         (principal_of_user outsider)
  in

  (* 1. Unauthenticated /releases redirects and /api/releases returns 401 *)
  let r_unauth = Client.get_route anon Web_paths.releases_index () in
  Client.assert_status 302 r_unauth;
  Client.assert_status 401
    (Client.get_route anon Api_paths.api_releases_index ());

  (* 2. Authenticated authoring creates a draft release with 64-bit view_count *)
  let r_store =
    Client.post_inertia maint_client ~error_bag:"releaseCreate" "/releases"
      (`Assoc
         [
           ("channel_slug", `String "stable");
           ("semver_tag", `String "v0.2.0");
           ("title", `String "Direct Melange Contracts");
           ("highlights_md", `String "- Direct contract imports");
           ("breaking_notes", `String "Old config key removed.");
         ])
  in
  Client.assert_status 302 r_store;
  let edit_path =
    match
      List.find_map
        (fun (k, v) ->
          if String.equal (String.lowercase_ascii k) "location" then Some v
          else None)
        r_store.headers
    with
    | Some l -> l
    | None -> Alcotest.fail "Missing Location after release store"
  in
  let parts = String.split_on_char '/' edit_path in
  let release_id_str = List.nth parts 2 in
  let release_id =
    Result.get_ok (Releases_contract.Release_id.of_string release_id_str)
  in

  let r_edit = Client.get_inertia maint_client edit_path in
  Client.assert_status 200 r_edit;
  let edit_page = Client.assert_inertia_component "Releases/Edit" r_edit in
  let vc_json =
    Yojson.Safe.Util.(member "release" edit_page.props |> member "view_count")
  in
  Alcotest.(check string)
    "view_count preserved as $bigint above 2^53-1" "9007199254740995"
    Yojson.Safe.Util.(member "$bigint" vc_json |> to_string);

  (* 3. Release_policy denies cross-channel outsider (403) and denies Editor publish (403) *)
  Client.assert_status 403
    (Client.get outsider_client
       (Printf.sprintf "/api/releases/%s" release_id_str));
  Client.assert_status 403
    (Client.patch_json editor_client
       (Printf.sprintf "/api/releases/%s" release_id_str)
       (`Assoc [ ("state", `String "published"); ("version", `Int 1) ]));

  (* 4. 3-state Patch.t clearing of breaking_notes + publishing enqueues Release_published_mail *)
  Alcotest.(check int64) "0 jobs before publish" 0L (count_jobs pool);
  let r_patch =
    Client.patch_json maint_client
      (Printf.sprintf "/api/releases/%s" release_id_str)
      (`Assoc
         [
           ("breaking_notes", `Null);
           ("state", `String "published");
           ("version", `Int 1);
         ])
  in
  Client.assert_status 200 r_patch;
  let patched = Yojson.Safe.from_string r_patch.body in
  Alcotest.(check int)
    "version bumped to 2" 2
    Yojson.Safe.Util.(member "version" patched |> to_int);
  Alcotest.(check bool)
    "breaking_notes cleared to null" true
    (Yojson.Safe.Util.member "breaking_notes" patched = `Null);
  Alcotest.(check string)
    "state transitioned to published" "published"
    Yojson.Safe.Util.(member "state" patched |> member "kind" |> to_string);
  Alcotest.(check int64)
    "Release_published_mail enqueued transactionally" 1L (count_jobs pool);

  (* 5. Optimistic version conflict on API returns 409 with currentVersion and latest *)
  let r_409 =
    Client.patch_json maint_client
      (Printf.sprintf "/api/releases/%s" release_id_str)
      (`Assoc
         [ ("title", `String "Stale overwrite attempt"); ("version", `Int 1) ])
  in
  Client.assert_status 409 r_409;
  let conflict_json = Yojson.Safe.from_string r_409.body in
  Alcotest.(check string)
    "409 error code is version_conflict" "version_conflict"
    Yojson.Safe.Util.(member "error" conflict_json |> to_string);
  Alcotest.(check int)
    "409 reports currentVersion 2" 2
    Yojson.Safe.Util.(member "currentVersion" conflict_json |> to_int);
  Alcotest.(check string)
    "original title not silently overwritten" "Direct Melange Contracts"
    Yojson.Safe.Util.(
      member "latest" conflict_json |> member "title" |> to_string);

  (* 6. Optimistic version conflict on Inertia redirects 303 with releaseEdit.version and conflict_latest *)
  let r_stale_inertia =
    Client.patch_inertia maint_client ~error_bag:"releaseEdit"
      (Printf.sprintf "/releases/%s" release_id_str)
      (`Assoc [ ("title", `String "Stale inertia edit"); ("version", `Int 1) ])
  in
  Client.assert_status 303 r_stale_inertia;
  let r_conflict_page =
    Client.follow_redirect maint_client ~as_inertia:true r_stale_inertia
  in
  Client.assert_status 200 r_conflict_page;
  Client.assert_inertia_error ~bag:"releaseEdit" ~field:"version"
    ~substring:"conflict" r_conflict_page;
  let cp = Client.assert_inertia_component "Releases/Edit" r_conflict_page in
  Alcotest.(check bool)
    "conflict_latest populated in Releases/Edit props" true
    (Yojson.Safe.Util.member "conflict_latest" cp.props <> `Null);

  (* 7. Rollback safety: failed transaction does not enqueue Release_published_mail *)
  let r_draft2 =
    Client.post_inertia maint_client ~error_bag:"releaseCreate" "/releases"
      (`Assoc
         [
           ("channel_slug", `String "stable");
           ("semver_tag", `String "v0.2.1");
           ("title", `String "Rollback Verification Release");
           ("highlights_md", `String "- Rollback safety");
         ])
  in
  Client.assert_status 302 r_draft2;
  let edit2_path =
    List.find_map
      (fun (k, v) ->
        if String.equal (String.lowercase_ascii k) "location" then Some v
        else None)
      r_draft2.headers
    |> Option.get
  in
  let rel2_id =
    List.nth (String.split_on_char '/' edit2_path) 2
    |> Releases_contract.Release_id.of_string |> Result.get_ok
  in
  let jobs_before = count_jobs pool in
  let ctx : Changelog_app.Http.Context.t =
    {
      env;
      inertia =
        Inertia.Config.make
          ~asset_version:(fun () -> "changelog-test-v1")
          ~shared_props:(fun _ _ -> [])
          (Inertia.Vite.test_stub ~asset_version:"changelog-test-v1" ());
      default_team_slug =
        Result.get_ok (Changelog_shared.Ids.Team_slug.of_string "acme");
      posts_per_page = 20;
      auth =
        Camavel.Auth.create ~env
          ~repo:Changelog_app.Models.Accounts.auth_repository ();
      notify_password_reset = (fun ~tx:_ ~user_id:_ ~email:_ ~reset_url:_ -> ());
    }
  in
  let rolled_back =
    try
      ignore
        (Changelog_app.Http.Controllers.Releases.perform_update
           ~on_after_update:(fun _tx -> failwith "simulated tx rollback")
           ~ctx
           ~principal:(principal_of_user maint_a)
           ~release_id:rel2_id
           {
             title = Patch.Keep;
             highlights_md = Patch.Keep;
             breaking_notes = Patch.Keep;
             state = Patch.Set Releases_contract.Published;
             version = Ids.Int32_count.one;
           });
      false
    with Failure _ -> true
  in
  Alcotest.(check bool) "publish rollback triggered" true rolled_back;
  Alcotest.(check int64)
    "rolled-back publish enqueues 0 jobs" jobs_before (count_jobs pool);
  ignore release_id

let () =
  let mdir = migrations_dir () in
  Alcotest.run "changelog_pilot"
    [
      ( "contract",
        [
          Alcotest.test_case "Releases_contract wire roundtrip" `Quick
            test_contract_roundtrip;
        ] );
      ( "feature",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "Changelog Melange CRUD, Release_policy 403, 3-state Patch.t, \
           optimistic 409, mail rollback"
          test_changelog_end_to_end );
    ]
