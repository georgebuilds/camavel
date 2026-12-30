(* MIT License. Dual-dialect end-to-end feature tests for streaming uploads, policy checks, compensating cleanup, RFC 5987 downloads, and Inertia/HTMX/API attachment flows. *)

module Http = Camavel_http
module Inertia = Camavel_inertia
module Client = Camavel_test.Test_client
module Auth_harness = Camavel_test.Auth_harness
module Ids = Starter_shared.Ids
module Attachments = Starter_app.Models.Attachments
module Attachment_policy = Starter_app.Policies.Attachment_policy
module Post_attachments = Starter_app.Http.Controllers.Post_attachments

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

let with_temp_dir stdenv prefix fn =
  let root_fs = Eio.Stdenv.fs stdenv in
  let path_str =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s_%d_%d" prefix (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1_000_000.0) mod 1_000_000))
  in
  let dir = Eio.Path.(root_fs / path_str) in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 dir;
  Fun.protect
    ~finally:(fun () -> try Eio.Path.rmtree ~missing_ok:true dir with _ -> ())
    (fun () -> fn ~path_str ~dir)

let rec count_regular_files_under dir_path =
  if not (Sys.file_exists dir_path) then 0
  else
    Sys.readdir dir_path |> Array.to_list
    |> List.fold_left
         (fun acc name ->
           if String.equal name ".camavel_meta" then acc
           else
             let full = Filename.concat dir_path name in
             let st = Unix.lstat full in
             match st.Unix.st_kind with
             | Unix.S_DIR -> acc + count_regular_files_under full
             | Unix.S_REG -> acc + 1
             | _ -> acc)
         0

let count_part_files dir_path =
  if not (Sys.file_exists dir_path) then 0
  else
    Sys.readdir dir_path |> Array.to_list
    |> List.filter (fun n -> Filename.check_suffix n ".part")
    |> List.length

let make_env ~sw ~stdenv ~pool ~storage ~storage_root =
  let cfg =
    Camavel.Config.make_test ~asset_version:"test-v1"
      ~storage_local_root:storage_root ()
  in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 stdenv#domain_mgr
  in
  let sessions = Http.Session.Store.in_memory () in
  Camavel.Env.make ~config:cfg ~clock:stdenv#clock ~fs:stdenv#fs
    ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
    ~executor_pool ~db:pool ~sessions ~storage ()

let make_principal (u : Starter_app.Models.Accounts.user) :
    Http.Session.Principal.t =
  { user_id = u.id; email = u.email; email_verified_at = u.email_verified_at }

let header_opt headers name =
  let target = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.equal (String.lowercase_ascii k) target then Some v else None)
    headers

let sample_pdf = "%PDF-1.7\n1 0 obj\n<< /Type /Catalog >>\nendobj\n%%EOF\n"
let sample_pdf_sha = Digestif.SHA256.(digest_string sample_pdf |> to_hex)

let sample_png =
  "\x89PNG\r\n\
   \x1a\n\
   \x00\x00\x00\x0dIHDR\x00\x00\x00\x01\x00\x00\x00\x01\x08\x02\x00\x00\x00\x90wS\xde"

let prepare_0005_0006_dirs path_str =
  let mig_0005_dir = Filename.concat path_str "migs_0005" in
  let mig_0006_dir = Filename.concat path_str "migs_0006" in
  Unix.mkdir mig_0005_dir 0o700;
  Unix.mkdir mig_0006_dir 0o700;
  let src_dir = migrations_dir () in
  let copy_file src dst =
    let ic = open_in_bin src in
    let data = In_channel.input_all ic in
    close_in ic;
    let oc = open_out_bin dst in
    output_string oc data;
    close_out oc
  in
  Sys.readdir src_dir |> Array.to_list
  |> List.iter (fun name ->
      let src = Filename.concat src_dir name in
      if String.compare name "0007_" < 0 then
        copy_file src (Filename.concat mig_0006_dir name);
      if String.compare name "0006_" < 0 then
        copy_file src (Filename.concat mig_0005_dir name));
  (mig_0005_dir, mig_0006_dir)

let assert_0006_backfill_on_uri ~sw ~stdenv ~mig_0005_dir ~mig_0006_dir db_uri =
  let _ =
    Result.get_ok
      (Camavel_migrations.Runner.up ~sw
         ~env:(stdenv :> Caqti_eio.stdenv)
         ~database_url:db_uri
         ~config:
           {
             Camavel_migrations.Runner.default_config with
             migrations_dir = mig_0005_dir;
           })
  in
  let pool_cfg = Camavel_db.Pool.default_config db_uri in
  Camavel_db.Pool.with_pool ~sw ~clock:stdenv#clock ~stdenv ~config:pool_cfg
    (fun pool ->
      Camavel_db.Tx.transaction pool (fun tx ->
          let exec sql =
            let req =
              Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
                ~oneshot:true sql
            in
            Camavel_db.Query.exec tx req ()
          in
          exec
            "INSERT INTO users (id, email, password_hash) VALUES \
             ('01950000-0000-7000-8000-000000000111', 'bf@example.com', 'h')";
          exec
            "INSERT INTO posts (id, team_slug, author_id, slug, title, body, \
             status) VALUES ('01950000-0000-7000-8000-000000000222', 'acme', \
             '01950000-0000-7000-8000-000000000111', 'bf-post', 'Backfill \
             Post', 'Body', 'draft')";
          exec
            "INSERT INTO post_attachments (id, post_id, storage_key, \
             original_filename, mime_type, byte_size) VALUES \
             ('01950000-0000-7000-8000-000000000333', \
             '01950000-0000-7000-8000-000000000222', \
             'attachments/aa/bb/legacy', 'legacy.txt', 'text/plain', 12)";
          Ok ())
      |> Result.get_ok);
  let summary =
    Result.get_ok
      (Camavel_migrations.Runner.up ~sw
         ~env:(stdenv :> Caqti_eio.stdenv)
         ~database_url:db_uri
         ~config:
           {
             Camavel_migrations.Runner.default_config with
             migrations_dir = mig_0006_dir;
           })
  in
  Alcotest.(check (list string))
    "0006 applied incrementally" [ "0006" ]
    (List.map
       (fun (m : Camavel_migrations.Runner.applied_item) -> m.version)
       summary.applied);
  Camavel_db.Pool.with_pool ~sw ~clock:stdenv#clock ~stdenv ~config:pool_cfg
    (fun pool ->
      let post_id =
        Result.get_ok
          (Ids.Post_id.of_string "01950000-0000-7000-8000-000000000222")
      in
      let rows = Attachments.list_for_post pool post_id in
      match rows with
      | [ r ] ->
          Alcotest.(check string)
            "backfilled empty sha256_hex"
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
            r.sha256_hex;
          Alcotest.(check bool)
            "backfilled visibility=Team" true
            (r.visibility = Attachments.Team);
          Alcotest.(check (option string))
            "backfilled uploaded_by=posts.author_id"
            (Some "01950000-0000-7000-8000-000000000111")
            (Option.map Ids.User_id.to_string r.uploaded_by)
      | _ -> Alcotest.fail "Expected 1 backfilled attachment row")

(* 1. Pre-0006 incremental row backfill verification on SQLite 3 and PostgreSQL 16 *)
let test_migration_0006_backfill_sqlite () =
  Camavel_test.Db_harness.skip_unless_sqlite_returning ();
  Eio_main.run @@ fun stdenv ->
  with_temp_dir stdenv "camavel_m0006_bf_sq" @@ fun ~path_str ~dir:_ ->
  let mig_0005_dir, mig_0006_dir = prepare_0005_0006_dirs path_str in
  let db_path = Filename.concat path_str "backfill.sqlite3" in
  let db_uri = Uri.of_string ("sqlite3://" ^ db_path) in
  Eio.Switch.run (fun sw ->
      assert_0006_backfill_on_uri ~sw ~stdenv ~mig_0005_dir ~mig_0006_dir db_uri)

let test_migration_0006_backfill_postgres () =
  Camavel_test.Db_harness.skip_unless_postgres ();
  Eio_main.run @@ fun stdenv ->
  with_temp_dir stdenv "camavel_m0006_bf_pg" @@ fun ~path_str ~dir:_ ->
  let mig_0005_dir, mig_0006_dir = prepare_0005_0006_dirs path_str in
  Camavel_test.Db_harness.with_postgres_pool
    ~isolation:Camavel_test.Db_harness.Disposable_database (fun _pool db_uri ->
      Eio.Switch.run (fun sw ->
          assert_0006_backfill_on_uri ~sw ~stdenv ~mig_0005_dir ~mig_0006_dir
            db_uri))

(* 2. N+1-free Batch_loader across 15 posts with 30 attachments *)
let test_batch_loader_no_n_plus_1 _dialect pool =
  Starter_test_support.Factories.reset_sequences ();
  let author =
    Starter_test_support.Factories.User_factory.create
      ~email:"batch@example.com" pool
  in
  let posts =
    List.init 15 (fun i ->
        Starter_test_support.Factories.Post_factory.create ~author_id:author.id
          ~slug:(Printf.sprintf "batch-post-%d" i)
          ~title:(Printf.sprintf "Batch Post %d" i)
          pool)
  in
  Camavel_db.Tx.transaction pool (fun tx ->
      List.iter
        (fun (p : Starter_app.Domain.Posts.post) ->
          for j = 1 to 2 do
            ignore
              (Attachments.insert_tx tx
                 {
                   id = Attachments.new_attachment_id ();
                   post_id = p.id;
                   storage_key =
                     Camavel.Storage.Key.generate ~namespace:"attachments" ();
                   original_filename = Printf.sprintf "file-%d.pdf" j;
                   mime_type = "application/pdf";
                   byte_size = Int64.of_int (100 + j);
                   sha256_hex = sample_pdf_sha;
                   visibility = Attachments.Team;
                   uploaded_by = author.id;
                 })
          done)
        posts;
      Ok ())
  |> Result.get_ok;
  let loaded =
    Camavel_test.Query_counter.with_max_queries ~label:"batch_load_attachments"
      ~max:2 (fun () ->
        let fetched_posts =
          Starter_app.Models.Publishing.list_posts_by_team pool
            (Result.get_ok (Ids.Team_slug.of_string "acme"))
        in
        Camavel_db.Tx.transaction pool (fun tx ->
            Ok (Attachments.batch_load_for_posts_tx tx fetched_posts))
        |> Result.get_ok)
  in
  Alcotest.(check int) "15 posts loaded" 15 (List.length loaded);
  let total_atts =
    List.fold_left (fun acc (_, atts) -> acc + List.length atts) 0 loaded
  in
  Alcotest.(check int) "30 attachments batch-loaded" 30 total_atts

(* 3. Policy enforcement (pre-intake 403 with 0 .part writes, draft isolation, private vs team), concurrent 20-cap locking, compensating rollback, and post-commit delete *)
let test_policy_compensating_cleanup_and_post_commit_delete _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  with_temp_dir stdenv "camavel_att_comp" @@ fun ~path_str ~dir ->
  let team_acme = Result.get_ok (Ids.Team_slug.of_string "acme") in
  let storage_root = Filename.concat path_str "app" in
  let local_storage =
    Camavel.Storage.Local.make ~fs:dir ~clock:stdenv#clock ~root:"app"
  in
  let env = make_env ~sw ~stdenv ~pool ~storage:local_storage ~storage_root in
  Starter_test_support.Factories.reset_sequences ();
  let author =
    Starter_test_support.Factories.User_factory.create ~verified:true
      ~email:"owner@example.com" pool
  in
  let teammate =
    Starter_test_support.Factories.User_factory.create ~verified:true
      ~email:"teammate@example.com" pool
  in
  let post =
    Starter_test_support.Factories.Post_factory.create ~author_id:author.id
      ~slug:"policy-post" ~title:"Policy Post"
      ~status:(`Published "2026-12-05T10:00:00Z") pool
  in
  let draft_post =
    Starter_test_support.Factories.Post_factory.create ~author_id:author.id
      ~slug:"draft-policy-post" ~title:"Draft Policy Post" ~status:`Draft pool
  in
  let post_id_s = Ids.Post_id.to_string post.id in
  let draft_id_s = Ids.Post_id.to_string draft_post.id in
  let author_p = make_principal author in
  let teammate_p = make_principal teammate in

  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      env
  in
  let c_author =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock:env.clock author_p
  in
  let c_teammate =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock:env.clock teammate_p
  in

  (* 3a. Pure policy truth table for canonical upload / view_list / download / delete *)
  Alcotest.(check bool)
    "author upload allowed" true
    (Camavel.Gate.is_allowed
       (Attachment_policy.upload ~principal:author_p ~active_team:team_acme post));
  Alcotest.(check bool)
    "teammate upload denied" true
    (Camavel.Gate.is_denied
       (Attachment_policy.upload ~principal:teammate_p ~active_team:team_acme
          post));

  (* 3a-bis. Draft-post attachment isolation: workspace peer gets 403 on list AND Team download until published *)
  let r_draft_up =
    Client.post_multipart c_author
      (Printf.sprintf "/api/posts/%s/attachments" draft_id_s)
      [
        Client.Field_part { name = "visibility"; value = "team" };
        Client.File_part
          {
            name = "file";
            filename = "draft-team.pdf";
            content_type = Some "application/pdf";
            content = sample_pdf;
          };
      ]
  in
  Client.assert_status 201 r_draft_up;
  let draft_att_id =
    Yojson.Safe.from_string r_draft_up.body
    |> Yojson.Safe.Util.(fun j -> member "id" j |> to_string)
  in
  Client.assert_status 403
    (Client.get c_teammate
       (Printf.sprintf "/api/posts/%s/attachments" draft_id_s));
  Client.assert_status 403
    (Client.get c_teammate
       (Printf.sprintf "/api/posts/%s/attachments/%s/download" draft_id_s
          draft_att_id));
  Client.assert_status 403
    (Client.get c_teammate
       (Printf.sprintf "/posts/%s/attachments/%s/download" draft_id_s
          draft_att_id));
  (* Once author publishes the draft, workspace peer can list and download the Team attachment *)
  Client.assert_status 200
    (Client.post_json c_author
       (Printf.sprintf "/api/posts/%s/publish" draft_id_s)
       (`Assoc []));
  Client.assert_status 200
    (Client.get c_teammate
       (Printf.sprintf "/api/posts/%s/attachments" draft_id_s));
  Client.assert_status 200
    (Client.get c_teammate
       (Printf.sprintf "/api/posts/%s/attachments/%s/download" draft_id_s
          draft_att_id));
  (* Clean up draft_post blob so subsequent blob counts start cleanly *)
  Client.assert_status 204
    (Client.delete c_author
       (Printf.sprintf "/api/posts/%s/attachments/%s" draft_id_s draft_att_id));

  (* 3b. Pre-intake 403 upload rejection creates 0 .part files *)
  let tmp_native = Filename.concat storage_root ".tmp" in
  let r_403 =
    Client.post_multipart c_teammate
      (Printf.sprintf "/api/posts/%s/attachments" post_id_s)
      [
        Client.File_part
          {
            name = "file";
            filename = "blocked.pdf";
            content_type = Some "application/pdf";
            content = sample_pdf;
          };
      ]
  in
  Client.assert_status 403 r_403;
  Alcotest.(check int)
    "0 .part files written on pre-intake 403" 0
    (count_part_files tmp_native);
  Alcotest.(check int)
    "0 blobs stored on pre-intake 403" 0
    (count_regular_files_under storage_root);

  (* 3c. Author uploads 1 private + 1 team attachment *)
  let upload_api filename visibility =
    let r =
      Client.post_multipart c_author
        (Printf.sprintf "/api/posts/%s/attachments" post_id_s)
        [
          Client.Field_part { name = "visibility"; value = visibility };
          Client.File_part
            {
              name = "file";
              filename;
              content_type = Some "application/pdf";
              content = sample_pdf;
            };
        ]
    in
    Client.assert_status 201 r;
    let json = Yojson.Safe.from_string r.body in
    Alcotest.(check bool)
      "storage_key absent from wire JSON" true
      (Yojson.Safe.Util.member "storage_key" json = `Null);
    Yojson.Safe.Util.(member "id" json |> to_string)
  in
  let priv_id = upload_api "secret.pdf" "private" in
  let team_id = upload_api "shared.pdf" "team" in

  (* Non-owner teammate: 403 on private download, 200 on team download *)
  let r_priv_dl =
    Client.get c_teammate
      (Printf.sprintf "/api/posts/%s/attachments/%s/download" post_id_s priv_id)
  in
  Client.assert_status 403 r_priv_dl;
  let r_team_dl =
    Client.get c_teammate
      (Printf.sprintf "/api/posts/%s/attachments/%s/download" post_id_s team_id)
  in
  Client.assert_status 200 r_team_dl;
  Alcotest.(check string) "team download bytes match" sample_pdf r_team_dl.body;

  (* Non-owner listing filters out private attachments *)
  let r_list_tm =
    Client.get c_teammate (Printf.sprintf "/api/posts/%s/attachments" post_id_s)
  in
  Client.assert_status 200 r_list_tm;
  let tm_atts =
    Yojson.Safe.from_string r_list_tm.body
    |> Yojson.Safe.Util.(fun j -> member "attachments" j |> to_list)
  in
  Alcotest.(check int)
    "teammate list sees only team attachment" 1 (List.length tm_atts);

  (* 3d. Compensating upload cleanup on Fake + Local storage:
     (i) 21st attachment cap, (ii) simulated DB rollback, (iii) mid-Tx fiber cancellation *)
  let fake_h = Camavel.Storage.Fake.make ~clock:env.clock () in
  let fake_env =
    make_env ~sw ~stdenv ~pool
      ~storage:(Camavel.Storage.Fake.service fake_h)
      ~storage_root
  in
  let cap_post =
    Starter_test_support.Factories.Post_factory.create ~author_id:author.id
      ~slug:"cap-post" ~title:"Cap Post" pool
  in
  let make_fake_staged () =
    let key = Camavel.Storage.Key.generate ~namespace:"attachments" () in
    let key_s = Camavel.Storage.Key.to_string key in
    ignore
      (fake_env.storage.put ~key:key_s ~content_type:"application/pdf"
         sample_pdf);
    let staged : Http.Multipart.staged_file =
      {
        field_name = "file";
        original_filename = "item.pdf";
        client_content_type = Some "application/pdf";
        detected_mime = Http.Mime_sniff.Pdf;
        mime_type = "application/pdf";
        byte_size = Int64.of_int (String.length sample_pdf);
        sha256_hex = sample_pdf_sha;
        temp_path = Eio.Path.(dir / "unused");
        mark_promoted = (fun () -> ());
        cleanup = (fun () -> ());
      }
    in
    let validated : Starter_app.Http.Requests.Upload_attachment.validated =
      { file = staged; visibility = Attachments.Team }
    in
    (key, key_s, validated)
  in
  (* Fill 19 attachments, then race two concurrent uploads for slot 20 under FOR UPDATE / BEGIN IMMEDIATE *)
  for _ = 1 to 19 do
    let key, _, validated = make_fake_staged () in
    ignore
      (Result.get_ok
         (Post_attachments.persist_promoted_attachment ~env:fake_env
            ~principal:author_p ~active_team:team_acme ~post_id:cap_post.id
            ~storage_key:key ~validated ()))
  done;
  let key20a, key20a_s, val20a = make_fake_staged () in
  let key20b, key20b_s, val20b = make_fake_staged () in
  let race_a, race_b =
    Eio.Fiber.pair
      (fun () ->
        Post_attachments.persist_promoted_attachment ~env:fake_env
          ~principal:author_p ~active_team:team_acme ~post_id:cap_post.id
          ~storage_key:key20a ~validated:val20a ())
      (fun () ->
        Post_attachments.persist_promoted_attachment ~env:fake_env
          ~principal:author_p ~active_team:team_acme ~post_id:cap_post.id
          ~storage_key:key20b ~validated:val20b ())
  in
  let ok_cnt, val_cnt =
    List.fold_left
      (fun (o, v) -> function
        | Ok _ -> (o + 1, v)
        | Error (`Validation _) -> (o, v + 1)
        | Error _ ->
            Alcotest.fail "Unexpected non-validation error in 20-cap race")
      (0, 0) [ race_a; race_b ]
  in
  Alcotest.(check int) "concurrent 20-cap race admits exactly 1" 1 ok_cnt;
  Alcotest.(check int) "concurrent 20-cap race rejects exactly 1" 1 val_cnt;
  Alcotest.(check int)
    "post attachment count is strictly 20" 20
    (List.length (Attachments.list_for_post pool cap_post.id));
  let rejected_key_s =
    match (race_a, race_b) with
    | Error (`Validation _), Ok _ -> key20a_s
    | Ok _, Error (`Validation _) -> key20b_s
    | _ -> Alcotest.fail "Expected one winner and one rejected key"
  in
  Alcotest.(check bool)
    "rejected concurrent blob compensated" false
    (Option.is_some (Camavel.Storage.Fake.inspect fake_h ~key:rejected_key_s));

  (* 21st attachment fails validation and triggers compensating delete outside Tx.t *)
  let key21, key21_s, val21 = make_fake_staged () in
  (match
     Post_attachments.persist_promoted_attachment ~env:fake_env
       ~principal:author_p ~active_team:team_acme ~post_id:cap_post.id
       ~storage_key:key21 ~validated:val21 ()
   with
  | Error (`Validation _) -> ()
  | _ -> Alcotest.fail "Expected Validation error on 21st attachment");
  Alcotest.(check bool)
    "21st blob compensated (not in Fake)" false
    (Option.is_some (Camavel.Storage.Fake.inspect fake_h ~key:key21_s));
  Alcotest.(check bool)
    "21st key in Fake.delete_calls" true
    (List.mem key21_s (Camavel.Storage.Fake.delete_calls fake_h));

  (* Simulated DB constraint/error rollback inside Tx compensates blob *)
  let key_fk, key_fk_s, val_fk = make_fake_staged () in
  let fk_post =
    Starter_test_support.Factories.Post_factory.create ~author_id:author.id
      ~slug:"fk-post" ~title:"FK Post" pool
  in
  let raised_fk = ref false in
  (try
     ignore
       (Post_attachments.persist_promoted_attachment
          ~on_after_insert:(fun _tx -> failwith "simulated constraint failure")
          ~env:fake_env ~principal:author_p ~active_team:team_acme
          ~post_id:fk_post.id ~storage_key:key_fk ~validated:val_fk ())
   with Failure _ -> raised_fk := true);
  Alcotest.(check bool) "constraint failure raised" true !raised_fk;
  Alcotest.(check bool)
    "FK-rollback blob compensated" false
    (Option.is_some (Camavel.Storage.Fake.inspect fake_h ~key:key_fk_s));
  Alcotest.(check bool)
    "FK-rollback key in Fake.delete_calls" true
    (List.mem key_fk_s (Camavel.Storage.Fake.delete_calls fake_h));

  (* Mid-transaction fiber cancellation compensates blob under Eio.Cancel.protect *)
  let key_cancel, key_cancel_s, val_cancel = make_fake_staged () in
  let cancelled_ok = ref false in
  (try
     Eio.Fiber.first
       (fun () ->
         ignore
           (Post_attachments.persist_promoted_attachment
              ~on_after_insert:(fun _tx -> Eio.Time.sleep stdenv#clock 5.0)
              ~env:fake_env ~principal:author_p ~active_team:team_acme
              ~post_id:fk_post.id ~storage_key:key_cancel ~validated:val_cancel
              ()))
       (fun () ->
         Eio.Time.sleep stdenv#clock 0.02;
         cancelled_ok := true)
   with Eio.Cancel.Cancelled _ -> cancelled_ok := true);
  Alcotest.(check bool) "mid-tx cancellation triggered" true !cancelled_ok;
  Alcotest.(check bool)
    "cancelled-tx blob compensated" false
    (Option.is_some (Camavel.Storage.Fake.inspect fake_h ~key:key_cancel_s));
  Alcotest.(check bool)
    "cancelled-tx key in Fake.delete_calls" true
    (List.mem key_cancel_s (Camavel.Storage.Fake.delete_calls fake_h));

  (* 3e. Post-commit delete unlink: rolled-back delete preserves blob; committed delete removes blob; parent post delete unlinks all child blobs *)
  let key_del_ok, key_del_ok_s, val_del_ok = make_fake_staged () in
  let att_rec =
    Result.get_ok
      (Post_attachments.persist_promoted_attachment ~env:fake_env
         ~principal:author_p ~active_team:team_acme ~post_id:fk_post.id
         ~storage_key:key_del_ok ~validated:val_del_ok ())
  in
  let rollback_raised = ref false in
  (try
     ignore
       (Post_attachments.delete_attachment_with_post_commit_unlink
          ~on_after_delete:(fun _tx -> failwith "simulated delete rollback")
          ~env:fake_env ~principal:author_p ~active_team:team_acme
          ~post_id:fk_post.id ~attachment_id:att_rec.id ())
   with Failure _ -> rollback_raised := true);
  Alcotest.(check bool) "rolled-back delete raised" true !rollback_raised;
  Alcotest.(check bool)
    "rolled-back delete preserves blob in storage" true
    (Option.is_some (Camavel.Storage.Fake.inspect fake_h ~key:key_del_ok_s));
  (* Now real committed delete removes both DB row and blob *)
  Result.get_ok
    (Post_attachments.delete_attachment_with_post_commit_unlink ~env:fake_env
       ~principal:author_p ~active_team:team_acme ~post_id:fk_post.id
       ~attachment_id:att_rec.id ());
  Alcotest.(check bool)
    "committed delete removes blob" false
    (Option.is_some (Camavel.Storage.Fake.inspect fake_h ~key:key_del_ok_s));
  Alcotest.(check int)
    "committed delete removed DB row" 0
    (List.length (Attachments.list_for_post pool fk_post.id));

  (* Parent post DELETE unlinks all child attachment blobs post-commit *)
  Alcotest.(check int)
    "local storage currently has 2 blobs for post" 2
    (count_regular_files_under storage_root);
  let r_del_post = Client.delete c_author ("/posts/" ^ post_id_s) in
  Alcotest.(check bool)
    "parent post delete redirects 303" true (r_del_post.status = 303);
  Alcotest.(check int)
    "parent post cascade unlinked all child blobs post-commit" 0
    (count_regular_files_under storage_root)

(* 4. Hardened RFC 5987 downloads + Inertia/HTMX/API full journeys + strict 65_536 default cap & non-HTMX 422 full page *)
let test_rfc5987_downloads_and_three_surfaces _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  with_temp_dir stdenv "camavel_att_e2e" @@ fun ~path_str ~dir ->
  let storage_root = Filename.concat path_str "app" in
  let local_storage =
    Camavel.Storage.Local.make ~fs:dir ~clock:stdenv#clock ~root:"app"
  in
  let env = make_env ~sw ~stdenv ~pool ~storage:local_storage ~storage_root in
  Starter_test_support.Factories.reset_sequences ();
  let author =
    Starter_test_support.Factories.User_factory.create ~verified:true
      ~email:"e2e@example.com" pool
  in
  let post =
    Starter_test_support.Factories.Post_factory.create ~author_id:author.id
      ~slug:"e2e-attachments" ~title:"E2E Attachments" pool
  in
  let post_id_s = Ids.Post_id.to_string post.id in
  let author_p = make_principal author in
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      env
  in
  let client =
    Client.make ~sw handler
    |> Auth_harness.acting_as ~store:env.sessions ~clock:env.clock author_p
  in

  (* 4a. JSON API: Unicode + semicolon + BiDi filenames + RFC 5987 download headers *)
  let r_up1 =
    Client.post_multipart client
      (Printf.sprintf "/api/posts/%s/attachments" post_id_s)
      [
        Client.Field_part { name = "visibility"; value = "private" };
        Client.File_part
          {
            name = "file";
            filename = "Architecture Notes (2026); r\xc3\xa9sum\xc3\xa9.pdf";
            content_type = Some "application/octet-stream";
            content = sample_pdf;
          };
      ]
  in
  Client.assert_status 201 r_up1;
  let j1 = Yojson.Safe.from_string r_up1.body in
  let att1_id = Yojson.Safe.Util.(member "id" j1 |> to_string) in
  let att1_dl = Yojson.Safe.Util.(member "download_url" j1 |> to_string) in
  Alcotest.(check string)
    "sniffed mime overrides client octet-stream" "application/pdf"
    Yojson.Safe.Util.(member "mime_type" j1 |> to_string);
  Alcotest.(check string)
    "sha256_hex matches" sample_pdf_sha
    Yojson.Safe.Util.(member "sha256_hex" j1 |> to_string);

  let r_dl1 = Client.get client att1_dl in
  Client.assert_status 200 r_dl1;
  Alcotest.(check (option string))
    "Content-Disposition RFC 5987"
    (Some
       "attachment; filename=\"Architecture Notes (2026)_ r_sum_.pdf\"; \
        filename*=UTF-8''Architecture%20Notes%20%282026%29%3B%20r%C3%A9sum%C3%A9.pdf")
    (header_opt r_dl1.headers "Content-Disposition");
  Client.assert_header "X-Content-Type-Options" "nosniff" r_dl1;
  Client.assert_header "Cache-Control" "private, no-store" r_dl1;
  Client.assert_header "Content-Security-Policy" "sandbox" r_dl1;
  Client.assert_header "Cross-Origin-Resource-Policy" "same-origin" r_dl1;
  Client.assert_header "ETag" ("\"sha256:" ^ sample_pdf_sha ^ "\"") r_dl1;
  Alcotest.(check string) "streamed body matches PDF" sample_pdf r_dl1.body;

  (* BiDi-injected filename stripped cleanly *)
  let r_bidi =
    Client.post_multipart client
      (Printf.sprintf "/api/posts/%s/attachments" post_id_s)
      [
        Client.File_part
          {
            name = "file";
            filename = "report\xE2\x80\xAEfdp.exe.png";
            content_type = Some "image/png";
            content = sample_png;
          };
      ]
  in
  Client.assert_status 201 r_bidi;
  let j_bidi = Yojson.Safe.from_string r_bidi.body in
  Alcotest.(check string)
    "BiDi override stripped from stored filename" "reportfdp.exe.png"
    Yojson.Safe.Util.(member "original_filename" j_bidi |> to_string);
  let bidi_id = Yojson.Safe.Util.(member "id" j_bidi |> to_string) in
  let r_del_api =
    Client.delete client
      (Printf.sprintf "/api/posts/%s/attachments/%s" post_id_s bidi_id)
  in
  Client.assert_status 204 r_del_api;

  (* Disguised SVG -> 422 JSON on API *)
  let r_svg_api =
    Client.post_multipart client
      (Printf.sprintf "/api/posts/%s/attachments" post_id_s)
      [
        Client.File_part
          {
            name = "file";
            filename = "xss.png";
            content_type = Some "image/png";
            content =
              "<svg \
               xmlns='http://www.w3.org/2000/svg'><script>alert(1)</script></svg>";
          };
      ]
  in
  Client.assert_status 422 r_svg_api;

  (* Missing blob on disk -> 404 before sending 200 *)
  let att1_rec =
    Camavel_db.Tx.transaction pool (fun tx ->
        Attachments.find_for_post_or_fail_tx tx ~post_id:post.id
          ~attachment_id:(Result.get_ok (Ids.Attachment_id.of_string att1_id)))
    |> Result.get_ok
  in
  ignore
    (local_storage.delete
       ~key:(Camavel.Storage.Key.to_string att1_rec.storage_key));
  let r_missing =
    Client.get client
      (Printf.sprintf "/api/posts/%s/attachments/%s/download" post_id_s att1_id)
  in
  Client.assert_status 404 r_missing;
  Client.assert_status 204
    (Client.delete client
       (Printf.sprintf "/api/posts/%s/attachments/%s" post_id_s att1_id));

  (* 4b. Inertia / Vue 3 flow: upload -> 303 -> Edit props include attachment -> delete -> 303 *)
  let r_inertia_up =
    Client.post_inertia_multipart client ~error_bag:"attachmentUpload"
      (Printf.sprintf "/posts/%s/attachments" post_id_s)
      [
        Client.Field_part { name = "visibility"; value = "team" };
        Client.File_part
          {
            name = "file";
            filename = "inertia-doc.pdf";
            content_type = Some "application/pdf";
            content = sample_pdf;
          };
      ]
  in
  Client.assert_status 303 r_inertia_up;
  let r_edit = Client.follow_redirect client ~as_inertia:true r_inertia_up in
  let edit_page = Client.assert_inertia_component "Posts/Edit" r_edit in
  let edit_atts =
    Yojson.Safe.Util.(member "attachments" edit_page.props |> to_list)
  in
  Alcotest.(check int)
    "Inertia Edit page lists 1 attachment" 1 (List.length edit_atts);
  let inertia_del_url =
    Yojson.Safe.Util.(List.hd edit_atts |> member "delete_url" |> to_string)
  in
  (* Invalid upload on Inertia redirects 303 with session error bag *)
  let r_inertia_bad =
    Client.post_inertia_multipart client ~error_bag:"attachmentUpload"
      (Printf.sprintf "/posts/%s/attachments" post_id_s)
      [
        Client.File_part
          {
            name = "file";
            filename = "bad.html";
            content_type = Some "text/plain";
            content = "<!doctype html><script>alert(1)</script>";
          };
      ]
  in
  Client.assert_status 303 r_inertia_bad;
  let r_edit_err =
    Client.follow_redirect client ~as_inertia:true r_inertia_bad
  in
  Client.assert_inertia_error ~bag:"attachmentUpload" ~field:"file"
    ~substring:"Active HTML" r_edit_err;
  let r_inertia_del = Client.delete_inertia client inertia_del_url in
  Client.assert_status 303 r_inertia_del;

  (* 4c. Camavel_html / HTMX flow: edit page -> upload fragment -> 422 fragment -> delete fragment *)
  let r_htmx_page =
    Client.get client (Printf.sprintf "/html/posts/%s/edit" post_id_s)
  in
  Client.assert_status 200 r_htmx_page;
  Client.assert_html_contains "id=\"post-attachments-panel\"" r_htmx_page;
  let plain_upload token =
    Client.post_multipart client ~with_csrf:false
      ~headers:[ ("Origin", "http://127.0.0.1:8000") ]
      (Printf.sprintf "/html/posts/%s/attachments" post_id_s)
      [
        Client.Field_part
          { name = Camavel_http.Csrf.form_field_name; value = token };
        Client.File_part
          {
            name = "file";
            filename = "plain.txt";
            content_type = Some "text/plain";
            content = "plain browser upload";
          };
      ]
  in
  Client.assert_status 419 (plain_upload "invalid");
  Client.assert_status 303
    (plain_upload (Option.get (Client.xsrf_token client)));
  let plain_att = List.hd (Attachments.list_for_post pool post.id) in
  Client.assert_status 204
    (Client.delete client
       (Printf.sprintf "/api/posts/%s/attachments/%s" post_id_s
          (Ids.Attachment_id.to_string plain_att.id)));
  let r_htmx_up =
    Client.post_htmx_multipart client ~target:"post-attachments-panel"
      (Printf.sprintf "/html/posts/%s/attachments" post_id_s)
      [
        Client.Field_part { name = "visibility"; value = "team" };
        Client.File_part
          {
            name = "file";
            filename = "htmx-notes.txt";
            content_type = Some "text/plain";
            content = "Plain UTF-8 notes for HTMX.";
          };
      ]
  in
  Client.assert_status 200 r_htmx_up;
  Client.assert_html_contains "htmx-notes.txt" r_htmx_up;
  Client.assert_html_contains "Attachment uploaded." r_htmx_up;

  let r_htmx_bad =
    Client.post_htmx_multipart client ~target:"post-attachments-panel"
      (Printf.sprintf "/html/posts/%s/attachments" post_id_s)
      [ Client.Field_part { name = "visibility"; value = "invalid-vis" } ]
  in
  Client.assert_status 422 r_htmx_bad;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_htmx_bad;
  Client.assert_html_contains "id=\"post-attachments-panel\"" r_htmx_bad;
  Client.assert_html_contains "Please choose a file to upload." r_htmx_bad;

  (* Non-HTMX 422 validation error renders full page layout (DOCTYPE + edit panel + attachments panel) *)
  let r_non_htmx_422 =
    Client.post_multipart client
      (Printf.sprintf "/html/posts/%s/attachments" post_id_s)
      [ Client.Field_part { name = "visibility"; value = "team" } ]
  in
  Client.assert_status 422 r_non_htmx_422;
  Alcotest.(check bool)
    "non-HTMX 422 starts with <!DOCTYPE html>" true
    (String.starts_with ~prefix:"<!DOCTYPE html>" r_non_htmx_422.body);
  Client.assert_html_contains "id=\"post-edit-panel\"" r_non_htmx_422;
  Client.assert_html_contains "id=\"post-attachments-panel\"" r_non_htmx_422;
  Client.assert_html_contains "Please choose a file to upload." r_non_htmx_422;

  (* Strict 65_536-byte default cap rejects oversized non-upload API PATCH with JSON 413,
     while the attachment upload route accepts payloads larger than 65_536 bytes *)
  let r_413_json =
    Client.patch_json client
      (Printf.sprintf "/api/posts/%s" post_id_s)
      (`Assoc
         [ ("body", `String (String.make 70_000 'x')); ("version", `Int 1) ])
  in
  Client.assert_status 413 r_413_json;
  Alcotest.(check string)
    "413 on API returns structured JSON error" "payload_too_large"
    Yojson.Safe.Util.(
      Yojson.Safe.from_string r_413_json.body |> member "error" |> to_string);
  let big_txt = String.make 80_000 'A' in
  let r_big_upload =
    Client.post_multipart client
      (Printf.sprintf "/api/posts/%s/attachments" post_id_s)
      [
        Client.File_part
          {
            name = "file";
            filename = "large-80k.txt";
            content_type = Some "text/plain";
            content = big_txt;
          };
      ]
  in
  Client.assert_status 201 r_big_upload;
  let big_att_id =
    Yojson.Safe.from_string r_big_upload.body
    |> Yojson.Safe.Util.(fun j -> member "id" j |> to_string)
  in
  Client.assert_status 204
    (Client.delete client
       (Printf.sprintf "/api/posts/%s/attachments/%s" post_id_s big_att_id));

  let htmx_att = List.hd (Attachments.list_for_post pool post.id) in
  let r_htmx_del =
    Client.delete_htmx client ~target:"post-attachments-panel"
      (Printf.sprintf "/html/posts/%s/attachments/%s" post_id_s
         (Ids.Attachment_id.to_string htmx_att.id))
  in
  Client.assert_status 200 r_htmx_del;
  Client.assert_html_contains "Attachment deleted." r_htmx_del;
  Client.assert_html_not_contains "htmx-notes.txt" r_htmx_del;
  Alcotest.(check int)
    "0 remaining blobs after full E2E cleanup" 0
    (count_regular_files_under storage_root)

let () =
  let mdir = migrations_dir () in
  Alcotest.run "attachments_feature_test"
    [
      ( "Migration_0006_backfill",
        [
          Alcotest.test_case "incremental 0006 row backfill [sqlite]" `Quick
            test_migration_0006_backfill_sqlite;
          Alcotest.test_case "incremental 0006 row backfill [postgres]" `Quick
            test_migration_0006_backfill_postgres;
        ] );
      ( "Batch_loader",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "15 posts + 30 attachments within <= 2 SQL queries"
          test_batch_loader_no_n_plus_1 );
      ( "Policy_and_lifecycle",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "pre-intake 403, draft isolation, concurrent 20-cap lock, \
           compensating rollback, and post-commit delete"
          test_policy_compensating_cleanup_and_post_commit_delete );
      ( "Surfaces_and_downloads",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "RFC 5987 headers, non-HTMX 422 full page, strict 65_536 cap, and \
           Inertia/HTMX/API journeys"
          test_rfc5987_downloads_and_three_surfaces );
    ]
