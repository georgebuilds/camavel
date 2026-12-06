(* MIT License. End-to-end feature tests for starter-melange across auth, Posts CRUD,
   3-state Patch.t, optimistic locking, attachments, and React Refresh HTML on SQLite 3 and PostgreSQL 16. *)

module Http = Camavel_http
module Inertia = Camavel_inertia
module Client = Camavel_test.Test_client
module Auth_harness = Camavel_test.Auth_harness
module Ids = Starter_shared.Ids
module Web_paths = Starter_shared.Web_paths

let migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../starter/database/migrations";
      "../database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate starter/database/migrations"

let contains_sub ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec loop i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  nlen = 0 || loop 0

let make_env ~sw ~stdenv ~pool ?dev_vite_origin () =
  let storage_root =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel-melange-storage-%d-%d" (Unix.getpid ())
         (Random.int 1_000_000))
  in
  let base_cfg = Camavel.Config.make_test ~asset_version:"melange-v1" () in
  let cfg =
    { base_cfg with dev_vite_origin; storage_local_root = storage_root }
  in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 stdenv#domain_mgr
  in
  let sessions = Http.Session.Store.in_memory () in
  Camavel.Env.make ~config:cfg ~clock:stdenv#clock ~fs:stdenv#fs
    ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
    ~executor_pool ~db:pool ~sessions ()

let make_handler ?inertia_assets env =
  let assets =
    match inertia_assets with
    | Some a -> a
    | None ->
        Inertia.Vite.test_stub ~entry_js:"/build/assets/app.js"
          ~asset_version:"melange-v1" ()
  in
  Starter_app.Application.make_handler ~inertia_assets:assets
    ~entry_key:"resources/js/app.js" ~react_refresh:true
    ~password_cost:Auth_harness.fast_password_cost env

let build_multipart ~boundary ~filename ~content_type ~bytes ~visibility =
  Printf.sprintf
    "--%s\r\n\
     Content-Disposition: form-data; name=\"visibility\"\r\n\
     \r\n\
     %s\r\n\
     --%s\r\n\
     Content-Disposition: form-data; name=\"file\"; filename=\"%s\"\r\n\
     Content-Type: %s\r\n\
     \r\n\
     %s\r\n\
     --%s--\r\n"
    boundary visibility boundary filename content_type bytes boundary

let header_of (resp : Client.test_response) name =
  let low = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.equal (String.lowercase_ascii k) low then Some v else None)
    resp.headers

let test_auth_posts_patch_locking_and_attachments _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  Starter_test_support.Factories.reset_sequences ();
  let env = make_env ~sw ~stdenv ~pool () in
  let handler = make_handler env in
  let client = Client.make ~sw handler in

  (* 1. Auth registration -> authenticated Inertia Posts/Index *)
  let r_reg_page = Client.get_route_inertia client Web_paths.register_show () in
  ignore (Client.assert_inertia_component "Auth/Register" r_reg_page);
  let r_reg =
    Client.post_json client
      ~headers:
        [ ("X-Inertia", "true"); ("X-Inertia-Error-Bag", "authRegister") ]
      (Camavel_shared.Route.url Web_paths.register_store ())
      (`Assoc
         [
           ("email", `String "melange@example.com");
           ("password", `String "super-secret-passphrase-123");
           ("password_confirmation", `String "super-secret-passphrase-123");
         ])
  in
  Client.assert_status 302 r_reg;
  let r_idx = Client.get_route_inertia client Web_paths.posts_index () in
  let idx_page = Client.assert_inertia_component "Posts/Index" r_idx in
  Alcotest.(check int)
    "initial empty post count" 0
    Yojson.Safe.Util.(member "total_count" idx_page.props |> to_int);

  (* 2. Create post with validation error bag, then valid create *)
  let r_bad_create =
    Client.post_json client
      ~headers:[ ("X-Inertia", "true"); ("X-Inertia-Error-Bag", "postCreate") ]
      (Camavel_shared.Route.url Web_paths.posts_store ())
      (`Assoc
         [
           ("title", `String "");
           ("slug", `String "INVALID SLUG");
           ("subtitle", `Null);
           ("body", `String "");
           ("publish_now", `Bool false);
         ])
  in
  Client.assert_status 302 r_bad_create;
  let r_create_err =
    Client.get_route_inertia client Web_paths.posts_create ()
  in
  let create_page =
    Client.assert_inertia_component "Posts/Create" r_create_err
  in
  Alcotest.(check bool)
    "postCreate error bag populated" true
    Yojson.Safe.Util.(
      member "errors" create_page.props
      |> member "postCreate" |> member "title" <> `Null);

  let r_create =
    Client.post_json client
      ~headers:[ ("X-Inertia", "true"); ("X-Inertia-Error-Bag", "postCreate") ]
      (Camavel_shared.Route.url Web_paths.posts_store ())
      (`Assoc
         [
           ("title", `String "Melange Direct Style");
           ("slug", `String "melange-direct-style");
           ("subtitle", `String "Original subtitle");
           ("body", `String "Typed end to end with Contract_melange.");
           ("publish_now", `Bool true);
         ])
  in
  Client.assert_status 302 r_create;
  let edit_loc = Option.get (header_of r_create "Location") in
  let r_edit = Client.get_inertia client edit_loc in
  let edit_page = Client.assert_inertia_component "Posts/Edit" r_edit in
  let post_id_str =
    Yojson.Safe.Util.(member "post" edit_page.props |> member "id" |> to_string)
  in
  let post_id = Result.get_ok (Ids.Post_id.of_string post_id_str) in
  let update_url =
    Yojson.Safe.Util.(member "update_url" edit_page.props |> to_string)
  in
  let upload_url =
    Yojson.Safe.Util.(
      member "upload_attachment_url" edit_page.props |> to_string)
  in

  (* 3. 3-state Patch.t: omit title (Keep), clear subtitle (null), set body *)
  let r_patch =
    Client.patch_json client
      ~headers:[ ("X-Inertia", "true"); ("X-Inertia-Error-Bag", "postEdit") ]
      update_url
      (`Assoc
         [
           ("subtitle", `Null);
           ("body", `String "Body updated via 3-state Patch.t.");
           ("version", `Int 1);
         ])
  in
  Client.assert_status 303 r_patch;
  let r_after_patch = Client.get_inertia client edit_loc in
  let patched_page =
    Client.assert_inertia_component "Posts/Edit" r_after_patch
  in
  Alcotest.(check string)
    "Keep preserved title" "Melange Direct Style"
    Yojson.Safe.Util.(
      member "post" patched_page.props |> member "title" |> to_string);
  Alcotest.(check bool)
    "Clear nulled subtitle" true
    Yojson.Safe.Util.(
      member "post" patched_page.props |> member "subtitle" = `Null);
  Alcotest.(check int)
    "version incremented to 2" 2
    Yojson.Safe.Util.(
      member "post" patched_page.props |> member "version" |> to_int);

  (* 4. Optimistic version conflict on stale version=1 *)
  let r_stale =
    Client.patch_json client
      ~headers:[ ("X-Inertia", "true"); ("X-Inertia-Error-Bag", "postEdit") ]
      update_url
      (`Assoc [ ("body", `String "Stale write attempt"); ("version", `Int 1) ])
  in
  Client.assert_status 303 r_stale;
  let r_conflict = Client.get_inertia client edit_loc in
  let conflict_page = Client.assert_inertia_component "Posts/Edit" r_conflict in
  Alcotest.(check bool)
    "conflict version error surfaced" true
    Yojson.Safe.Util.(
      member "errors" conflict_page.props
      |> member "postEdit" |> member "version" <> `Null);

  (* 5. Attachment upload, download, and delete *)
  let boundary = "CamavelMelangeBoundary98765" in
  let payload =
    build_multipart ~boundary ~filename:"notes.txt" ~content_type:"text/plain"
      ~bytes:"Hello from Melange attachment test" ~visibility:"team"
  in
  let r_upload =
    Client.request client
      ~headers:
        [
          ("Content-Type", "multipart/form-data; boundary=" ^ boundary);
          ("X-Inertia", "true");
          ("X-Inertia-Error-Bag", "attachmentUpload");
        ]
      ~body:payload Camavel_shared.Route.Method.POST upload_url
  in
  Client.assert_status 303 r_upload;
  let r_with_att = Client.get_inertia client edit_loc in
  let att_page = Client.assert_inertia_component "Posts/Edit" r_with_att in
  let atts =
    Yojson.Safe.Util.(member "attachments" att_page.props |> to_list)
  in
  Alcotest.(check int) "1 attachment listed" 1 (List.length atts);
  let att0 = List.hd atts in
  let download_url =
    Yojson.Safe.Util.(member "download_url" att0 |> to_string)
  in
  let delete_url = Yojson.Safe.Util.(member "delete_url" att0 |> to_string) in
  let r_dl = Client.get client download_url in
  Client.assert_status 200 r_dl;
  Alcotest.(check string)
    "downloaded attachment contents" "Hello from Melange attachment test"
    r_dl.body;
  let r_del =
    Client.request client
      ~headers:[ ("X-Inertia", "true") ]
      Camavel_shared.Route.Method.DELETE delete_url
  in
  Client.assert_status 303 r_del;
  let r_after_del = Client.get_inertia client edit_loc in
  let after_del_page =
    Client.assert_inertia_component "Posts/Edit" r_after_del
  in
  Alcotest.(check int)
    "0 attachments after delete" 0
    Yojson.Safe.Util.(
      member "attachments" after_del_page.props |> to_list |> List.length);

  (* 6. React Refresh preamble emitted in dev mode with react_refresh = true *)
  let dev_origin = "http://127.0.0.1:18351" in
  let dev_env = make_env ~sw ~stdenv ~pool ~dev_vite_origin:dev_origin () in
  let dev_assets =
    Result.get_ok
      (Inertia.Vite.resolve ~entry_key:"resources/js/app.js"
         ~public_dir:"/unused" ~dev_vite_origin:(Some dev_origin) ())
  in
  let dev_handler = make_handler ~inertia_assets:dev_assets dev_env in
  let author =
    Starter_test_support.Factories.User_factory.create ~email:"dev@example.com"
      pool
  in
  let dev_client =
    Client.make ~sw dev_handler
    |> Auth_harness.acting_as ~store:dev_env.sessions ~clock:dev_env.clock
         {
           user_id = author.id;
           email = author.email;
           email_verified_at = author.email_verified_at;
         }
  in
  let r_dev_html = Client.get_route dev_client Web_paths.posts_edit post_id in
  (* Author does not own melange@example.com's post, so check /posts index instead *)
  ignore r_dev_html;
  let r_dev_idx = Client.get_route dev_client Web_paths.posts_index () in
  Client.assert_status 200 r_dev_idx;
  Alcotest.(check bool)
    "dev HTML includes /@react-refresh preamble" true
    (contains_sub ~haystack:r_dev_idx.body
       ~needle:"http://127.0.0.1:18351/@react-refresh"
    && contains_sub ~haystack:r_dev_idx.body
         ~needle:"http://127.0.0.1:18351/resources/js/app.js")

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_starter_melange"
    [
      ( "starter_melange",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "Auth, Posts CRUD, 3-state Patch.t, optimistic locking, attachments, \
           and React Refresh HTML"
          test_auth_posts_patch_locking_and_attachments );
    ]
