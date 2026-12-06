(* MIT License. Feature tests for typed mailables, transactional outbox, Dev_inspector, and Mail_assertions. *)

module Mail = Camavel.Mail
module Client = Camavel_test.Test_client
module Auth_harness = Camavel_test.Auth_harness
module Mail_assert = Camavel_test.Mail_assertions
module Db_harness = Camavel_test.Db_harness
module Inertia = Camavel_inertia
module Ids = Starter_shared.Ids

let migrations_dir =
  let candidates =
    [
      "starter/database/migrations";
      "../../database/migrations";
      "../database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> "../../database/migrations"

let with_temp_dir stdenv prefix f =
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
    (fun () -> f ~path_str ~dir)

let contains_sub ~needle haystack =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let header_opt headers name =
  let target = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) -> if String.lowercase_ascii k = target then Some v else None)
    headers

let count_table pool table =
  let req =
    Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64)
      ~oneshot:true
      ("SELECT COUNT(*) FROM " ^ table)
  in
  Camavel_db.Query.On_pool.find pool req ()

let with_sqlite_in_eio ~stdenv ~sw f =
  let db_path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_mail_feat_%d_%d.sqlite3" (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1_000_000.0) mod 1_000_000))
  in
  let uri = Uri.of_string ("sqlite3://" ^ db_path) in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun p -> if Sys.file_exists p then try Sys.remove p with _ -> ())
        [
          db_path; db_path ^ "-wal"; db_path ^ "-shm"; db_path ^ ".migrate.lock";
        ])
    (fun () ->
      Db_harness.apply_migrations_dir ~sw ~stdenv ~migrations_dir ~uri;
      let pool_cfg = Camavel_db.Pool.default_config ~max_size:4 uri in
      Camavel_db.Pool.with_pool ~sw ~clock:(Eio.Stdenv.clock stdenv) ~stdenv
        ~config:pool_cfg (fun pool ->
          Fun.protect
            ~finally:(fun () ->
              Eio.Cancel.protect (fun () ->
                  Camavel_db.Pool.drain pool ~timeout_s:1.0;
                  Camavel_db.Pool.close pool))
            (fun () -> f pool)))

let make_env ~sw ~stdenv ~clock ~pool ?(app_env = Camavel.Config.App_env.Test)
    ?mail_capture_dir ?mail () =
  let base_cfg =
    Camavel.Config.make_test ~app_env
      ~session_driver:Camavel_http.Session_store.Database ()
  in
  let config =
    match mail_capture_dir with
    | Some dir -> { base_cfg with mail_capture_dir = dir }
    | None -> base_cfg
  in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 (Eio.Stdenv.domain_mgr stdenv)
  in
  Camavel.Env.make ~config ~clock ~fs:(Eio.Stdenv.fs stdenv)
    ~net:(Eio.Stdenv.net stdenv) ~executor_pool ~db:pool ?mail ()

let sample_user_id =
  Result.get_ok (Ids.User_id.of_string "019398d1-4a10-7000-8000-000000000001")

let sample_post_id =
  Result.get_ok (Ids.Post_id.of_string "019398d1-4a10-7000-8000-000000000002")

let sample_team_slug = Result.get_ok (Ids.Team_slug.of_string "acme")

let sample_welcome_payload : Starter_app.Mail.Welcome_mail.payload =
  {
    user_id = sample_user_id;
    recipient_email = "nora@acme-editorial.test";
    display_name = Some "Nora Vance";
  }

(* 1. Send_now_tx_guard *)
let test_send_now_tx_guard () =
  Db_harness.with_sqlite_pool ~migrations_dir (fun pool _uri ->
      let config = Camavel.Config.make_test () in
      let fake_h = Mail.Fake.make () in
      let fake = Mail.Fake.service fake_h in
      Alcotest.(check bool)
        "is_active_in_fiber false outside Tx" false
        (Camavel_db.Tx.is_active_in_fiber ());
      (* Outside Tx: send_now delivers cleanly *)
      let receipt =
        Result.get_ok
          (Mail.send_now ~config fake Starter_app.Mail.Welcome_mail.mailable
             sample_welcome_payload)
      in
      Alcotest.(check string) "fake driver receipt" "fake" receipt.driver;
      Mail_assert.assert_sent_count 1 fake_h;
      Mail.Fake.clear fake_h;
      (* Inside Tx: send_now rejects immediately without touching transport *)
      let tx_res =
        Camavel_db.Tx.transaction pool (fun _tx ->
            Alcotest.(check bool)
              "is_active_in_fiber true inside Tx" true
              (Camavel_db.Tx.is_active_in_fiber ());
            let send_res =
              Mail.send_now ~config fake Starter_app.Mail.Welcome_mail.mailable
                sample_welcome_payload
            in
            Ok send_res)
      in
      (match tx_res with
      | Ok (Error `Mail_io_inside_transaction) -> ()
      | _ ->
          Alcotest.fail
            "Expected Error `Mail_io_inside_transaction inside Tx.transaction");
      Alcotest.(check bool)
        "is_active_in_fiber false again after Tx" false
        (Camavel_db.Tx.is_active_in_fiber ());
      Mail_assert.assert_nothing_sent fake_h)

(* 2. Starter_mailables *)
let test_starter_mailables () =
  let base_cfg = Camavel.Config.make_test () in
  let cfg = { base_cfg with app_url = "https://editorial.camavel.test" } in
  let ctx = Result.get_ok (Mail.Render_context.of_config cfg) in

  (* Welcome_mail escapes untrusted HTML display_name and links via Config.app_url *)
  let welcome_msg =
    Result.get_ok
      (Mail.Mailable.to_message ~ctx Starter_app.Mail.Welcome_mail.mailable
         {
           user_id = sample_user_id;
           recipient_email = "ada@example.com";
           display_name = Some "<script>alert('xss')</script> & Ada";
         })
  in
  Mail_assert.assert_both_bodies_present welcome_msg;
  let welcome_html = Option.get welcome_msg.html_body in
  Alcotest.(check bool)
    "Welcome_mail escapes script tag" false
    (contains_sub ~needle:"<script>" welcome_html);
  Alcotest.(check bool)
    "Welcome_mail has escaped entity" true
    (contains_sub ~needle:"&lt;script&gt;" welcome_html);
  let welcome_link =
    Mail_assert.find_link_matching ~substring:"/posts" welcome_msg
  in
  Alcotest.(check string)
    "Welcome_mail uses Config.app_url" "https://editorial.camavel.test/posts"
    welcome_link;

  (* Password_reset_mail validates reset token and uses Config.app_url only *)
  let valid_token = "rsk_9d4e2f8a1b7c6031f5a8e2049b1d7c3e9a01" in
  let reset_msg =
    Result.get_ok
      (Mail.Mailable.to_message ~ctx
         Starter_app.Mail.Password_reset_mail.mailable
         {
           user_id = sample_user_id;
           recipient_email = "ada@example.com";
           reset_token_plain = valid_token;
           expires_in_minutes = Result.get_ok (Ids.Int32_count.of_int 60);
           request_id = "req_019398f2a4b07d12";
         })
  in
  Mail_assert.assert_both_bodies_present reset_msg;
  let reset_link =
    Mail_assert.find_link_matching ~substring:"/reset-password?token=" reset_msg
  in
  Alcotest.(check string)
    "Password_reset_mail link derived strictly from Config.app_url"
    ("https://editorial.camavel.test/reset-password?token=" ^ valid_token)
    reset_link;
  Alcotest.(check bool)
    "Password_reset_mail rejects short/malformed reset token" true
    (Result.is_error
       (Starter_app.Mail.Password_reset_mail.reset_url ~app_url:cfg.app_url
          ~reset_token_plain:"too-short"));
  Alcotest.(check bool)
    "Password_reset_mail rejects javascript: injection in token" true
    (Result.is_error
       (Starter_app.Mail.Password_reset_mail.reset_url ~app_url:cfg.app_url
          ~reset_token_plain:"javascript:alert(1)_______________________"));

  (* Post_published_mail escapes title/subtitle and links to edit URL *)
  let post_msg =
    Result.get_ok
      (Mail.Mailable.to_message ~ctx
         Starter_app.Mail.Post_published_mail.mailable
         {
           post_id = sample_post_id;
           team_slug = sample_team_slug;
           post_title = "Release <img src=x onerror=alert(1)> Notes";
           post_subtitle = Some "Sub \"quoted\" & <b>bold</b>";
           author_email = "editor@example.com";
           recipient_email = "subscriber@example.com";
           version = Result.get_ok (Ids.Int32_count.of_int 3);
         })
  in
  Mail_assert.assert_both_bodies_present post_msg;
  let post_html = Option.get post_msg.html_body in
  Alcotest.(check bool)
    "Post_published_mail escapes img tag" false
    (contains_sub ~needle:"<img " post_html);
  Alcotest.(check bool)
    "Post_published_mail escapes subtitle bold tag" false
    (contains_sub ~needle:"<b>bold</b>" post_html);
  let post_link =
    Mail_assert.find_link_matching ~substring:"/posts/" post_msg
  in
  Alcotest.(check bool)
    "Post_published_mail link uses Config.app_url" true
    (String.starts_with ~prefix:"https://editorial.camavel.test/posts/"
       post_link);

  (* Mail_layout rejects javascript: CTA URLs *)
  let rejected_js =
    try
      ignore
        (Starter_app.Mail.Mail_layout.render_card ~app_name:"Camavel"
           ~eyebrow:"Test" ~heading:"Test" ~paragraphs:[] ~cta_label:"Click"
           ~cta_href:"javascript:alert(1)" ~footer_note:"Footer");
      false
    with Invalid_argument _ -> true
  in
  Alcotest.(check bool)
    "Mail_layout rejects javascript: cta_href" true rejected_js

(* 3. Dev_inspector_nonprod *)
let test_dev_inspector_nonprod () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  with_temp_dir stdenv "camavel_dev_insp" @@ fun ~path_str ~dir ->
  with_sqlite_in_eio ~stdenv ~sw @@ fun pool ->
  let clock = Eio.Stdenv.clock stdenv in
  let capture_dir = Filename.concat path_str "mail-capture" in
  let env =
    make_env ~sw ~stdenv ~clock ~pool
      ~app_env:Camavel.Config.App_env.Development ~mail_capture_dir:capture_dir
      ()
  in
  let token = "rsk_9d4e2f8a1b7c6031f5a8e2049b1d7c3e9a01" in
  ignore
    (Result.get_ok
       (Mail.send_now ~config:env.config env.mail
          Starter_app.Mail.Password_reset_mail.mailable
          {
            user_id = sample_user_id;
            recipient_email = "nora@acme-editorial.test";
            reset_token_plain = token;
            expires_in_minutes = Result.get_ok (Ids.Int32_count.of_int 60);
            request_id = "req_dev_inspector_1";
          }));
  let entries =
    Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail-capture")
  in
  Alcotest.(check int) "1 captured file on disk" 1 (List.length entries);
  let entry_id = (List.hd entries).id in
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"dev-v1" ())
      ~password_cost:Auth_harness.fast_password_cost env
  in
  let client = Client.make ~sw handler in

  (* GET /_dev/mail HTML *)
  let r_inbox_html = Client.get client "/_dev/mail" in
  Client.assert_status 200 r_inbox_html;
  Client.assert_html_contains "APP_ENV=development" r_inbox_html;
  Client.assert_html_contains "[Camavel] Reset your password" r_inbox_html;

  (* GET /_dev/mail JSON *)
  let r_inbox_json =
    Client.get client ~headers:[ ("Accept", "application/json") ] "/_dev/mail"
  in
  Client.assert_status 200 r_inbox_json;
  let j_inbox = Yojson.Safe.from_string r_inbox_json.body in
  Alcotest.(check int)
    "inbox JSON schemaVersion=1" 1
    Yojson.Safe.Util.(member "schemaVersion" j_inbox |> to_int);
  Alcotest.(check int)
    "inbox JSON count=1" 1
    Yojson.Safe.Util.(member "count" j_inbox |> to_int);

  (* GET /_dev/mail/:id HTML preview with sandboxed iframe & extracted action link *)
  let r_detail = Client.get client ("/_dev/mail/" ^ entry_id) in
  Client.assert_status 200 r_detail;
  Client.assert_html_contains "<iframe sandbox=\"\" srcdoc=\"" r_detail;
  Client.assert_html_contains ("/reset-password?token=" ^ token) r_detail;

  (* GET /_dev/mail/:id?tab=text and ?tab=headers *)
  let r_text = Client.get client ("/_dev/mail/" ^ entry_id ^ "?tab=text") in
  Client.assert_status 200 r_text;
  Client.assert_html_contains "Plain text body" r_text;
  let r_hdrs = Client.get client ("/_dev/mail/" ^ entry_id ^ "?tab=headers") in
  Client.assert_status 200 r_hdrs;
  Client.assert_html_contains "X-Camavel-Mailable" r_hdrs;
  Client.assert_html_contains "MIME-Version: 1.0" r_hdrs;

  (* GET /_dev/mail/:id?format=eml *)
  let r_eml = Client.get client ("/_dev/mail/" ^ entry_id ^ "?format=eml") in
  Client.assert_status 200 r_eml;
  Alcotest.(check bool)
    "eml content-type is message/rfc822" true
    (contains_sub ~needle:"message/rfc822"
       (Option.value ~default:"" (header_opt r_eml.headers "Content-Type")));
  Client.assert_html_contains "multipart/alternative" r_eml;

  (* Traversal and invalid IDs return 404 *)
  let r_trav1 = Client.get client "/_dev/mail/..%2F..%2F.env" in
  Client.assert_status 404 r_trav1;
  let r_trav2 = Client.get client "/_dev/mail/bad-id" in
  Client.assert_status 404 r_trav2;

  (* Cross-site DELETE /_dev/mail rejected with 419 without deleting files *)
  let r_cross =
    Client.delete client ~with_csrf:false
      ~headers:
        [ ("Origin", "https://evil.example"); ("Sec-Fetch-Site", "cross-site") ]
      "/_dev/mail"
  in
  Client.assert_status 419 r_cross;
  Alcotest.(check int)
    "captured file survives cross-site DELETE" 1
    (List.length
       (Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail-capture")));

  (* CSRF-verified DELETE /_dev/mail clears all captured deliveries *)
  let xsrf =
    match Client.cookie client Camavel_http.Csrf.xsrf_cookie_name with
    | Some tok -> tok
    | None -> Alcotest.fail "Missing XSRF-TOKEN cookie after GET /_dev/mail"
  in
  let r_del =
    Client.delete client ~with_csrf:false
      ~headers:
        [
          ("Accept", "application/json");
          ("Origin", "http://127.0.0.1:8000");
          ("X-CSRF-Token", xsrf);
        ]
      "/_dev/mail"
  in
  Client.assert_status 200 r_del;
  let j_del = Yojson.Safe.from_string r_del.body in
  Alcotest.(check int)
    "DELETE cleared 1 message" 1
    Yojson.Safe.Util.(member "cleared" j_del |> to_int);
  Alcotest.(check int)
    "0 files remain after DELETE /_dev/mail" 0
    (List.length
       (Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail-capture")))

(* 4. Dev_inspector_prod_404 *)
let test_dev_inspector_prod_404 () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  with_temp_dir stdenv "camavel_prod_404" @@ fun ~path_str ~dir ->
  with_sqlite_in_eio ~stdenv ~sw @@ fun pool ->
  let clock = Eio.Stdenv.clock stdenv in
  let capture_dir = Filename.concat path_str "mail-capture" in
  (* Seed one captured file on disk before switching to production *)
  let dev_cfg =
    { (Camavel.Config.make_test ()) with mail_capture_dir = capture_dir }
  in
  let capture_drv =
    Mail.Capture_driver.make ~fs:dir ~clock ~dir:"mail-capture" ()
  in
  ignore
    (Result.get_ok
       (Mail.send_now ~config:dev_cfg capture_drv
          Starter_app.Mail.Welcome_mail.mailable sample_welcome_payload));
  let seeded =
    Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail-capture")
  in
  Alcotest.(check int) "1 seeded file" 1 (List.length seeded);
  let seeded_id = (List.hd seeded).id in

  let prod_env =
    make_env ~sw ~stdenv ~clock ~pool ~app_env:Camavel.Config.App_env.Production
      ~mail_capture_dir:capture_dir ()
  in
  let check_404_no_store label (resp : Client.test_response) =
    Client.assert_status 404 resp;
    let cc =
      Option.value ~default:"" (header_opt resp.headers "Cache-Control")
    in
    Alcotest.(check bool)
      (label ^ " has Cache-Control containing no-store")
      true
      (contains_sub ~needle:"no-store" cc)
  in

  (* A. Full Starter_app router dispatch with APP_ENV=production *)
  let prod_router =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"prod-v1" ())
      ~password_cost:Auth_harness.fast_password_cost prod_env
  in
  let c_router = Client.make ~sw prod_router in
  check_404_no_store "router GET /_dev/mail" (Client.get c_router "/_dev/mail");
  check_404_no_store "router GET /_dev/mail/:id"
    (Client.get c_router ("/_dev/mail/" ^ seeded_id));
  check_404_no_store "router DELETE /_dev/mail"
    (Client.delete c_router ~with_csrf:false "/_dev/mail");

  (* B. Direct Dev_inspector.handler invocation with APP_ENV=production *)
  let direct_handler =
    Mail.Dev_inspector.handler ~config:prod_env.config ~fs:prod_env.fs ()
  in
  let c_direct = Client.make ~sw direct_handler in
  check_404_no_store "direct GET /_dev/mail" (Client.get c_direct "/_dev/mail");
  check_404_no_store "direct GET /_dev/mail/:id"
    (Client.get c_direct ("/_dev/mail/" ^ seeded_id));
  check_404_no_store "direct DELETE /_dev/mail"
    (Client.delete c_direct ~with_csrf:false "/_dev/mail");

  (* Seeded file untouched on disk *)
  let after =
    Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail-capture")
  in
  Alcotest.(check int) "seeded file still on disk" 1 (List.length after)

(* 5. Queue_commit_dual_db *)
let run_queue_commit _dialect pool =
  (* Eager validation rejects invalid recipient before inserting anything *)
  let bad_payload =
    {
      sample_welcome_payload with
      recipient_email = "bad@example.com\r\nBcc: spy@evil.test";
    }
  in
  let raised_invalid =
    try
      ignore
        (Camavel_db.Tx.transaction pool (fun tx ->
             ignore
               (Mail.queue tx Starter_app.Mail.Welcome_mail.mailable bad_payload);
             Ok ()));
      false
    with Mail.Invalid_mailable (`Invalid_recipient _) -> true
  in
  Alcotest.(check bool)
    "Mail.queue eagerly raises Invalid_mailable on CRLF recipient" true
    raised_invalid;
  Alcotest.(check int64)
    "0 jobs after eager reject" 0L (count_table pool "jobs");
  Alcotest.(check int64)
    "0 audit rows after eager reject" 0L
    (count_table pool "mail_outbox_audit");

  (* Committed transaction persists jobs (queue='mail') + mail_outbox_audit (status='queued') *)
  let job_id =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           let jid =
             Mail.queue tx Starter_app.Mail.Welcome_mail.mailable
               sample_welcome_payload
           in
           Ok jid))
  in
  Alcotest.(check int64) "1 job row committed" 1L (count_table pool "jobs");
  Alcotest.(check int64)
    "1 mail_outbox_audit row committed" 1L
    (count_table pool "mail_outbox_audit");
  let audit = Option.get (Mail.Outbox.find_by_job_id pool job_id) in
  Alcotest.(check string)
    "audit mailable_name" "auth.welcome" audit.mailable_name;
  Alcotest.(check string) "audit queue" "mail" audit.queue;
  Alcotest.(check string)
    "audit recipient_to" "nora@acme-editorial.test" audit.recipient_to;
  Alcotest.(check bool)
    "audit status is Queued" true
    (audit.status = Mail.Outbox.Queued);
  let recent = Mail.Outbox.list_recent pool ~limit:10 () in
  Alcotest.(check int) "list_recent returns 1 row" 1 (List.length recent)

(* 6. Queue_rollback_and_cancel_dual_db *)
let run_queue_rollback_and_cancel _dialect pool =
  (* A. Callback returns Error _ *)
  let r_err =
    Camavel_db.Tx.transaction pool (fun tx ->
        ignore
          (Mail.queue tx Starter_app.Mail.Welcome_mail.mailable
             sample_welcome_payload);
        Error `Business_abort)
  in
  Alcotest.(check bool)
    "Error rollback returned" true
    (r_err = Error `Business_abort);
  Alcotest.(check int64)
    "0 jobs after Error rollback" 0L (count_table pool "jobs");
  Alcotest.(check int64)
    "0 audit rows after Error rollback" 0L
    (count_table pool "mail_outbox_audit");

  (* B. Unique constraint violation inside same transaction *)
  let dup_user_id =
    Result.get_ok (Ids.User_id.of_string "019398d1-4a10-7000-8000-000000000099")
  in
  ignore
    (Camavel_db.Tx.transaction pool (fun tx ->
         let sql =
           match Camavel_db.Tx.dialect tx with
           | Camavel_db.Dialect.Postgres ->
               "INSERT INTO users (id, email, password_hash) VALUES (?::uuid, \
                ?, ?)"
           | Camavel_db.Dialect.Sqlite ->
               "INSERT INTO users (id, email, password_hash) VALUES (?, ?, ?)"
         in
         let req =
           Caqti_request.Infix.(
             Caqti_type.(t3 string string string) ->. Caqti_type.unit)
             ~oneshot:true sql
         in
         Camavel_db.Query.exec tx req
           (Ids.User_id.to_string dup_user_id, "dup@example.com", "hash");
         Ok ()));
  let raised_db_err =
    try
      ignore
        (Camavel_db.Tx.transaction pool (fun tx ->
             ignore
               (Mail.queue tx Starter_app.Mail.Welcome_mail.mailable
                  sample_welcome_payload);
             let sql =
               match Camavel_db.Tx.dialect tx with
               | Camavel_db.Dialect.Postgres ->
                   "INSERT INTO users (id, email, password_hash) VALUES \
                    (?::uuid, ?, ?)"
               | Camavel_db.Dialect.Sqlite ->
                   "INSERT INTO users (id, email, password_hash) VALUES (?, ?, \
                    ?)"
             in
             let req =
               Caqti_request.Infix.(
                 Caqti_type.(t3 string string string) ->. Caqti_type.unit)
                 ~oneshot:true sql
             in
             Camavel_db.Query.exec tx req
               (Ids.User_id.to_string dup_user_id, "dup@example.com", "hash");
             Ok ()));
      false
    with Camavel_db.Error.Db_error _ -> true
  in
  Alcotest.(check bool) "unique violation raised Db_error" true raised_db_err;
  Alcotest.(check int64)
    "0 jobs after unique violation rollback" 0L (count_table pool "jobs");
  Alcotest.(check int64)
    "0 audit rows after unique violation rollback" 0L
    (count_table pool "mail_outbox_audit");

  (* C. Arbitrary OCaml exception raised inside Tx *)
  let raised_exn =
    try
      ignore
        (Camavel_db.Tx.transaction pool (fun tx ->
             ignore
               (Mail.queue tx Starter_app.Mail.Welcome_mail.mailable
                  sample_welcome_payload);
             failwith "simulated crash"));
      false
    with Failure _ -> true
  in
  Alcotest.(check bool) "Failure exception propagated" true raised_exn;
  Alcotest.(check int64)
    "0 jobs after exception rollback" 0L (count_table pool "jobs");
  Alcotest.(check int64)
    "0 audit rows after exception rollback" 0L
    (count_table pool "mail_outbox_audit");

  (* D. Eio.Cancel.Cancelled inside Tx *)
  let cancelled_ok =
    try
      Eio.Switch.run (fun sw ->
          let ready, set_ready = Eio.Promise.create () in
          Eio.Fiber.fork ~sw (fun () ->
              ignore
                (Camavel_db.Tx.transaction pool (fun tx ->
                     ignore
                       (Mail.queue tx Starter_app.Mail.Welcome_mail.mailable
                          sample_welcome_payload);
                     Eio.Promise.resolve set_ready ();
                     Eio.Fiber.await_cancel ())));
          Eio.Promise.await ready;
          Eio.Switch.fail sw Exit);
      false
    with Exit -> true
  in
  Alcotest.(check bool) "Switch cancellation triggered" true cancelled_ok;
  Alcotest.(check int64)
    "0 jobs after Eio.Cancel.Cancelled rollback" 0L (count_table pool "jobs");
  Alcotest.(check int64)
    "0 audit rows after Eio.Cancel.Cancelled rollback" 0L
    (count_table pool "mail_outbox_audit")

(* 7. Outbox_worker_and_idempotency *)
let run_outbox_worker_and_idempotency _dialect pool =
  let config = Camavel.Config.make_test () in
  let fake_h = Mail.Fake.make () in
  let fake = Mail.Fake.service fake_h in
  let registry = Camavel_db.Jobs.Registry.create () in
  Starter_app.Mail.Mail_registry.register_all registry ~config ~mail:fake;
  Alcotest.(check bool)
    "auth.welcome registered" true
    (Camavel_db.Jobs.Registry.has registry "camavel.mail:auth.welcome");
  Alcotest.(check bool)
    "auth.password_reset registered" true
    (Camavel_db.Jobs.Registry.has registry "camavel.mail:auth.password_reset");
  Alcotest.(check bool)
    "posts.published registered" true
    (Camavel_db.Jobs.Registry.has registry "camavel.mail:posts.published");

  (* Duplicate enqueue with same idempotency_key returns existing Job_id without duplicate job *)
  let jid1, jid2 =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           let a =
             Mail.queue tx Starter_app.Mail.Welcome_mail.mailable
               sample_welcome_payload
           in
           let b =
             Mail.queue tx Starter_app.Mail.Welcome_mail.mailable
               sample_welcome_payload
           in
           Ok (a, b)))
  in
  Alcotest.(check bool)
    "duplicate idempotency_key returns same Job_id" true
    (Mail.Job_id.equal jid1 jid2);
  Alcotest.(check int64) "only 1 job inserted" 1L (count_table pool "jobs");
  Alcotest.(check int64)
    "only 1 audit row inserted" 1L
    (count_table pool "mail_outbox_audit");

  (* Claim ready job and dispatch via Outbox.job_spec outside Db.Tx.t *)
  let claimed =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"worker-1" ~queues:[ "mail" ]
         ~lease_s:30.0)
  in
  Alcotest.(check string)
    "claimed job_name" "camavel.mail:auth.welcome" claimed.job_name;
  let spec =
    Mail.Outbox.job_spec ~config ~mail:fake
      Starter_app.Mail.Welcome_mail.mailable
  in
  let decoded =
    Result.get_ok
      (spec.decode_json (Yojson.Safe.from_string claimed.payload_json))
  in
  Result.get_ok (spec.handler pool decoded);
  Mail_assert.assert_sent_count 1 fake_h;
  let sent_msgs =
    Mail_assert.assert_mailable_sent Starter_app.Mail.Welcome_mail.mailable
      ~to_email:"nora@acme-editorial.test" fake_h
  in
  Mail_assert.assert_both_bodies_present (List.hd sent_msgs);

  (* Audit row transitioned to Sent with provider_message_id and sent_at *)
  let after = Option.get (Mail.Outbox.find_by_job_id pool jid1) in
  Alcotest.(check bool)
    "audit status is Sent" true
    (after.status = Mail.Outbox.Sent);
  Alcotest.(check (option string))
    "audit driver is fake" (Some "fake") after.driver;
  Alcotest.(check bool)
    "audit provider_message_id populated" true
    (Option.is_some after.provider_message_id);
  Alcotest.(check bool)
    "audit sent_at populated" true
    (Option.is_some after.sent_at);

  (* Redelivery / retry of same idempotency_key does not send twice *)
  Result.get_ok (spec.handler pool decoded);
  Mail_assert.assert_sent_count 1 fake_h;

  (* Transport failure marks audit row as Failed with last_error *)
  let fail_payload : Starter_app.Mail.Welcome_mail.payload =
    {
      user_id =
        Result.get_ok
          (Ids.User_id.of_string "019398d1-4a10-7000-8000-000000000055");
      recipient_email = "retry@acme-editorial.test";
      display_name = None;
    }
  in
  let fail_jid =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Ok
             (Mail.queue tx Starter_app.Mail.Welcome_mail.mailable fail_payload)))
  in
  Mail.Fake.fail_next fake_h (`Transport_failed "temporary relay timeout");
  (match spec.handler pool fail_payload with
  | Error msg ->
      Alcotest.(check bool)
        "failure error mentions relay timeout" true
        (contains_sub ~needle:"temporary relay timeout" msg)
  | Ok () -> Alcotest.fail "Expected transport failure");
  let failed_row = Option.get (Mail.Outbox.find_by_job_id pool fail_jid) in
  Alcotest.(check bool)
    "audit status is Failed" true
    (failed_row.status = Mail.Outbox.Failed);
  Alcotest.(check bool)
    "audit last_error populated" true
    (Option.is_some failed_row.last_error)

(* 8. Mail_assertions_journey *)
let test_mail_assertions_journey () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  with_sqlite_in_eio ~stdenv ~sw @@ fun pool ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_796_510_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let fake_h = Mail.Fake.make ~clock () in
  let env =
    make_env ~sw ~stdenv ~clock ~pool ~mail:(Mail.Fake.service fake_h) ()
  in
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      ~password_cost:Auth_harness.fast_password_cost env
  in
  let client = Client.make ~sw handler in

  (* 1. Register user; no password reset email yet *)
  ignore (Client.get_inertia client "/register");
  let r_reg =
    Client.post_inertia client ~error_bag:"authRegister" "/register"
      (`Assoc
         [
           ("email", `String "ada@example.com");
           ("password", `String "initial-passphrase-123");
           ("password_confirmation", `String "initial-passphrase-123");
         ])
  in
  Client.assert_status 302 r_reg;
  Mail_assert.assert_nothing_sent fake_h;

  (* 2. Request password reset with forged Host header *)
  let c2 = Client.make ~sw handler in
  ignore (Client.get_inertia c2 "/forgot-password");
  let r_fp =
    Client.post_json c2
      ~headers:
        [
          ("Host", "evil.example");
          ("X-Forwarded-Host", "evil.example");
          ("X-Inertia", "true");
          ("X-Inertia-Version", "test-v1");
        ]
      "/forgot-password"
      (`Assoc [ ("email", `String "ada@example.com") ])
  in
  Client.assert_status 302 r_fp;

  (* 3. Inspect via Camavel_test.Mail_assertions *)
  Mail_assert.assert_sent_count 1 fake_h;
  let msg =
    Mail_assert.assert_sent_to ~subject_contains:"Reset your password"
      ~email:"ADA@EXAMPLE.COM" fake_h
  in
  Mail_assert.assert_not_sent_to ~email:"nobody@example.com" fake_h;
  let mailable_msgs =
    Mail_assert.assert_mailable_sent
      Starter_app.Mail.Password_reset_mail.mailable ~to_email:"ada@example.com"
      fake_h
  in
  Alcotest.(check int)
    "1 Password_reset_mail sent" 1
    (List.length mailable_msgs);
  Mail_assert.assert_both_bodies_present msg;
  let reset_link =
    Mail_assert.find_link_matching ~substring:"/reset-password?token=" msg
  in
  Alcotest.(check bool)
    "reset link uses Config.app_url (ignores forged Host)" true
    (String.starts_with ~prefix:"http://127.0.0.1:8000/reset-password?token="
       reset_link);
  Alcotest.(check bool)
    "reset link does not contain forged host" false
    (contains_sub ~needle:"evil.example" reset_link);

  (* 4. Follow extracted link token to complete password reset *)
  let token =
    Option.get (Uri.get_query_param (Uri.of_string reset_link) "token")
  in
  let r_rp =
    Client.post_inertia c2 ~error_bag:"authReset" "/reset-password"
      (`Assoc
         [
           ("token", `String token);
           ("password", `String "updated-passphrase-456");
           ("password_confirmation", `String "updated-passphrase-456");
         ])
  in
  Client.assert_status 302 r_rp;
  Client.assert_header "Location" "/login" r_rp

let () =
  Alcotest.run "test_mail_outbox_and_inspector"
    [
      ( "Send_now_tx_guard",
        [
          Alcotest.test_case
            "send_now succeeds outside Tx and rejects inside Tx" `Quick
            test_send_now_tx_guard;
        ] );
      ( "Starter_mailables",
        [
          Alcotest.test_case
            "Welcome, Password_reset, Post_published escaping and app_url"
            `Quick test_starter_mailables;
        ] );
      ( "Dev_inspector_nonprod",
        [
          Alcotest.test_case
            "GET /_dev/mail, /:id, sandboxed iframe, .eml, traversal 404, CSRF \
             DELETE"
            `Quick test_dev_inspector_nonprod;
        ] );
      ( "Dev_inspector_prod_404",
        [
          Alcotest.test_case
            "APP_ENV=production returns 404 no-store via router and direct \
             handler"
            `Quick test_dev_inspector_prod_404;
        ] );
      ( "Queue_commit_dual_db",
        Db_harness.dual_dialect_cases ~migrations_dir
          "Mail.queue eager validation and commit parity" run_queue_commit );
      ( "Queue_rollback_and_cancel_dual_db",
        Db_harness.dual_dialect_cases ~migrations_dir
          "Mail.queue rollback on Error, unique violation, exception, and \
           Eio.Cancel"
          run_queue_rollback_and_cancel );
      ( "Outbox_worker_and_idempotency",
        Db_harness.dual_dialect_cases ~migrations_dir
          "Outbox.job_spec send outside Tx, audit status, and idempotency"
          run_outbox_worker_and_idempotency );
      ( "Mail_assertions_journey",
        [
          Alcotest.test_case
            "end-to-end forgot-password with Mail_assertions and forged Host \
             defense"
            `Quick test_mail_assertions_journey;
        ] );
    ]
