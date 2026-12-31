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
  Db_harness.skip_unless_sqlite_returning ();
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
    ("https://editorial.camavel.test/reset-password?token=" ^ valid_token
   ^ "&email=ada@example.com")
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
  let inbox_csp =
    Option.value ~default:""
      (header_opt r_inbox_html.headers "Content-Security-Policy")
  in
  Alcotest.(check bool)
    "inspector HTML has strict Content-Security-Policy header" true
    (contains_sub ~needle:"default-src 'none'" inbox_csp
    && contains_sub ~needle:"frame-ancestors 'none'" inbox_csp);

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
  Client.assert_html_contains "Content-Security-Policy" r_detail;
  Client.assert_html_contains ("/reset-password?token=" ^ token) r_detail;

  (* Non-loopback client rejected with 403 by default, allowed with ~allow_remote_dev:true *)
  let direct_default =
    Mail.Dev_inspector.handler ~config:env.config ~fs:env.fs ()
  in
  let remote_req =
    Camavel_http.Request.make_test ~sw ~client_addr:"203.0.113.42"
      Camavel_shared.Route.Method.GET "/_dev/mail"
  in
  let remote_resp = direct_default remote_req in
  Alcotest.(check int)
    "non-loopback client_addr gets 403 on /_dev/mail" 403 remote_resp.status;
  let direct_allow_remote =
    Mail.Dev_inspector.handler ~config:env.config ~fs:env.fs
      ~allow_remote_dev:true ()
  in
  let remote_allowed_resp = direct_allow_remote remote_req in
  Alcotest.(check int)
    "non-loopback client_addr allowed when allow_remote_dev=true" 200
    remote_allowed_resp.status;

  (* F-063: a proxy on this machine forwards other people's requests. *)
  List.iter
    (fun (name, value) ->
      let forwarded_req =
        Camavel_http.Request.make_test ~sw ~client_addr:"127.0.0.1"
          ~headers:[ (name, value) ]
          Camavel_shared.Route.Method.GET "/_dev/mail"
      in
      Alcotest.(check int)
        (name ^ " is refused by default")
        403 (direct_default forwarded_req).status;
      Alcotest.(check int)
        (name ^ " is allowed with allow_remote_dev")
        200 (direct_allow_remote forwarded_req).status)
    [
      ("Forwarded", "for=203.0.113.42");
      ("X-Forwarded-For", "203.0.113.42");
      ("X-Forwarded-Host", "tunnel.example.test");
      ("X-Forwarded-Proto", "https");
      ("X-Real-IP", "203.0.113.42");
    ];

  (* POST /_dev/mail/clear without _method=DELETE returns 405 *)
  let r_bad_clear =
    Client.post_form client "/_dev/mail/clear" [ ("other", "1") ]
  in
  Client.assert_status 405 r_bad_clear;

  (* Sessionless DELETE /_dev/mail missing Origin and Referer fails closed with 419 *)
  let req_no_origin =
    Camavel_http.Request.make_test ~sw ~client_addr:"127.0.0.1"
      Camavel_shared.Route.Method.DELETE "/_dev/mail"
  in
  let resp_no_origin = direct_default req_no_origin in
  Alcotest.(check int)
    "sessionless DELETE missing Origin/Referer gets 419" 419
    resp_no_origin.status;

  (* Capture with Cc, Bcc, Reply-To surfaces all recipient fields in HTML & JSON *)
  let cc_msg : Mail.message =
    {
      from_ = { name = Some "Camavel"; email = "noreply@camavel.local" };
      to_ = [ { name = None; email = "primary@example.com" } ];
      cc = [ { name = None; email = "cc-team@example.com" } ];
      bcc = [ { name = None; email = "bcc-audit@example.com" } ];
      reply_to = Some { name = None; email = "support@example.com" };
      subject = "Recipient Visibility Check";
      text_body = "Plain text.";
      html_body = Some "<p>HTML</p>";
      headers = [ ("X-Camavel-Mailable", "test.recipients") ];
      idempotency_key = None;
    }
  in
  ignore (Result.get_ok (env.mail.send cc_msg));
  let entries_after_cc =
    Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail-capture")
  in
  let cc_id =
    (List.find
       (fun e ->
         e.Mail.Capture_driver.message.subject = "Recipient Visibility Check")
       entries_after_cc)
      .id
  in
  let r_cc_json =
    Client.get client
      ~headers:[ ("Accept", "application/json") ]
      ("/_dev/mail/" ^ cc_id)
  in
  Client.assert_status 200 r_cc_json;
  let j_cc = Yojson.Safe.from_string r_cc_json.body in
  Alcotest.(check (list string))
    "detail JSON exposes cc" [ "cc-team@example.com" ]
    Yojson.Safe.Util.(member "cc" j_cc |> to_list |> List.map to_string);
  Alcotest.(check (list string))
    "detail JSON exposes bcc"
    [ "bcc-audit@example.com" ]
    Yojson.Safe.Util.(member "bcc" j_cc |> to_list |> List.map to_string);
  Alcotest.(check (option string))
    "detail JSON exposes replyTo" (Some "support@example.com")
    Yojson.Safe.Util.(member "replyTo" j_cc |> to_string_option);
  let r_cc_html = Client.get client ("/_dev/mail/" ^ cc_id) in
  Client.assert_status 200 r_cc_html;
  Client.assert_html_contains "cc-team@example.com" r_cc_html;
  Client.assert_html_contains "bcc-audit@example.com" r_cc_html;
  Client.assert_html_contains "support@example.com" r_cc_html;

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
    "captured files survive cross-site DELETE" 2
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
    "DELETE cleared 2 messages" 2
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
      ~mail_capture_dir:capture_dir ~mail:capture_drv ()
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
let test_mail_assertions_journey _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_796_510_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let fake_h = Mail.Fake.make ~clock () in
  let fake = Mail.Fake.service fake_h in
  let env = make_env ~sw ~stdenv ~clock ~pool ~mail:fake () in
  let registry = Camavel_db.Jobs.Registry.create () in
  Starter_app.Mail.Mail_registry.register_all registry ~config:env.config
    ~mail:fake;
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:(Inertia.Vite.test_stub ~asset_version:"test-v1" ())
      ~password_cost:Auth_harness.fast_password_cost env
  in
  let client = Client.make ~sw handler in

  (* 1. Register user; Welcome_mail is queued in outbox (0 sync sends yet) and delivered via worker *)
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
  Alcotest.(check int64)
    "registration queued 1 Welcome_mail job" 1L (count_table pool "jobs");
  let welcome_job =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"journey-w" ~queues:[ "mail" ]
         ~lease_s:30.0)
  in
  Result.get_ok (Camavel_db.Jobs.run_record pool registry welcome_job);
  ignore
    (Mail_assert.assert_mailable_sent Starter_app.Mail.Welcome_mail.mailable
       ~to_email:"ada@example.com" fake_h);

  (* 1b. Creating a post with publish_now=true queues Post_published_mail cleanly *)
  let r_pub_now =
    Client.post_inertia client ~error_bag:"postCreate" "/posts"
      (`Assoc
         [
           ("title", `String "Published On Create");
           ("slug", `String "published-on-create");
           ("subtitle", `Null);
           ("body", `String "Published immediately.");
           ("publish_now", `Bool true);
         ])
  in
  Client.assert_status 302 r_pub_now;
  let pub_job =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"journey-w" ~queues:[ "mail" ]
         ~lease_s:30.0)
  in
  Result.get_ok (Camavel_db.Jobs.run_record pool registry pub_job);
  ignore
    (Mail_assert.assert_mailable_sent
       Starter_app.Mail.Post_published_mail.mailable ~to_email:"ada@example.com"
       fake_h);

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
  Alcotest.(check int)
    "reset mail is queued" 1
    (Starter_test_support.Queued_mail.run env);

  (* 3. Inspect via Camavel_test.Mail_assertions *)
  Mail_assert.assert_sent_count 3 fake_h;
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
  Alcotest.(check (option string))
    "reset link preserves email query parameter" (Some "ada@example.com")
    (Uri.get_query_param (Uri.of_string reset_link) "email");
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
  Client.assert_header "Location" "/login" r_rp;

  (* 5. Mail_assertions checks cc and bcc in assert_not_sent_to and assert_sent_to ~include_cc_bcc:true *)
  let cc_fake_h = Mail.Fake.make ~clock () in
  let cc_fake = Mail.Fake.service cc_fake_h in
  ignore
    (Result.get_ok
       (cc_fake.send
          {
            from_ = { name = Some "Camavel"; email = "noreply@camavel.local" };
            to_ = [ { name = None; email = "primary@example.com" } ];
            cc = [ { name = None; email = "copied@example.com" } ];
            bcc = [ { name = None; email = "secret-bcc@example.com" } ];
            reply_to = None;
            subject = "CC/BCC check";
            html_body = Some "<!DOCTYPE html><p>Hi</p>";
            text_body = "Hi";
            headers = [];
            idempotency_key = None;
          }));
  ignore
    (Mail_assert.assert_sent_to ~include_cc_bcc:true ~email:"copied@example.com"
       cc_fake_h);
  ignore
    (Mail_assert.assert_sent_to ~include_cc_bcc:true
       ~email:"secret-bcc@example.com" cc_fake_h);
  let bcc_caught =
    try
      Mail_assert.assert_not_sent_to ~email:"secret-bcc@example.com" cc_fake_h;
      false
    with _ -> true
  in
  Alcotest.(check bool)
    "assert_not_sent_to catches bcc recipients" true bcc_caught

(* 9. Outbox_hardening_dual_db *)
let run_outbox_hardening dialect pool =
  let config = Camavel.Config.make_test () in
  let fake_h = Mail.Fake.make () in
  let fake = Mail.Fake.service fake_h in

  (* A. Eager body validation in Mail.queue_checked rejects empty render_text with 0 DB rows *)
  let empty_text_mailable : string Mail.Mailable.t =
    Mail.Mailable.make ~name:"test.empty_text"
      ~contract:Camavel_shared.Contract.string
      ~envelope:(fun email ->
        match Mail.Address.make email with
        | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
        | Ok addr -> Mail.Envelope.make ~to_:[ addr ] ~subject:"Hi" ())
      ~render_html:(fun _ _ -> Camavel_html.(p [] [ text "ok" ]))
      ~render_text:(fun _ _ -> "   ")
      ()
  in
  let empty_res =
    Camavel_db.Tx.transaction pool (fun tx ->
        Ok (Mail.queue_checked tx empty_text_mailable "ada@example.com"))
  in
  (match empty_res with
  | Ok (Error `Empty_text_body) -> ()
  | _ -> Alcotest.fail "Expected Mail.queue_checked Error `Empty_text_body");
  Alcotest.(check int64)
    "0 jobs after empty render_text rejection" 0L (count_table pool "jobs");
  Alcotest.(check int64)
    "0 audit rows after empty render_text rejection" 0L
    (count_table pool "mail_outbox_audit");

  (* B. Sensitive mailable fails closed without ~app_key and encrypts payload at rest with ~app_key *)
  let secret_token = "rsk_0123456789abcdef0123456789abcdef0123" in
  let reset_payload : Starter_app.Mail.Password_reset_mail.payload =
    {
      user_id = sample_user_id;
      recipient_email = "nora@acme-editorial.test";
      reset_token_plain = secret_token;
      expires_in_minutes = Result.get_ok (Ids.Int32_count.of_int 60);
      request_id = "req_sealed_outbox_1";
    }
  in
  let failed_without_key =
    try
      ignore
        (Camavel_db.Tx.transaction pool (fun tx ->
             ignore
               (Mail.queue tx Starter_app.Mail.Password_reset_mail.mailable
                  reset_payload);
             Ok ()));
      false
    with Mail.Invalid_mailable (`Invalid_header _) -> true
  in
  Alcotest.(check bool)
    "sensitive Password_reset_mail fails closed without ~app_key" true
    failed_without_key;
  Alcotest.(check int64)
    "0 jobs after missing ~app_key" 0L (count_table pool "jobs");
  let reset_jid =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Ok
             (Mail.queue ~app_key:config.app_key tx
                Starter_app.Mail.Password_reset_mail.mailable reset_payload)))
  in
  let payload_req =
    Caqti_request.Infix.(Caqti_type.int64 ->! Caqti_type.string)
      ~oneshot:true "SELECT payload FROM jobs WHERE id = ?"
  in
  let stored_payload =
    Camavel_db.Query.On_pool.find pool payload_req
      (Mail.Job_id.to_int64 reset_jid)
  in
  Alcotest.(check bool)
    "jobs.payload contains sealedData envelope" true
    (contains_sub ~needle:"sealedData" stored_payload);
  Alcotest.(check bool)
    "jobs.payload contains zero plaintext reset token" false
    (contains_sub ~needle:secret_token stored_payload);
  let claimed_reset =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"w-reset" ~queues:[ "mail" ]
         ~lease_s:30.0)
  in
  let reset_spec =
    Mail.Outbox.job_spec ~config ~mail:fake
      Starter_app.Mail.Password_reset_mail.mailable
  in
  Result.get_ok (Camavel_db.Jobs.run_job pool reset_spec claimed_reset);
  ignore
    (Camavel_db.Jobs.complete pool ~job_id:claimed_reset.id ~worker_id:"w-reset");
  let reset_sent =
    Mail_assert.assert_mailable_sent
      Starter_app.Mail.Password_reset_mail.mailable
      ~to_email:"nora@acme-editorial.test" fake_h
  in
  let delivered_link =
    Mail_assert.find_link_matching ~substring:"/reset-password?token="
      (List.hd reset_sent)
  in
  Alcotest.(check bool)
    "decrypted outbox reset link contains original token" true
    (contains_sub ~needle:secret_token delivered_link);
  Mail.Fake.clear fake_h;

  (* C. Out-of-order non-idempotent job correlation via Jobs.run_job binds exact job_id *)
  let non_idem_mailable : string Mail.Mailable.t =
    Mail.Mailable.make ~name:"test.non_idempotent"
      ~contract:Camavel_shared.Contract.string
      ~envelope:(fun label ->
        let addr = Result.get_ok (Mail.Address.make "same@example.com") in
        Mail.Envelope.make ~to_:[ addr ] ~subject:("Notice " ^ label) ())
      ~render_html:(fun _ tag -> Camavel_html.(p [] [ text tag ]))
      ~render_text:(fun _ label -> "Notice " ^ label)
      ()
  in
  let jid_a, jid_b =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           let a = Mail.queue tx non_idem_mailable "first" in
           let b = Mail.queue tx non_idem_mailable "second" in
           Ok (a, b)))
  in
  let rec_a =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"w-a" ~queues:[ "mail" ]
         ~lease_s:30.0)
  in
  let rec_b =
    Option.get
      (Camavel_db.Jobs.claim_next pool ~worker_id:"w-b" ~queues:[ "mail" ]
         ~lease_s:30.0)
  in
  let non_idem_spec =
    Mail.Outbox.job_spec ~config ~mail:fake non_idem_mailable
  in
  (* Run second job before first job; audit row for jid_b must transition while jid_a stays Queued *)
  Result.get_ok (Camavel_db.Jobs.run_job pool non_idem_spec rec_b);
  let audit_a_mid = Option.get (Mail.Outbox.find_by_job_id pool jid_a) in
  let audit_b_mid = Option.get (Mail.Outbox.find_by_job_id pool jid_b) in
  Alcotest.(check bool)
    "jid_a still Queued when jid_b completes first" true
    (audit_a_mid.status = Mail.Outbox.Queued);
  Alcotest.(check bool)
    "jid_b transitioned to Sent by exact job_id" true
    (audit_b_mid.status = Mail.Outbox.Sent);
  Result.get_ok (Camavel_db.Jobs.run_job pool non_idem_spec rec_a);
  let audit_a_end = Option.get (Mail.Outbox.find_by_job_id pool jid_a) in
  Alcotest.(check bool)
    "jid_a transitioned to Sent when run" true
    (audit_a_end.status = Mail.Outbox.Sent);
  ignore (Camavel_db.Jobs.complete pool ~job_id:rec_a.id ~worker_id:"w-a");
  ignore (Camavel_db.Jobs.complete pool ~job_id:rec_b.id ~worker_id:"w-b");

  (* D. Repeatable_read concurrent duplicate idempotency_key returns existing Job_id cleanly *)
  if dialect = Camavel_db.Dialect.Postgres then (
    let idem_payload : Starter_app.Mail.Welcome_mail.payload =
      {
        user_id =
          Result.get_ok
            (Ids.User_id.of_string "019398d1-4a10-7000-8000-000000000077");
        recipient_email = "rr@acme-editorial.test";
        display_name = Some "RR User";
      }
    in
    let tx1_snapshot_p, tx1_snapshot_u = Eio.Promise.create () in
    let tx2_committed_p, tx2_committed_u = Eio.Promise.create () in
    let jid_tx1 = ref None in
    let jid_tx2 = ref None in
    Eio.Fiber.both
      (fun () ->
        let j =
          Result.get_ok
            (Camavel_db.Tx.transaction ~isolation:`Repeatable_read pool
               (fun tx ->
                 (* Force snapshot acquisition before tx2 commits *)
                 let probe =
                   Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int64)
                     ~oneshot:true "SELECT COUNT(*) FROM mail_outbox_audit"
                 in
                 ignore (Camavel_db.Query.find tx probe ());
                 Eio.Promise.resolve tx1_snapshot_u ();
                 Eio.Promise.await tx2_committed_p;
                 Ok
                   (Mail.queue tx Starter_app.Mail.Welcome_mail.mailable
                      idem_payload)))
        in
        jid_tx1 := Some j)
      (fun () ->
        Eio.Promise.await tx1_snapshot_p;
        let j =
          Result.get_ok
            (Camavel_db.Tx.transaction pool (fun tx ->
                 Ok
                   (Mail.queue tx Starter_app.Mail.Welcome_mail.mailable
                      idem_payload)))
        in
        jid_tx2 := Some j;
        Eio.Promise.resolve tx2_committed_u ());
    let j1 = Option.get !jid_tx1 in
    let j2 = Option.get !jid_tx2 in
    Alcotest.(check bool)
      "Repeatable_read duplicate idempotency_key completes without raising" true
      (Mail.Job_id.to_int64 j2 > 0L
      && (Mail.Job_id.equal j1 j2 || Mail.Job_id.to_int64 j1 = 0L));
    Alcotest.(check int64)
      "only 1 job row persisted after Repeatable_read duplicate" 1L
      (count_table pool "jobs");
    let rr_audit_req =
      Caqti_request.Infix.(Caqti_type.string ->! Caqti_type.int64)
        ~oneshot:true
        "SELECT COUNT(*) FROM mail_outbox_audit WHERE recipient_to = ?"
    in
    Alcotest.(check int64)
      "only 1 audit row persisted after Repeatable_read duplicate" 1L
      (Camavel_db.Query.On_pool.find pool rr_audit_req "rr@acme-editorial.test"))

let run_outbox_claim_reclaim _dialect pool =
  let config = Camavel.Config.make_test () in
  let fake_h = Mail.Fake.make () in
  let fake = Mail.Fake.service fake_h in
  let mailable = Starter_app.Mail.Welcome_mail.mailable in
  let enqueue suffix =
    let payload : Starter_app.Mail.Welcome_mail.payload =
      {
        user_id =
          Result.get_ok
            (Ids.User_id.of_string
               (Printf.sprintf "019398d1-4a10-7000-8000-%012d" suffix));
        recipient_email = Printf.sprintf "reclaim-%d@acme-editorial.test" suffix;
        display_name = None;
      }
    in
    let job_id =
      Result.get_ok
        (Camavel_db.Tx.transaction pool (fun tx ->
             Ok (Mail.queue tx mailable payload)))
    in
    (job_id, payload)
  in
  let claim ~now_s ~stale_after_s job_id =
    Mail.Outbox.claim_for_send ~now_s ~stale_after_s pool ~job_id
  in
  let t0 = 1_700_000_000.0 in

  let busy_id, _ = enqueue 100 in
  Alcotest.(check bool)
    "active claim" true
    (claim ~now_s:(Unix.gettimeofday ()) ~stale_after_s:60.0 busy_id);
  let registry = Camavel_db.Jobs.Registry.create () in
  Mail.Outbox.register registry ~config ~mail:fake ~claim_stale_after_s:60.0
    mailable;
  let clock = Camavel_db.Pool.Internal.clock pool in
  let cfg =
    Camavel_db.Worker.default_config ~once:true ~queues:[ mailable.queue ]
      (Camavel_db.Pool.dialect pool)
  in
  Eio.Switch.run (fun sw ->
      ignore (Camavel_db.Worker.run ~sw ~clock ~pool ~registry ~config:cfg ()));
  let attempts =
    Camavel_db.Query.On_pool.find pool
      Caqti_request.Infix.(
        (Caqti_type.int64 ->! Caqti_type.int)
        @@ "SELECT attempts FROM jobs WHERE id = ?")
      (Mail.Job_id.to_int64 busy_id)
  in
  Alcotest.(check int) "live marker does not consume retry budget" 0 attempts;
  Mail_assert.assert_sent_count 0 fake_h;
  (* A live claim is not stolen before the configured timeout. *)
  let live_jid, _ = enqueue 101 in
  Alcotest.(check bool)
    "first claim succeeds" true
    (claim ~now_s:t0 ~stale_after_s:60.0 live_jid);
  Alcotest.(check bool)
    "live claim is not stolen" false
    (claim ~now_s:(t0 +. 59.999) ~stale_after_s:60.0 live_jid);

  (* The timeout boundary is inclusive and deterministic. *)
  let boundary_jid, _ = enqueue 102 in
  Alcotest.(check bool)
    "boundary row claimed" true
    (claim ~now_s:t0 ~stale_after_s:60.0 boundary_jid);
  Alcotest.(check bool)
    "claim just before timeout is live" false
    (claim ~now_s:(t0 +. 59.999) ~stale_after_s:60.0 boundary_jid);
  Alcotest.(check bool)
    "claim at the timeout is reclaimed" true
    (claim ~now_s:(t0 +. 60.0) ~stale_after_s:60.0 boundary_jid);
  Alcotest.(check bool)
    "reclaimed marker is live again" false
    (claim ~now_s:(t0 +. 60.001) ~stale_after_s:60.0 boundary_jid);

  (* A stale claim is reclaimed and then delivered by the outbox worker. *)
  let stale_jid, stale_payload = enqueue 103 in
  let now_s = Unix.gettimeofday () in
  Alcotest.(check bool)
    "stale claim seeded" true
    (claim ~now_s:(now_s -. 120.0) ~stale_after_s:60.0 stale_jid);
  let spec =
    Mail.Outbox.job_spec ~config ~mail:fake ~claim_stale_after_s:60.0 mailable
  in
  Result.get_ok (spec.handler pool stale_payload);
  Mail_assert.assert_sent_count 1 fake_h;
  let stale_row = Option.get (Mail.Outbox.find_by_job_id pool stale_jid) in
  Alcotest.(check bool)
    "stale claim delivered" true
    (stale_row.status = Mail.Outbox.Sent);

  (* End-to-end stale-claim race: Worker 1 claims and stalls in send, Worker 2
     reclaims after claim_stale_after_s and marks Sent, then Worker 1 fails.
     The terminal Sent row must not regress to Failed or be re-claimable. *)
  let race_jid, race_payload = enqueue 104 in
  let entered_p, entered_r = Eio.Promise.create () in
  let release_p, release_r = Eio.Promise.create () in
  let slow_failing_mail =
    Mail.Driver.make ~driver_name:"slow_failing" ~send:(fun _msg ->
        Eio.Promise.resolve entered_r ();
        Eio.Promise.await release_p;
        Error (`Transport_failed "stale worker fail"))
  in
  let spec_w1 =
    Mail.Outbox.job_spec ~config ~mail:slow_failing_mail
      ~claim_stale_after_s:0.02 mailable
  in
  let spec_w2 =
    Mail.Outbox.job_spec ~config ~mail:fake ~claim_stale_after_s:0.02 mailable
  in
  let w1_res = ref None in
  Eio.Fiber.both
    (fun () -> w1_res := Some (spec_w1.handler pool race_payload))
    (fun () ->
      Eio.Promise.await entered_p;
      Unix.sleepf 0.05;
      Result.get_ok (spec_w2.handler pool race_payload);
      Eio.Promise.resolve release_r ());
  Alcotest.(check bool)
    "worker 1 observed its own transport error" true
    (match !w1_res with Some (Error _) -> true | _ -> false);
  let after_race = Option.get (Mail.Outbox.find_by_job_id pool race_jid) in
  Alcotest.(check bool)
    "sent status preserved after stale worker mark_failed" true
    (after_race.status = Mail.Outbox.Sent);
  Alcotest.(check (option string))
    "last_error remains None after stale worker mark_failed" None
    after_race.last_error;
  Alcotest.(check bool)
    "sent row cannot be reclaimed after stale worker failure" false
    (claim ~now_s:(Unix.gettimeofday () +. 300.0) ~stale_after_s:0.02 race_jid)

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
        Db_harness.dual_dialect_cases ~migrations_dir
          "end-to-end Welcome_mail, publish_now Post_published_mail, \
           forgot-password, and cc/bcc Mail_assertions"
          test_mail_assertions_journey );
      ( "Outbox_hardening_dual_db",
        Db_harness.dual_dialect_cases ~migrations_dir
          "eager render_text check, sealed sensitive outbox, exact job_id \
           correlation, and Repeatable_read idempotency"
          run_outbox_hardening );
      ( "Outbox_claim_reclaim_dual_db",
        Db_harness.dual_dialect_cases ~migrations_dir
          "stale claim reclaim, live claim protection, timeout boundary, and \
           delivery after reclaim"
          run_outbox_claim_reclaim );
    ]
