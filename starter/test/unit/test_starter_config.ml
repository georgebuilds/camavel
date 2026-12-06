let valid_key = "0123456789abcdef0123456789abcdef"

let test_starter_config_defaults_and_accumulation () =
  let ok_src = Camavel.Config.Source.of_assoc [ ("APP_KEY", valid_key) ] in
  let cfg = Result.get_ok (Starter_app.Config.decode ok_src) in
  Alcotest.(check string) "default_team_slug" "acme" cfg.default_team_slug;
  Alcotest.(check int) "posts_per_page" 20 cfg.posts_per_page;
  (* Combined framework + starter accumulation in one pass *)
  let bad_src =
    Camavel.Config.Source.of_assoc
      [
        ("APP_KEY", "short");
        ("PORT", "0");
        ("DEFAULT_TEAM_SLUG", "-Invalid_Slug!");
        ("POSTS_PER_PAGE", "500");
      ]
  in
  match Starter_app.Config.decode bad_src with
  | Ok _ -> Alcotest.fail "Expected combined framework + starter boot errors"
  | Error issues ->
      Alcotest.(check int) "all 4 errors accumulated" 4 (List.length issues);
      let keys =
        List.map (fun (i : Camavel.Config.Boot_error.issue) -> i.key) issues
      in
      List.iter
        (fun k ->
          Alcotest.(check bool) ("contains " ^ k) true (List.mem k keys))
        [ "APP_KEY"; "PORT"; "DEFAULT_TEAM_SLUG"; "POSTS_PER_PAGE" ]

let test_starter_config_load_with_dotenv () =
  Camavel_test.Env_mock.with_mock_env @@ fun h ->
  let dotenv =
    Printf.sprintf
      "APP_KEY=%s\nDEFAULT_TEAM_SLUG=team-alpha\nPOSTS_PER_PAGE=35\n" valid_key
  in
  Eio.Path.save ~create:(`Or_truncate 0o600)
    Eio.Path.(h.temp_dir / ".env")
    dotenv;
  let cfg =
    Result.get_ok
      (Starter_app.Config.load ~fs:h.temp_dir
         ~env:(fun k -> if k = "POSTS_PER_PAGE" then Some "50" else None)
         ())
  in
  Alcotest.(check string)
    "team slug from dotenv" "team-alpha" cfg.default_team_slug;
  Alcotest.(check int)
    "posts_per_page overridden by process env" 50 cfg.posts_per_page

let test_env_mock_deterministic_ttl_advance () =
  let wall_start = Unix.gettimeofday () in
  Camavel_test.Env_mock.with_mock_env ~initial_time:1_700_000_000.0 @@ fun h ->
  Alcotest.(check (float 0.001))
    "initial mock clock" 1_700_000_000.0
    (Camavel_test.Env_mock.now h);
  (* Mail.Fake and Storage.Fake wired cleanly *)
  let msg : Camavel.Mail.message =
    {
      from_ = { name = None; email = "noreply@camavel.local" };
      to_ = [ { name = None; email = "user@example.com" } ];
      cc = [];
      bcc = [];
      reply_to = None;
      subject = "Mock mail";
      html_body = None;
      text_body = "Hello";
      headers = [];
      idempotency_key = None;
    }
  in
  ignore (Result.get_ok (h.env.mail.send msg));
  Alcotest.(check int)
    "mail_fake captured 1 message" 1
    (List.length (Camavel.Mail.Fake.sent h.mail_fake));
  Camavel.Mail.Fake.fail_next h.mail_fake (`Transport_failed "simulated");
  Alcotest.(check bool)
    "mail_fake fault injection" true
    (h.env.mail.send msg = Error (`Transport_failed "simulated"));
  ignore
    (Result.get_ok
       (h.env.storage.put ~key:"docs/readme.txt" ~content_type:"text/plain"
          "hello"));
  Alcotest.(check (list string))
    "storage_fake keys" [ "docs/readme.txt" ]
    (Camavel.Storage.Fake.keys h.storage_fake);
  (* Executor_pool backed by Eio_mock.Domain_manager *)
  let v =
    Eio.Executor_pool.submit_exn h.env.executor_pool ~weight:0.5 (fun () ->
        10 + 32)
  in
  Alcotest.(check int) "mock executor_pool submit_exn" 42 v;
  (* Multi-hour cache and session TTL advance without wall-clock sleep *)
  h.env.cache.put ~key:"session:banner" ~ttl_s:7200.0 "active";
  let sess =
    h.env.sessions.load_or_create ~clock:h.env.clock ~cookie_value:None
  in
  let uid = Result.get_ok (Camavel_shared.Ids.User_id.of_string "usr_mock") in
  Camavel_http.Session.set_principal sess
    (Some
       {
         Camavel_http.Session.Principal.user_id = uid;
         email = "mock@example.com";
         email_verified_at = None;
       });
  let cookie = Result.get_ok (h.env.sessions.persist ~clock:h.env.clock sess) in
  (* Advance 3600s: still alive *)
  Camavel_test.Env_mock.advance_clock h 3600.0;
  Alcotest.(check (option string))
    "cache alive at +3600s" (Some "active")
    (h.env.cache.get ~key:"session:banner");
  let mid_sess =
    h.env.sessions.load_or_create ~clock:h.env.clock ~cookie_value:(Some cookie)
  in
  Alcotest.(check bool)
    "session alive at +3600s" true
    (Option.is_some (Camavel_http.Session.principal mid_sess));
  (* Advance another 3601s (total +7201s): both cache and session expired *)
  Camavel_test.Env_mock.advance_clock h 3601.0;
  Alcotest.(check (option string))
    "cache expired at +7201s" None
    (h.env.cache.get ~key:"session:banner");
  let exp_sess =
    h.env.sessions.load_or_create ~clock:h.env.clock ~cookie_value:(Some cookie)
  in
  Alcotest.(check bool)
    "session expired at +7201s" true
    (Option.is_none (Camavel_http.Session.principal exp_sess));
  let wall_elapsed_ms = (Unix.gettimeofday () -. wall_start) *. 1000.0 in
  Alcotest.(check bool)
    (Printf.sprintf "7201s simulated advance finished under 50ms (%.2fms)"
       wall_elapsed_ms)
    true (wall_elapsed_ms < 50.0)

let () =
  Alcotest.run "starter_config_and_env_mock"
    [
      ( "Starter_config",
        [
          Alcotest.test_case "defaults and combined boot error accumulation"
            `Quick test_starter_config_defaults_and_accumulation;
          Alcotest.test_case "dotenv + process env override" `Quick
            test_starter_config_load_with_dotenv;
        ] );
      ( "Env_mock",
        [
          Alcotest.test_case
            "mock clock 7201s TTL advance under 50ms + service fakes" `Quick
            test_env_mock_deterministic_ttl_advance;
        ] );
    ]
