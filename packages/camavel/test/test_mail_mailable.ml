(* MIT License. Unit and QCheck2 tests for Camavel.Mail headers, addresses, mailables, and capture. *)

module Mail = Camavel.Mail
module Cfg = Camavel.Config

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

let test_address_and_header_validation () =
  let valid_addr =
    Result.get_ok
      (Mail.Address.make ~name:"Ada \"The Coder\" \\ Lovelace"
         "ada+news@acme-editorial.test")
  in
  Alcotest.(check string)
    "RFC 5322 escaped display name"
    "\"Ada \\\"The Coder\\\" \\\\ Lovelace\" <ada+news@acme-editorial.test>"
    (Mail.Address.format_rfc5322 valid_addr);
  let bare_addr = Result.get_ok (Mail.Address.make "nora@camavel.local") in
  Alcotest.(check string)
    "bare address format" "nora@camavel.local"
    (Mail.Address.format_rfc5322 bare_addr);
  (* Contract roundtrip *)
  let encoded =
    Camavel_http.Contract_yojson.encode Mail.Address.contract valid_addr
  in
  let decoded =
    Result.get_ok
      (Camavel_http.Contract_yojson.decode Mail.Address.contract encoded)
  in
  Alcotest.(check bool)
    "Address.contract roundtrip equal" true
    (Mail.Address.equal valid_addr decoded);

  (* Reject malformed addresses and CRLF/NUL/control bytes *)
  let bad_emails =
    [
      "";
      "no-at-sign.local";
      "a@@example.com";
      ".leadingdot@example.com";
      "trailingdot.@example.com";
      "double..dot@example.com";
      "bad@nodot";
      "bad@-dash.com";
      "bad@dash-.com";
      "has space@example.com";
      "bob@test.local\r\nBcc: spy@evil.test";
      "bob@test.local\nBcc: spy@evil.test";
      "bob@test.local\x00";
      "bob@test.local\x7f";
      "bob@test.local\x07";
    ]
  in
  List.iter
    (fun bad ->
      match Mail.Address.make bad with
      | Error (`Invalid_recipient _) -> ()
      | Ok _ ->
          Alcotest.fail (Printf.sprintf "Expected Invalid_recipient for %S" bad))
    bad_emails;

  List.iter
    (fun bad_name ->
      match Mail.Address.make ~name:bad_name "ok@example.com" with
      | Error (`Invalid_recipient _) -> ()
      | Ok _ ->
          Alcotest.fail
            (Printf.sprintf "Expected Invalid_recipient for name %S" bad_name))
    [
      "Alice\r\nBcc: spy@evil.test";
      "Alice\nBob";
      "Alice\x00";
      "Alice\x1f";
      "Alice\x7f";
    ];

  (* Subject validation *)
  Alcotest.(check (result string reject))
    "trimmed subject accepted" (Ok "Hello World")
    (Mail.Header.validate_subject "  Hello World  ");
  List.iter
    (fun bad_subj ->
      match Mail.Header.validate_subject bad_subj with
      | Error (`Invalid_header _) -> ()
      | Ok _ ->
          Alcotest.fail
            (Printf.sprintf "Expected Invalid_header for subject %S" bad_subj))
    [
      "";
      "   ";
      "Hi\r\nBcc: spy@evil.test";
      "Hi\nNext";
      "Hi\rNext";
      "Hi\x00";
      "Hi\tTab";
      "Hi\x7f";
      String.make 999 'a';
    ];

  (* Reserved header shadowing blocked case-insensitively *)
  let reserved =
    [
      "From";
      "TO";
      "Cc";
      "bCc";
      "Reply-To";
      "Subject";
      "Date";
      "Message-ID";
      "MIME-Version";
      "Content-Type";
      "Content-Transfer-Encoding";
      "Return-Path";
      "Sender";
    ]
  in
  List.iter
    (fun hname ->
      match Mail.Header.validate_custom ~name:hname ~value:"evil" with
      | Error (`Invalid_header (_, reason)) ->
          Alcotest.(check bool)
            ("reserved header reason for " ^ hname)
            true
            (contains_sub ~needle:"reserved" reason)
      | Ok _ -> Alcotest.fail ("Expected reserved header rejection for " ^ hname))
    reserved;

  (* Valid custom header accepted; injected custom header rejected *)
  (match Mail.Header.validate_custom ~name:"X-App-Trace" ~value:"trace-123" with
  | Ok ("X-App-Trace", "trace-123") -> ()
  | _ -> Alcotest.fail "Expected valid custom header");
  (match Mail.Header.validate_custom ~name:"X-Bad:Name" ~value:"ok" with
  | Error (`Invalid_header _) -> ()
  | Ok _ -> Alcotest.fail "Expected colon in header name to be rejected");

  (* Config.decode validates MAIL_FROM_ADDRESS and MAIL_FROM_NAME *)
  let valid_key = "0123456789abcdef0123456789abcdef" in
  let cfg_default =
    Result.get_ok
      (Camavel.Config.decode
         (Camavel.Config.Source.of_assoc [ ("APP_KEY", valid_key) ]))
  in
  Alcotest.(check string)
    "default mail_from_address" "noreply@camavel.local"
    cfg_default.mail_from_address;
  Alcotest.(check string)
    "default mail_from_name" "Camavel" cfg_default.mail_from_name;
  let cfg_custom =
    Result.get_ok
      (Camavel.Config.decode
         (Camavel.Config.Source.of_assoc
            [
              ("APP_KEY", valid_key);
              ("MAIL_FROM_ADDRESS", "alerts@acme.test");
              ("MAIL_FROM_NAME", "Acme Alerts");
            ]))
  in
  Alcotest.(check bool)
    "Config.fingerprint reflects mail_from changes" true
    (Camavel.Config.fingerprint cfg_default
    <> Camavel.Config.fingerprint cfg_custom);
  match
    Camavel.Config.decode
      (Camavel.Config.Source.of_assoc
         [
           ("APP_KEY", valid_key);
           ("MAIL_FROM_ADDRESS", "bad\r\nBcc: spy@evil.test");
           ("MAIL_FROM_NAME", "Bad\nName");
         ])
  with
  | Ok _ -> Alcotest.fail "Expected Config.decode to reject CRLF mail sender"
  | Error issues ->
      let keys =
        List.map (fun (i : Camavel.Config.Boot_error.issue) -> i.key) issues
      in
      Alcotest.(check bool)
        "MAIL_FROM_ADDRESS issue reported" true
        (List.mem "MAIL_FROM_ADDRESS" keys);
      Alcotest.(check bool)
        "MAIL_FROM_NAME issue reported" true
        (List.mem "MAIL_FROM_NAME" keys)

let test_qcheck_crlf_fuzz () =
  let forbidden_chars =
    [|
      '\x00';
      '\x01';
      '\x02';
      '\x07';
      '\x08';
      '\x09';
      '\x0a';
      '\x0b';
      '\x0c';
      '\x0d';
      '\x1b';
      '\x1f';
      '\x7f';
    |]
  in
  let gen_safe_chunk =
    QCheck.Gen.(string_size ~gen:(char_range 'a' 'z') (int_range 1 12))
  in
  let gen_bad_char =
    QCheck.Gen.(
      map
        (fun i -> forbidden_chars.(i))
        (int_range 0 (Array.length forbidden_chars - 1)))
  in
  let gen_adversarial =
    QCheck.Gen.(triple gen_safe_chunk gen_bad_char gen_safe_chunk)
  in
  let arb =
    QCheck.make
      ~print:(fun (a, c, b) ->
        Printf.sprintf "(%S, 0x%02x, %S)" a (Char.code c) b)
      gen_adversarial
  in
  let prop =
    QCheck.Test.make ~count:1000
      ~name:"1000 adversarial CRLF/NUL/C0/DEL inputs rejected everywhere" arb
      (fun (prefix, ctl, suffix) ->
        let injected = Printf.sprintf "%s%c%s" prefix ctl suffix in
        let bad_email = Printf.sprintf "%s@%s.test" injected suffix in
        let addr_email_rejected =
          Result.is_error (Mail.Address.make bad_email)
        in
        let addr_name_rejected =
          Result.is_error (Mail.Address.make ~name:injected "safe@example.com")
        in
        let subject_rejected =
          Result.is_error (Mail.Header.validate_subject injected)
        in
        let custom_val_rejected =
          Result.is_error
            (Mail.Header.validate_custom ~name:"X-Fuzz" ~value:injected)
        in
        let custom_name_rejected =
          Result.is_error
            (Mail.Header.validate_custom ~name:("X-" ^ injected) ~value:"safe")
        in
        addr_email_rejected && addr_name_rejected && subject_rejected
        && custom_val_rejected && custom_name_rejected)
  in
  QCheck.Test.check_exn prop

let base_valid_msg : Mail.message =
  {
    from_ = { name = Some "Camavel"; email = "noreply@camavel.local" };
    to_ = [ { name = Some "Ada"; email = "ada@example.com" } ];
    cc = [];
    bcc = [];
    reply_to = None;
    subject = "Hello";
    html_body = Some "<!DOCTYPE html><html><body><p>Hello</p></body></html>";
    text_body = "Hello";
    headers = [ ("X-Trace", "ok-1") ];
    idempotency_key = None;
  }

let test_validate_message_defense_in_depth () =
  Eio_main.run @@ fun stdenv ->
  with_temp_dir stdenv "camavel_mail_val" @@ fun ~path_str:_ ~dir ->
  let clock = Eio.Stdenv.clock stdenv in
  let capture = Mail.Capture_driver.make ~fs:dir ~clock ~dir:"out" () in
  let fake_h = Mail.Fake.make ~clock () in
  let fake = Mail.Fake.service fake_h in

  let invalid_cases =
    [
      ("empty recipients", { base_valid_msg with to_ = []; cc = []; bcc = [] });
      ("blank text_body", { base_valid_msg with text_body = "   \n  " });
      ("blank html_body", { base_valid_msg with html_body = Some "   " });
      ( "injected subject",
        { base_valid_msg with subject = "Hello\r\nBcc: spy@evil.test" } );
      ( "injected to",
        {
          base_valid_msg with
          to_ =
            [ { name = None; email = "ada@example.com\r\nBcc: spy@evil.test" } ];
        } );
      ( "injected cc",
        {
          base_valid_msg with
          cc = [ { name = Some "Bad\nName"; email = "cc@example.com" } ];
        } );
      ( "injected bcc",
        {
          base_valid_msg with
          bcc = [ { name = None; email = "bcc@example.com\x00" } ];
        } );
      ( "injected reply_to",
        {
          base_valid_msg with
          reply_to = Some { name = None; email = "reply\r@example.com" };
        } );
      ( "reserved custom header",
        { base_valid_msg with headers = [ ("Bcc", "spy@evil.test") ] } );
      ( "injected custom header value",
        { base_valid_msg with headers = [ ("X-Custom", "a\r\nb") ] } );
    ]
  in
  List.iter
    (fun (label, bad_msg) ->
      Alcotest.(check bool)
        ("validate_message rejects " ^ label)
        true
        (Result.is_error (Mail.validate_message bad_msg));
      Alcotest.(check bool)
        ("Capture_driver rejects " ^ label)
        true
        (Result.is_error (capture.send bad_msg));
      Alcotest.(check bool)
        ("Mail.Fake rejects " ^ label)
        true
        (Result.is_error (fake.send bad_msg)))
    invalid_cases;
  let captured = Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"out") in
  Alcotest.(check int)
    "0 files written on invalid sends" 0 (List.length captured);
  Alcotest.(check int)
    "0 fake records stored on invalid sends" 0
    (List.length (Mail.Fake.sent fake_h))

type sample_payload = { recipient : string; code : string }

let sample_contract : sample_payload Camavel_shared.Contract.t =
  let open Camavel_shared.Contract in
  object_ ~name:"SampleMailPayload"
    (Obj.make (fun recipient code -> { recipient; code })
    |> Obj.field "recipient" string (fun p -> p.recipient)
    |> Obj.field "code" string (fun p -> p.code))

let sample_mailable : sample_payload Mail.Mailable.t =
  Mail.Mailable.make ~name:"test.sample" ~contract:sample_contract
    ~idempotency_key:(fun p -> "sample:" ^ p.code)
    ~envelope:(fun p ->
      match Mail.Address.make p.recipient with
      | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
      | Ok to_addr ->
          Mail.Envelope.make ~to_:[ to_addr ] ~subject:("Code " ^ p.code) ())
    ~render_html:(fun ctx payload ->
      Camavel_html.(
        html
          [ lang "en" ]
          [
            body []
              [
                h1 [] [ text ctx.app_name ];
                p [] [ text ("Your code is " ^ payload.code) ];
              ];
          ]))
    ~render_text:(fun ctx p ->
      Printf.sprintf "%s code: %s\n" ctx.app_name p.code)
    ()

let test_mailable_contract_and_rendering () =
  let payload = { recipient = "nora@example.com"; code = "<42&99>" } in
  let encoded =
    Camavel_http.Contract_yojson.encode sample_mailable.contract payload
  in
  let decoded =
    Result.get_ok
      (Camavel_http.Contract_yojson.decode sample_mailable.contract encoded)
  in
  Alcotest.(check string)
    "contract recipient" payload.recipient decoded.recipient;
  Alcotest.(check string) "contract code" payload.code decoded.code;

  let cfg = Camavel.Config.make_test () in
  let ctx = Result.get_ok (Mail.Render_context.of_config cfg) in
  let msg =
    Result.get_ok (Mail.Mailable.to_message ~ctx sample_mailable payload)
  in
  Alcotest.(check string)
    "default from email" "noreply@camavel.local" msg.from_.email;
  Alcotest.(check (option string))
    "X-Camavel-Mailable attached" (Some "test.sample")
    (List.assoc_opt "X-Camavel-Mailable" msg.headers);
  Alcotest.(check (option string))
    "X-Camavel-Idempotency-Key attached" (Some "sample:<42&99>")
    (List.assoc_opt "X-Camavel-Idempotency-Key" msg.headers);
  let html = Option.get msg.html_body in
  Alcotest.(check bool)
    "html starts with <!DOCTYPE html>" true
    (String.starts_with ~prefix:"<!DOCTYPE html>" html);
  Alcotest.(check bool)
    "html escapes payload code" true
    (contains_sub ~needle:"&lt;42&amp;99&gt;" html);
  Alcotest.(check bool)
    "text body present" true
    (contains_sub ~needle:"Camavel code: <42&99>" msg.text_body)

let test_capture_driver_atomic_eml_links_and_pruning () =
  Eio_main.run @@ fun stdenv ->
  with_temp_dir stdenv "camavel_capture_drv" @@ fun ~path_str:_ ~dir ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_796_510_052.108;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let driver =
    Mail.Capture_driver.make ~fs:dir ~clock ~max_entries:3 ~dir:"mail-capture"
      ()
  in
  let long_line = String.make 2_400 'x' ^ " café " ^ String.make 300 'y' in
  let reset_link =
    "http://127.0.0.1:8000/reset-password?token=abc123&mode=strict"
  in
  let msg : Mail.message =
    {
      base_valid_msg with
      subject = "[Camavel] Reset your password";
      html_body =
        Some
          (Printf.sprintf
             "<!DOCTYPE html><html><body><p>%s</p><a \
              href=\"http://127.0.0.1:8000/reset-password?token=abc123&amp;mode=strict\">Choose \
              a new password</a><a \
              href=\"javascript:alert(1)\">Bad</a></body></html>"
             long_line);
      text_body =
        Printf.sprintf
          "Line: %s\nReset: %s.\nDocs: https://camavel.dev/docs/mail\n"
          long_line reset_link;
      headers = [ ("X-Camavel-Mailable", "auth.password_reset") ];
      idempotency_key = Some "reset:req-1";
    }
  in
  let receipt = Result.get_ok (driver.send msg) in
  Alcotest.(check string) "driver name is capture" "capture" receipt.driver;
  Alcotest.(check bool)
    "message_id ends with @camavel.local" true
    (String.ends_with ~suffix:"@camavel.local" receipt.message_id);

  (* No leftover staging files in .tmp/ *)
  let tmp_files = Eio.Path.read_dir Eio.Path.(dir / "mail-capture" / ".tmp") in
  Alcotest.(check int)
    ".tmp directory empty after atomic rename" 0 (List.length tmp_files);

  let entries =
    Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail-capture")
  in
  Alcotest.(check int) "1 captured entry" 1 (List.length entries);
  let e = List.hd entries in
  Alcotest.(check bool)
    "valid entry id format" true
    (Mail.Capture_driver.is_valid_entry_id e.id);
  Alcotest.(check (option string))
    "mailable name extracted" (Some "auth.password_reset") e.mailable_name;

  (* Verify schemaVersion: 1 JSON file on disk *)
  let raw_json =
    Eio.Path.load Eio.Path.(dir / "mail-capture" / (e.id ^ ".json"))
    |> Yojson.Safe.from_string
  in
  Alcotest.(check int)
    "schemaVersion is 1" 1
    Yojson.Safe.Util.(member "schemaVersion" raw_json |> to_int);

  (* Verify extracted links deduplicated and javascript: ignored *)
  let urls =
    List.map
      (fun (l : Mail.Capture_driver.extracted_link) -> l.url)
      e.extracted_links
  in
  Alcotest.(check (list string))
    "deduplicated http(s) links"
    [ reset_link; "https://camavel.dev/docs/mail" ]
    urls;
  (match List.hd e.extracted_links with
  | { source = Html_anchor { label = "Choose a new password" }; _ } -> ()
  | _ -> Alcotest.fail "Expected first link to keep Html_anchor label");

  (* Verify RFC 5322 .eml lines <= 998 bytes and multipart/alternative + quoted-printable *)
  let eml =
    Option.get
      (Result.get_ok
         (Mail.Capture_driver.read_eml ~fs:dir ~dir:"mail-capture" ~id:e.id))
  in
  Alcotest.(check bool)
    "eml has multipart/alternative" true
    (contains_sub ~needle:"multipart/alternative" eml);
  Alcotest.(check bool)
    "eml has quoted-printable" true
    (contains_sub ~needle:"Content-Transfer-Encoding: quoted-printable" eml);
  let lines = String.split_on_char '\n' eml in
  List.iter
    (fun line ->
      let stripped =
        if String.length line > 0 && line.[String.length line - 1] = '\r' then
          String.sub line 0 (String.length line - 1)
        else line
      in
      if String.length stripped > 998 then
        Alcotest.fail
          (Printf.sprintf ".eml line exceeded 998 bytes (%d)"
             (String.length stripped)))
    lines;

  (* Invalid / path traversal IDs return Ok None without touching disk *)
  List.iter
    (fun bad_id ->
      Alcotest.(check bool)
        ("is_valid_entry_id false for " ^ bad_id)
        false
        (Mail.Capture_driver.is_valid_entry_id bad_id);
      Alcotest.(check bool)
        ("get returns None for " ^ bad_id)
        true
        (Result.get_ok
           (Mail.Capture_driver.get ~fs:dir ~dir:"mail-capture" ~id:bad_id)
        = None);
      Alcotest.(check bool)
        ("read_eml returns None for " ^ bad_id)
        true
        (Result.get_ok
           (Mail.Capture_driver.read_eml ~fs:dir ~dir:"mail-capture" ~id:bad_id)
        = None))
    [ "../.env"; "../../etc/passwd"; "not-an-id"; String.uppercase_ascii e.id ];

  (* Pruning beyond max_entries = 3 *)
  for i = 2 to 5 do
    Eio_mock.Clock.set_time mock_clock (1_796_510_052.108 +. float_of_int i);
    ignore
      (Result.get_ok
         (driver.send
            { base_valid_msg with subject = Printf.sprintf "Message %d" i }))
  done;
  let after_prune =
    Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail-capture")
  in
  Alcotest.(check int) "pruned to max_entries=3" 3 (List.length after_prune);
  Alcotest.(check (list string))
    "newest-first subjects after prune"
    [ "Message 5"; "Message 4"; "Message 3" ]
    (List.map
       (fun (x : Mail.Capture_driver.captured_entry) -> x.message.subject)
       after_prune);

  (* Clear removes all valid pairs *)
  let cleared =
    Result.get_ok (Mail.Capture_driver.clear ~fs:dir ~dir:"mail-capture")
  in
  Alcotest.(check int) "clear removed 3 deliveries" 3 cleared;
  let empty_list =
    Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail-capture")
  in
  Alcotest.(check int) "0 entries remain after clear" 0 (List.length empty_list)

let test_mail_hardening_perms_folding_and_outside_eio () =
  (* 1. Tx.is_active_in_fiber and Mail.send_now work outside Eio_main.run *)
  Alcotest.(check bool)
    "Tx.is_active_in_fiber returns false outside Eio" false
    (Camavel_db.Tx.is_active_in_fiber ());
  let cfg_out = Camavel.Config.make_test () in
  let fake_out_h = Mail.Fake.make () in
  let fake_out = Mail.Fake.service fake_out_h in
  let m_out =
    Mail.Mailable.make ~name:"test.outside_eio"
      ~contract:Camavel_shared.Contract.string
      ~envelope:(fun email ->
        let addr = Result.get_ok (Mail.Address.make email) in
        Mail.Envelope.make ~to_:[ addr ] ~subject:"Outside Eio" ())
      ~render_html:(fun _ _ -> Camavel_html.p [] [ Camavel_html.text "hi" ])
      ~render_text:(fun _ _ -> "hi")
      ()
  in
  Alcotest.(check bool)
    "Mail.send_now with Mail.Fake succeeds outside Eio" true
    (Result.is_ok
       (Mail.send_now ~config:cfg_out fake_out m_out "a@example.com"));

  (* 2. X-Camavel-Capture-Id is reserved *)
  Alcotest.(check bool)
    "X-Camavel-Capture-Id reserved" true
    (Result.is_error
       (Mail.Header.validate_custom ~name:"X-Camavel-Capture-Id" ~value:"fake"));

  (* 3. RFC 2047 UTF-8 encoding & 998-byte folding on 900-byte UTF-8 subject and 30 To addresses *)
  let long_utf8_subject =
    String.concat " "
      (List.init 45 (fun i -> Printf.sprintf "Caf\xc3\xa9-update-%02d" i))
  in
  let thirty_to =
    List.init 30 (fun i ->
        {
          Mail.name = Some (Printf.sprintf "User \xc3\x89 %d" i);
          email = Printf.sprintf "user%02d@example.com" i;
        })
  in
  let eml =
    Mail.Capture_driver.format_eml
      ~entry_id:"20261206T120000000Z-0123456789abcdef0123456789abcdef"
      ~message_id:"0123456789abcdef@camavel.local" ~now:Ptime.epoch
      {
        from_ =
          { name = Some "Camavel \xc3\x9c"; email = "noreply@example.com" };
        to_ = thirty_to;
        cc = [];
        bcc = [];
        reply_to = None;
        subject = long_utf8_subject;
        html_body = Some "<p>Hello</p>";
        text_body = "Hello";
        headers = [ ("X-Camavel-Mailable", "test.folding") ];
        idempotency_key = None;
      }
  in
  let eml_lines = String.split_on_char '\n' eml in
  List.iter
    (fun raw_line ->
      let line =
        if String.ends_with ~suffix:"\r" raw_line then
          String.sub raw_line 0 (String.length raw_line - 1)
        else raw_line
      in
      Alcotest.(check bool)
        (Printf.sprintf "eml line <= 998 octets (got %d)" (String.length line))
        true
        (String.length line <= 998);
      for i = 0 to String.length line - 1 do
        Alcotest.(check bool)
          "eml line is pure 7-bit ASCII" true
          (Char.code line.[i] < 0x80)
      done)
    eml_lines;

  (* 4. Mail_capture writes 0o700 dir and 0o600 .eml/.json files *)
  Eio_main.run @@ fun stdenv ->
  let tmp_root =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel-mail-perm-%d-%d" (Unix.getpid ())
         (Random.int 1_000_000))
  in
  Unix.mkdir tmp_root 0o700;
  let dir = Eio.Path.(stdenv#fs / tmp_root) in
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_796_510_052.108;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let driver = Mail.Capture_driver.make ~fs:dir ~clock ~dir:"mail-capture" () in
  let _ = Result.get_ok (driver.send base_valid_msg) in
  let entries =
    Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail-capture")
  in
  let e = List.hd entries in
  let cap_dir = Filename.concat tmp_root "mail-capture" in
  let eml_path = Filename.concat cap_dir (e.id ^ ".eml") in
  let json_path = Filename.concat cap_dir (e.id ^ ".json") in
  Alcotest.(check int)
    "mail-capture dir mode has no group/other bits" 0
    ((Unix.stat cap_dir).st_perm land 0o077);
  Alcotest.(check int)
    ".eml mode has no group/other bits" 0
    ((Unix.stat eml_path).st_perm land 0o077);
  Alcotest.(check int)
    ".json mode has no group/other bits" 0
    ((Unix.stat json_path).st_perm land 0o077)

let test_mail_driver_make_validates_messages () =
  let invoked = ref 0 in
  let svc =
    Mail.Driver.make ~driver_name:"custom_smtp" ~send:(fun _msg ->
        incr invoked;
        Ok
          {
            Mail.message_id = "msg_custom_1@camavel.test";
            driver = "custom_smtp";
            sent_at_s = 1_796_510_000.0;
          })
  in
  Alcotest.(check string) "driver_name preserved" "custom_smtp" svc.driver_name;
  let bad_msg =
    { base_valid_msg with Mail.subject = "Injected\r\nBcc: spy@evil.test" }
  in
  (match svc.send bad_msg with
  | Error (`Invalid_header _) -> ()
  | _ -> Alcotest.fail "Mail.Driver.make should reject CRLF subject");
  Alcotest.(check int) "send not called on invalid message" 0 !invoked;
  let receipt = Result.get_ok (svc.send base_valid_msg) in
  Alcotest.(check int) "send called once on valid message" 1 !invoked;
  Alcotest.(check string) "receipt driver" "custom_smtp" receipt.driver

let test_capture_link_extraction_and_eml_variants () =
  let links =
    Mail.Capture_driver.extract_links
      ~html_body:
        (Some
           "<p>See <A HREF='https://Example.test/A?x=1&amp;y=2'>A &amp; B</A> \
            and <a href=https://example.test/unquoted>unquoted</a>.\n\
            <a href=\"javascript:alert(1)\">bad</a>\n\
            <a href=\"mailto:test@example.test\">mail</a>\n\
            <a href=\"/relative\">relative</a>\n\
            <a href=\"https://example.test/nested\">one <b>two</b></a>\n\
            <a>no href</a>\n\
            <a href=\"https://example.test/entity&#x2F;path\">entity</a>")
      ~text_body:
        "(https://text.test/docs). Also https://text.test/docs, \
         mailto:x@y.test, javascript:void(0), and https://text.test/end."
  in
  let rendered =
    List.map
      (fun (l : Mail.Capture_driver.extracted_link) ->
        match l.source with
        | Mail.Capture_driver.Html_anchor { label } ->
            Printf.sprintf "html:%s|%s" l.url label
        | Plain_text -> "text:" ^ l.url)
      links
  in
  Alcotest.(check (list string))
    "HTML anchors and plain-text links deduplicated"
    [
      "html:https://Example.test/A?x=1&y=2|A & B";
      "html:https://example.test/unquoted|unquoted";
      "html:https://example.test/nested|one two";
      "html:https://example.test/entity&#x2F;path|entity";
      "text:https://text.test/docs";
      "text:https://text.test/end";
    ]
    rendered;
  (match
     Mail.Capture_driver.extract_links ~html_body:None
       ~text_body:"No links here."
   with
  | [] -> ()
  | _ -> Alcotest.fail "plain text without URLs produced links");

  let now = Option.get (Ptime.of_date_time ((2026, 6, 1), ((12, 0, 0), 0))) in
  let entry_id = "20260601T120000000Z-0123456789abcdef0123456789abcdef" in
  let message_id = "msg-1@camavel.local" in
  let text_only =
    Mail.Capture_driver.format_eml ~entry_id ~message_id ~now
      { base_valid_msg with html_body = None; text_body = "Body text" }
  in
  Alcotest.(check bool)
    "text-only eml has Date" true
    (contains_sub ~needle:"Date: " text_only);
  Alcotest.(check bool)
    "text-only eml has Message-ID" true
    (contains_sub ~needle:("Message-ID: <" ^ message_id ^ ">") text_only);
  Alcotest.(check bool)
    "text-only eml has text/plain" true
    (contains_sub ~needle:"Content-Type: text/plain; charset=UTF-8" text_only);
  Alcotest.(check bool)
    "text-only eml has no multipart" false
    (contains_sub ~needle:"multipart/alternative" text_only);
  Alcotest.(check bool)
    "text-only eml has capture id" true
    (contains_sub ~needle:("X-Camavel-Capture-Id: " ^ entry_id) text_only);
  Alcotest.(check bool)
    "text-only eml quoted-printable body" true
    (contains_sub ~needle:"Body text" text_only);
  let count_sub needle haystack =
    let nlen = String.length needle in
    let hlen = String.length haystack in
    let rec loop i acc =
      if i + nlen > hlen then acc
      else if String.sub haystack i nlen = needle then loop (i + nlen) (acc + 1)
      else loop (i + 1) acc
    in
    if nlen = 0 then 0 else loop 0 0
  in
  Alcotest.(check int)
    "camavel mailable header not duplicated by fixture" 0
    (count_sub "X-Camavel-Mailable: auth.password_reset" text_only);
  let html_and_text =
    Mail.Capture_driver.format_eml ~entry_id ~message_id ~now
      {
        base_valid_msg with
        html_body = Some "<p>Hello</p>";
        text_body = "Hello";
        reply_to = Some { name = None; email = "support@example.test" };
        cc = [ { name = Some "Cc"; email = "cc@example.test" } ];
      }
  in
  Alcotest.(check bool)
    "multipart eml" true
    (contains_sub ~needle:"multipart/alternative" html_and_text);
  Alcotest.(check bool)
    "multipart has html part" true
    (contains_sub ~needle:"Content-Type: text/html; charset=UTF-8" html_and_text);
  Alcotest.(check bool)
    "cc header emitted" true
    (contains_sub ~needle:"Cc: " html_and_text);
  Alcotest.(check bool)
    "reply-to header emitted" true
    (contains_sub ~needle:"Reply-To: " html_and_text)

let test_mail_dev_inspector_handler () =
  Eio_main.run @@ fun stdenv ->
  let clock = Eio.Stdenv.clock stdenv in
  with_temp_dir stdenv "camavel_mail_inspector" @@ fun ~path_str:_ ~dir ->
  let driver = Mail.Capture_driver.make ~fs:dir ~clock ~dir:"mail" () in
  let receipt = Result.get_ok (driver.send base_valid_msg) in
  ignore receipt;
  let root_fs = Eio.Stdenv.fs stdenv in
  let mail_dir = Option.get (Eio.Path.native dir) ^ "/mail" in
  let before = Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail") in
  Alcotest.(check int) "capture entries before handler" 1 (List.length before);
  let dev_cfg =
    Cfg.make_test ~app_env:Cfg.App_env.Development ~mail_capture_dir:mail_dir ()
  in
  let prod_cfg =
    Cfg.make_test ~app_env:Cfg.App_env.Production ~mail_capture_dir:mail_dir ()
  in
  let dev_handler =
    Camavel.Mail_dev_inspector.handler ~config:dev_cfg ~fs:root_fs ()
  in
  let prod_handler =
    Camavel.Mail_dev_inspector.handler ~config:prod_cfg ~fs:root_fs ()
  in
  let request ?(headers = []) ?(addr = "127.0.0.1:1234") ?body meth target =
    Camavel_http.Request.make ~headers ?body ~client_addr:addr ~meth ~target ()
  in
  (match prod_handler (request Camavel_http.Method.GET "/_dev/mail") with
  | resp ->
      Alcotest.(check int)
        "production inspector 404" 404
        (Camavel_http.Response.status resp);
      Alcotest.(check (option string))
        "production inspector no-store" (Some "no-store")
        (Camavel_http.Response.header resp "Cache-Control"));
  (match
     dev_handler
       (request ~addr:"203.0.113.9:1234" Camavel_http.Method.GET "/_dev/mail")
   with
  | resp ->
      Alcotest.(check int)
        "remote inspector forbidden" 403
        (Camavel_http.Response.status resp));
  (match dev_handler (request Camavel_http.Method.GET "/_dev/mail") with
  | resp ->
      Alcotest.(check int)
        "dev inspector inbox 200" 200
        (Camavel_http.Response.status resp);
      let body = Camavel_http.Response.body_string resp in
      if not (contains_sub ~needle:"Hello" body) then
        Alcotest.fail ("dev inbox missing subject: " ^ body));
  (match
     dev_handler
       (request
          ~headers:[ ("Accept", "application/json") ]
          Camavel_http.Method.GET "/_dev/mail")
   with
  | resp ->
      Alcotest.(check int)
        "dev inspector JSON inbox" 200
        (Camavel_http.Response.status resp);
      let json =
        Yojson.Safe.from_string (Camavel_http.Response.body_string resp)
      in
      Alcotest.(check bool)
        "inbox JSON messages array" true
        (match Yojson.Safe.Util.member "messages" json with
        | `List _ -> true
        | _ -> false));
  let entries = Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail") in
  let entry = List.hd entries in
  let detail_path = "/_dev/mail/" ^ entry.id in
  List.iter
    (fun target ->
      match dev_handler (request Camavel_http.Method.GET target) with
      | resp ->
          Alcotest.(check int)
            ("detail 200 for " ^ target)
            200
            (Camavel_http.Response.status resp))
    [
      detail_path;
      detail_path ^ "?tab=text";
      detail_path ^ "?tab=headers";
      detail_path ^ "?format=json";
    ];
  (match
     dev_handler (request Camavel_http.Method.GET (detail_path ^ "?format=eml"))
   with
  | resp ->
      Alcotest.(check int)
        "eml detail 200" 200
        (Camavel_http.Response.status resp);
      Alcotest.(check bool)
        "eml content type" true
        (match Camavel_http.Response.header resp "Content-Type" with
        | Some ct ->
            contains_sub ~needle:"message/rfc822" (String.lowercase_ascii ct)
        | None -> false));
  (match
     dev_handler (request Camavel_http.Method.GET "/_dev/mail/not-an-id")
   with
  | resp ->
      Alcotest.(check int)
        "invalid detail id 404" 404
        (Camavel_http.Response.status resp));
  (match dev_handler (request Camavel_http.Method.PUT "/_dev/mail") with
  | resp ->
      Alcotest.(check int)
        "unsupported method 404" 404
        (Camavel_http.Response.status resp));
  (match dev_handler (request Camavel_http.Method.DELETE "/_dev/mail") with
  | resp ->
      Alcotest.(check int)
        "delete without origin rejected" 419
        (Camavel_http.Response.status resp));
  (match dev_handler (request Camavel_http.Method.POST "/_dev/mail/clear") with
  | resp ->
      Alcotest.(check int)
        "POST clear without override 405" 405
        (Camavel_http.Response.status resp));
  (match
     dev_handler
       (request
          ~headers:
            [
              ("Origin", "http://127.0.0.1:8000");
              ("Content-Type", "application/x-www-form-urlencoded");
            ]
          ~body:"_method=DELETE" Camavel_http.Method.POST "/_dev/mail/clear")
   with
  | resp ->
      Alcotest.(check int)
        "POST clear with override 303" 303
        (Camavel_http.Response.status resp));
  (match
     dev_handler
       (request
          ~headers:[ ("Origin", "http://127.0.0.1:8000") ]
          Camavel_http.Method.DELETE "/_dev/mail")
   with
  | resp ->
      Alcotest.(check int)
        "delete with origin 200" 200
        (Camavel_http.Response.status resp);
      let json =
        Yojson.Safe.from_string (Camavel_http.Response.body_string resp)
      in
      Alcotest.(check int)
        "cleared count" 0
        Yojson.Safe.Util.(json |> member "cleared" |> to_int));
  (match dev_handler (request Camavel_http.Method.GET "/_dev/mail") with
  | resp ->
      Alcotest.(check bool)
        "empty inbox HTML rendered" true
        (contains_sub ~needle:"Captured mail inbox (0)"
           (Camavel_http.Response.body_string resp)));
  let text_receipt =
    Result.get_ok
      (driver.send
         {
           base_valid_msg with
           html_body = None;
           text_body = "Plain body only";
           subject = "Plain only";
         })
  in
  ignore text_receipt;
  let text_entry =
    Result.get_ok (Mail.Capture_driver.list ~fs:dir ~dir:"mail") |> List.hd
  in
  (match
     dev_handler
       (request Camavel_http.Method.GET
          ("/_dev/mail/" ^ text_entry.id ^ "?tab=text"))
   with
  | resp ->
      Alcotest.(check bool)
        "plain text body rendered" true
        (contains_sub ~needle:"Plain body only"
           (Camavel_http.Response.body_string resp)));
  List.iter
    (fun addr ->
      match
        dev_handler
          (request ~addr Camavel_http.Method.GET "/_dev/mail?format=json")
      with
      | resp ->
          Alcotest.(check int)
            ("local inspector address allowed " ^ addr)
            200
            (Camavel_http.Response.status resp))
    [
      "unix:/tmp/socket";
      "[::1]:1234";
      "localhost:1234";
      "[::ffff:127.0.0.1]:1234";
    ];
  Alcotest.(check bool)
    "dev router entries present" true
    (List.length
       (Camavel.Mail_dev_inspector.router_entries ~config:dev_cfg ~fs:root_fs ())
    > 0);
  Alcotest.(check bool)
    "production router entries empty" true
    (Camavel.Mail_dev_inspector.router_entries ~config:prod_cfg ~fs:root_fs ()
    = [])

let test_capture_formatting_and_entry_validation () =
  let now_for month =
    Option.get (Ptime.of_date_time ((2026, month, 2), ((12, 0, 0), 0)))
  in
  List.iter
    (fun month ->
      let eml =
        Mail.Capture_driver.format_eml
          ~entry_id:"20260601T120000000Z-0123456789abcdef0123456789abcdef"
          ~message_id:"m@test" ~now:(now_for month) base_valid_msg
      in
      Alcotest.(check bool)
        ("Date header month " ^ string_of_int month)
        true
        (contains_sub ~needle:"Date: " eml))
    (List.init 12 (fun i -> i + 1));
  Alcotest.(check bool)
    "valid capture id" true
    (Mail.Capture_driver.is_valid_entry_id
       "20260601T120000000Z-0123456789abcdef0123456789abcdef");
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        ("invalid capture id " ^ bad)
        false
        (Mail.Capture_driver.is_valid_entry_id bad))
    [
      "";
      "20260601T120000000Z";
      "20260601T12000000Z-0123456789abcdef0123456789abcdef";
      "20260601X120000000Z-0123456789abcdef0123456789abcdef";
      "20260601T120000000Z-0123456789ABCDEF0123456789abcdef";
      "../20260601T120000000Z-0123456789abcdef0123456789abcdef";
    ];
  let links =
    Mail.Capture_driver.extract_links ~html_body:None
      ~text_body:
        "See https://a.test/?x=1&amp;y=2 and (https://b.test/path). \
         <https://c.test/>"
  in
  let urls =
    List.map (fun (l : Mail.Capture_driver.extracted_link) -> l.url) links
  in
  Alcotest.(check (list string))
    "plain text entity and punctuation trimming"
    [ "https://a.test/?x=1&amp;y=2"; "https://b.test/path"; "https://c.test/" ]
    urls;
  let html_links =
    Mail.Capture_driver.extract_links
      ~html_body:
        (Some
           "<a href=\"https://d.test/a?x=1&amp;y=2&amp;z=3\">A &lt;b&gt; \
            &quot;q&quot; &#39;s&#39; &#x27;t&#x27;</a>")
      ~text_body:""
  in
  (match html_links with
  | [
   {
     Mail.Capture_driver.url = "https://d.test/a?x=1&y=2&z=3";
     source = Mail.Capture_driver.Html_anchor { label };
     _;
   };
  ] ->
      Alcotest.(check string) "HTML entity label" "A <b> \"q\" 's' 't'" label
  | _ -> Alcotest.fail "HTML entity link not parsed");
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        ("capture id rejected " ^ bad)
        false
        (Mail.Capture_driver.is_valid_entry_id bad))
    [
      "2026060T120000000Z-0123456789abcdef0123456789abcdef";
      "20260601T120000000Z_0123456789abcdef0123456789abcdef";
      "20260601T120000000Z-0123456789abcdef0123456789abcde";
      "20260601T120000000Z-0123456789abcdef0123456789abcdef0";
      "2026O601T120000000Z-0123456789abcdef0123456789abcdef";
      "20260601T120000000Z-0123456789abcdef0123456789abcdeF";
      " 20260601T120000000Z-0123456789abcdef0123456789abcdef";
    ];
  let html_edges =
    Mail.Capture_driver.extract_links
      ~html_body:
        (Some
           "<A HREF='https://upper.test/x'>Up</A><a class=\"c\" \
            href=https://unquoted.test/y>Unquoted</a><a name=\"anchor\">No \
            href</a><a href=\"mailto:ada@example.test\">Mail</a><a \
            href=\"https://nested.test/z\"><span>Nested</span> label</a>")
      ~text_body:""
  in
  let html_urls =
    List.map (fun (l : Mail.Capture_driver.extracted_link) -> l.url) html_edges
  in
  Alcotest.(check (list string))
    "HTML anchor case, quoting, and no-href handling"
    [
      "https://upper.test/x"; "https://unquoted.test/y"; "https://nested.test/z";
    ]
    html_urls;
  let qp_body =
    "line with equals = and trailing spaces   \n\
     caf\xc3\xa9 and a very long line that should wrap when the quoted \
     printable encoder reaches its soft limit because it keeps going with more \
     words"
  in
  let now = now_for 6 in
  let entry_id = "20260601T120000000Z-0123456789abcdef0123456789abcdef" in
  let message_id = "msg-1@camavel.local" in
  let qp_eml =
    Mail.Capture_driver.format_eml ~entry_id ~message_id ~now
      { base_valid_msg with text_body = qp_body }
  in
  Alcotest.(check bool)
    "quoted-printable equals escaped" true
    (contains_sub ~needle:"=3D" qp_eml);
  Alcotest.(check bool)
    "quoted-printable UTF-8 bytes escaped" true
    (contains_sub ~needle:"=C3=A9" qp_eml);
  Alcotest.(check bool)
    "quoted-printable long body folds" true
    (contains_sub ~needle:"=\r\n" qp_eml);
  Alcotest.(check bool)
    "quoted-printable trailing spaces escaped" true
    (contains_sub ~needle:"=20" qp_eml);
  let invalid_from =
    Mail.Capture_driver.format_eml ~entry_id ~message_id ~now
      {
        base_valid_msg with
        from_ = { name = Some "Bad <Name>"; email = "not an email" };
      }
  in
  Alcotest.(check bool)
    "invalid from falls back to raw email" true
    (contains_sub ~needle:"not an email" invalid_from);

  Eio_main.run @@ fun stdenv ->
  let clock = Eio.Stdenv.clock stdenv in
  with_temp_dir stdenv "camavel_capture_edges" @@ fun ~path_str:_ ~dir ->
  let capture_dir = Eio.Path.(dir / "mail") in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 capture_dir;
  let id = "20260601T120000000Z-0123456789abcdef0123456789abcdef" in
  let write name content =
    Out_channel.with_open_bin
      (Option.get (Eio.Path.native Eio.Path.(capture_dir / name)))
      (fun oc -> output_string oc content)
  in
  write (id ^ ".json") "not-json";
  (match Mail.Capture_driver.get ~fs:dir ~dir:"mail" ~id with
  | Error _ -> ()
  | Ok None -> Alcotest.fail "corrupt capture entry returned None"
  | Ok (Some _) -> Alcotest.fail "corrupt capture entry decoded");
  (match Mail.Capture_driver.read_eml ~fs:dir ~dir:"mail" ~id with
  | Ok None -> ()
  | _ -> Alcotest.fail "missing eml expected Ok None");
  let driver = Mail.Capture_driver.make ~fs:dir ~clock ~dir:"mail" () in
  Alcotest.(check (result int string))
    "clear missing dir returns zero" (Ok 0)
    (Mail.Capture_driver.clear ~fs:dir ~dir:"missing");
  Alcotest.(check (result (list string) string))
    "list missing dir is empty" (Ok [])
    (Result.map
       (List.map (fun (e : Mail.Capture_driver.captured_entry) -> e.id))
       (Mail.Capture_driver.list ~fs:dir ~dir:"missing"));
  Alcotest.(check (result (option string) string))
    "read invalid id is none" (Ok None)
    (Mail.Capture_driver.read_eml ~fs:dir ~dir:"mail" ~id:"bad");
  Alcotest.(check (result bool string))
    "exists invalid id is false" (Ok false)
    (Mail.Capture_driver.get ~fs:dir ~dir:"mail" ~id:"bad"
    |> Result.map Option.is_some);
  ignore (Result.get_ok (driver.send base_valid_msg));
  match Mail.Capture_driver.list ~fs:dir ~dir:"mail" with
  | Ok entries ->
      Alcotest.(check int)
        "corrupt entry skipped on list" 1 (List.length entries)
  | Error _ -> Alcotest.fail "capture list failed"

let () =
  Alcotest.run "test_mail_mailable"
    [
      ( "Header_injection",
        [
          Alcotest.test_case "Address, Header, reserved names, and Config"
            `Quick test_address_and_header_validation;
          Alcotest.test_case "QCheck2 1,000 adversarial CRLF/NUL/C0/DEL cases"
            `Quick test_qcheck_crlf_fuzz;
        ] );
      ( "Validate_message",
        [
          Alcotest.test_case
            "defense-in-depth at Capture_driver and Mail.Fake boundaries" `Quick
            test_validate_message_defense_in_depth;
          Alcotest.test_case "Mail.Driver.make enforces validate_message" `Quick
            test_mail_driver_make_validates_messages;
        ] );
      ( "Mailable_contract",
        [
          Alcotest.test_case
            "Contract.t JSON codec + Camavel_html + plain-text companion" `Quick
            test_mailable_contract_and_rendering;
        ] );
      ( "Capture_driver",
        [
          Alcotest.test_case
            "atomic .eml + .json, quoted-printable <= 998B, link extraction, \
             pruning, and clear"
            `Quick test_capture_driver_atomic_eml_links_and_pruning;
          Alcotest.test_case
            "0o600 permissions, RFC 2047 folding, reserved \
             X-Camavel-Capture-Id, and outside-Eio safety"
            `Quick test_mail_hardening_perms_folding_and_outside_eio;
          Alcotest.test_case "link extraction and eml variants" `Quick
            test_capture_link_extraction_and_eml_variants;
          Alcotest.test_case
            "dev inspector production/remote/inbox/detail/delete" `Quick
            test_mail_dev_inspector_handler;
          Alcotest.test_case "formatting, IDs, entities, and corrupt entries"
            `Quick test_capture_formatting_and_entry_validation;
        ] );
    ]
