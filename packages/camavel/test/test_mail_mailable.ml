(* MIT License. Unit and QCheck2 tests for Camavel.Mail headers, addresses, mailables, and capture. *)

module Mail = Camavel.Mail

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
        ] );
    ]
