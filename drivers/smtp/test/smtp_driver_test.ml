(* MIT License. Unit, QCheck2, and Eio mock server tests for camavel_driver_smtp. *)

module Tls_transport = Camavel_driver_smtp.Tls_transport
module Mime_builder = Camavel_driver_smtp.Mime_builder
module Smtp_driver = Camavel_driver_smtp.Smtp_driver
module Http_mail_driver = Camavel_driver_smtp.Http_mail_driver

let secret_exn s = Result.get_ok (Camavel.Secret.of_nonempty_token s)

let contains_sub ~sub s =
  let slen = String.length s in
  let nlen = String.length sub in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > slen then false
      else if String.sub s i nlen = sub then true
      else loop (i + 1)
    in
    loop 0

let split_crlf_lines s =
  let len = String.length s in
  let rec loop start acc =
    if start >= len then List.rev acc
    else
      let rec find i =
        if i + 1 < len && s.[i] = '\r' && s.[i + 1] = '\n' then Some i
        else if i >= len then None
        else find (i + 1)
      in
      match find start with
      | None -> List.rev (String.sub s start (len - start) :: acc)
      | Some idx -> loop (idx + 2) (String.sub s start (idx - start) :: acc)
  in
  loop 0 []

let has_bare_lf_or_cr s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      match s.[i] with
      | '\r' -> if i + 1 < len && s.[i + 1] = '\n' then loop (i + 2) else true
      | '\n' -> true
      | _ -> loop (i + 1)
  in
  loop 0

let sample_message : Camavel.Mail.message =
  {
    from_ = { name = Some "Camavel"; email = "noreply@camavel.example" };
    to_ = [ { name = Some "Nora Vance"; email = "nora@acme.test" } ];
    cc = [ { name = None; email = "team@acme.test" } ];
    bcc = [ { name = None; email = "audit-bcc@acme.test" } ];
    reply_to = Some { name = None; email = "support@camavel.example" };
    subject = "Résumé: Welcome to Camavel (UTF-8 café)";
    html_body =
      Some
        "<!DOCTYPE html><html lang=\"en\"><body><p>Reset link &amp; \
         notes.</p><p>................................................................................</p></body></html>";
    text_body =
      "Reset your password:\n\
       .leading-dot line\n\
       .\n\
       MAIL FROM:<spoof@evil.test>\n" ^ String.make 120 'x' ^ "   \n";
    headers =
      [
        ("X-Camavel-Mailable", "auth.password_reset");
        ("X-Camavel-Idempotency-Key", "password_reset:req_0195");
      ];
    idempotency_key = Some "password_reset:req_0195";
  }

(* ---- 1. Mime_and_dot_stuffing ---- *)

let test_mime_builder_rfc5322_and_bcc_privacy () =
  let now = Option.get (Ptime.of_date_time ((2026, 12, 6), ((12, 0, 0), 0))) in
  let rendered =
    Result.get_ok
      (Mime_builder.build ~now ~boundary:"=_camavel_test_bnd" sample_message)
  in
  Alcotest.(check string)
    "envelope_from" "noreply@camavel.example" rendered.envelope_from;
  Alcotest.(check (list string))
    "envelope_recipients include to + cc + bcc"
    [ "nora@acme.test"; "team@acme.test"; "audit-bcc@acme.test" ]
    rendered.envelope_recipients;
  Alcotest.(check bool)
    "zero bare LF or CR in crlf_message" false
    (has_bare_lf_or_cr rendered.crlf_message);
  Alcotest.(check bool)
    "zero Bcc header in MIME output" false
    (contains_sub ~sub:"Bcc:" rendered.crlf_message
    || contains_sub ~sub:"bcc:" rendered.crlf_message
    || contains_sub ~sub:"audit-bcc@acme.test" rendered.crlf_message);
  Alcotest.(check bool)
    "RFC 2047 UTF-8 encoded subject" true
    (contains_sub ~sub:"Subject: =?UTF-8?B?" rendered.crlf_message);
  Alcotest.(check bool)
    "multipart/alternative present" true
    (contains_sub ~sub:"multipart/alternative" rendered.crlf_message);
  (* text/plain appears before text/html *)
  let idx_of sub s =
    let slen = String.length s in
    let nlen = String.length sub in
    let rec loop i =
      if i + nlen > slen then -1
      else if String.sub s i nlen = sub then i
      else loop (i + 1)
    in
    loop 0
  in
  let plain_pos = idx_of "Content-Type: text/plain" rendered.crlf_message in
  let html_pos = idx_of "Content-Type: text/html" rendered.crlf_message in
  Alcotest.(check bool)
    "text/plain before text/html" true
    (plain_pos >= 0 && html_pos > plain_pos);
  (* Every line in crlf_message is <= 76 octets *)
  let lines = split_crlf_lines rendered.crlf_message in
  List.iter
    (fun line ->
      Alcotest.(check bool)
        (Printf.sprintf "MIME line <= 76 octets (len=%d): %S"
           (String.length line) line)
        true
        (String.length line <= 76))
    lines;
  (* Dot-stuffed payload ends with "\r\n.\r\n" and never contains "\r\n.\r\n" earlier *)
  let payload = rendered.dot_stuffed_data_payload in
  Alcotest.(check bool)
    "ends with CRLF.CRLF" true
    (String.ends_with ~suffix:"\r\n.\r\n" payload);
  let body_before_term = String.sub payload 0 (String.length payload - 3) in
  Alcotest.(check bool)
    "no premature lone-dot terminator in dot-stuffed payload" false
    (contains_sub ~sub:"\r\n.\r\n" body_before_term);
  Alcotest.(check string)
    "dot_unstuff recovers exact crlf_message" rendered.crlf_message
    (Mime_builder.dot_unstuff body_before_term)

let test_qcheck_dot_stuffing_1000 () =
  let dot_heavy_gen =
    let open QCheck2.Gen in
    let atom =
      oneof
        [
          return ".";
          return "..";
          return "\r\n.\r\n";
          return "\n.\n";
          return "\r.\r";
          return "MAIL FROM:<x>";
          return "hello=world ";
          string_small;
        ]
    in
    map (String.concat "") (list_size (int_range 1 12) atom)
  in
  let prop =
    QCheck2.Test.make ~count:1000
      ~name:"dot_stuff / dot_unstuff lossless & zero premature lone-dot"
      dot_heavy_gen (fun raw ->
        let stuffed = Mime_builder.dot_stuff raw in
        let expected_norm =
          let c = Mime_builder.canonicalize_crlf raw in
          if String.ends_with ~suffix:"\r\n" c then c else c ^ "\r\n"
        in
        let unstuffed = Mime_builder.dot_unstuff stuffed in
        let lines = split_crlf_lines stuffed in
        let no_single_dot_line =
          List.for_all (fun line -> not (String.equal line ".")) lines
        in
        (not (has_bare_lf_or_cr stuffed))
        && no_single_dot_line
        && String.equal unstuffed expected_norm)
  in
  QCheck2.Test.check_exn prop

(* ---- 2. Smtp_starttls_and_implicit ---- *)

let test_smtp_starttls_and_implicit_tls () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net stdenv in
  let clock = Eio.Stdenv.clock stdenv in
  let pw_raw = "smtp-secret-pass-42" in
  let pw = secret_exn pw_raw in
  Smtp_mock_server.with_server ~sw ~net ~fault:Stall_quit () (fun mock ->
      let cfg =
        Result.get_ok
          (Smtp_driver.Config.make ~host:"127.0.0.1"
             ~port:(Smtp_mock_server.port mock)
             ~tls_mode:Smtp_driver.Cleartext_local_only ~command_timeout_s:0.3
             ())
      in
      let mail =
        Smtp_driver.to_mail (Smtp_driver.make ~config:cfg ~net ~clock ())
      in
      Alcotest.(check bool)
        "accepted DATA survives stalled QUIT" true
        (Result.is_ok (mail.send sample_message)));
  (* 1. Starttls_required flow *)
  Smtp_mock_server.with_server ~sw ~net ~implicit_tls:false
    ~expected_auth:("mailuser", pw_raw) () (fun mock ->
      let cfg =
        Result.get_ok
          (Smtp_driver.Config.make ~host:"127.0.0.1"
             ~port:(Smtp_mock_server.port mock)
             ~tls_mode:Smtp_driver.Starttls_required
             ~ehlo_domain:"app.camavel.test"
             ~auth:(Smtp_driver.Plain { username = "mailuser"; password = pw })
             ())
      in
      (* Verify Config.pp redacts password *)
      let printed = Format.asprintf "%a" Smtp_driver.Config.pp cfg in
      Alcotest.(check bool)
        "Smtp_driver.Config.pp prints <REDACTED>" true
        (contains_sub ~sub:"<REDACTED>" printed);
      Alcotest.(check bool)
        "Smtp_driver.Config.pp does not leak password" false
        (contains_sub ~sub:pw_raw printed);
      let drv =
        Smtp_driver.make ~config:cfg ~net ~clock
          ~tls_upgrader:(Smtp_mock_server.client_tls_upgrader mock)
          ()
      in
      let mail = Smtp_driver.to_mail drv in
      let receipt = Result.get_ok (mail.send sample_message) in
      Alcotest.(check string) "receipt driver is smtp" "smtp" receipt.driver;
      Alcotest.(check bool)
        "non-empty message_id" true
        (String.length receipt.message_id > 5);
      let rec wait_sessions attempts =
        match Smtp_mock_server.sessions mock with
        | _ :: _ as ss -> ss
        | [] when attempts > 0 ->
            Eio.Time.sleep clock 0.01;
            wait_sessions (attempts - 1)
        | [] -> []
      in
      let sessions = wait_sessions 100 in
      Alcotest.(check int) "1 SMTP session recorded" 1 (List.length sessions);
      let s = List.hd sessions in
      Alcotest.(check (option string))
        "EHLO before TLS" (Some "app.camavel.test") s.ehlo_before_tls;
      Alcotest.(check bool) "TLS upgraded" true s.tls_upgraded;
      Alcotest.(check (option string))
        "fresh EHLO after TLS" (Some "app.camavel.test") s.ehlo_after_tls;
      Alcotest.(check (option string))
        "authenticated user" (Some "mailuser") s.authenticated_user;
      Alcotest.(check (option string))
        "MAIL FROM" (Some "noreply@camavel.example") s.mail_from;
      Alcotest.(check (list string))
        "RCPT TO includes Bcc"
        [ "nora@acme.test"; "team@acme.test"; "audit-bcc@acme.test" ]
        s.rcpt_to;
      Alcotest.(check bool) "QUIT received" true s.quit_received;
      let mime = Option.get s.unstuffed_mime in
      Alcotest.(check bool)
        "unstuffed MIME keeps leading-dot line" true
        (contains_sub ~sub:"\r\n.leading-dot line\r\n.\r\n" mime);
      Alcotest.(check bool)
        "unstuffed MIME has zero Bcc header" false
        (contains_sub ~sub:"audit-bcc@acme.test" mime));

  (* 2. Implicit_tls flow (port 465 style) *)
  Smtp_mock_server.with_server ~sw ~net ~implicit_tls:true
    ~expected_auth:("smtps-user", pw_raw) () (fun mock ->
      let cfg =
        Result.get_ok
          (Smtp_driver.Config.make ~host:"127.0.0.1"
             ~port:(Smtp_mock_server.port mock)
             ~tls_mode:Smtp_driver.Implicit_tls ~ehlo_domain:"app.camavel.test"
             ~auth:
               (Smtp_driver.Plain { username = "smtps-user"; password = pw })
             ())
      in
      let drv =
        Smtp_driver.make ~config:cfg ~net ~clock
          ~tls_upgrader:(Smtp_mock_server.client_tls_upgrader mock)
          ()
      in
      let receipt =
        Result.get_ok ((Smtp_driver.to_mail drv).send sample_message)
      in
      Alcotest.(check string) "implicit TLS driver" "smtp" receipt.driver;
      let rec wait_first attempts =
        match Smtp_mock_server.sessions mock with
        | s :: _ -> s
        | [] when attempts > 0 ->
            Eio.Time.sleep clock 0.01;
            wait_first (attempts - 1)
        | [] -> Alcotest.fail "Expected mock SMTP server to record a session"
      in
      let s = wait_first 100 in
      Alcotest.(check (option string))
        "no pre-TLS EHLO on Implicit_tls" None s.ehlo_before_tls;
      Alcotest.(check bool) "TLS upgraded immediately" true s.tls_upgraded;
      Alcotest.(check (option string))
        "post-TLS EHLO" (Some "app.camavel.test") s.ehlo_after_tls;
      Alcotest.(check (option string))
        "authenticated user" (Some "smtps-user") s.authenticated_user;
      Alcotest.(check bool) "QUIT received" true s.quit_received);

  (* 3. Config.decode check *)
  let src =
    Camavel.Config.Source.of_assoc
      [
        ("SMTP_HOST", "smtp.example.test");
        ("SMTP_PORT", "587");
        ("SMTP_TLS_MODE", "starttls");
        ("SMTP_EHLO_DOMAIN", "mailer.example.test");
        ("SMTP_USERNAME", "u");
        ("SMTP_PASSWORD", pw_raw);
      ]
  in
  let decoded = Result.get_ok (Smtp_driver.Config.decode src) in
  Alcotest.(check string) "decoded host" "smtp.example.test" decoded.host;
  Alcotest.(check int) "decoded port" 587 decoded.port

(* ---- 3. Smtp_security_and_errors ---- *)

let test_smtp_security_and_error_guards () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net stdenv in
  let clock = Eio.Stdenv.clock stdenv in
  let pw_raw = "top-secret-smtp-password-xyz" in
  let pw = secret_exn pw_raw in

  (* 1. Missing STARTTLS aborts before AUTH PLAIN *)
  Smtp_mock_server.with_server ~sw ~net ~fault:Omit_starttls_capability ()
    (fun mock ->
      let cfg =
        Result.get_ok
          (Smtp_driver.Config.make ~host:"127.0.0.1"
             ~port:(Smtp_mock_server.port mock)
             ~tls_mode:Smtp_driver.Starttls_required
             ~auth:(Smtp_driver.Plain { username = "user"; password = pw })
             ())
      in
      let drv =
        Smtp_driver.make ~config:cfg ~net ~clock
          ~tls_upgrader:(Smtp_mock_server.client_tls_upgrader mock)
          ()
      in
      (match Smtp_driver.send drv sample_message with
      | Error (`Transport_failed msg) ->
          Alcotest.(check bool)
            "mentions STARTTLS" true
            (contains_sub ~sub:"STARTTLS" msg);
          Alcotest.(check bool)
            "no password leak" false
            (contains_sub ~sub:pw_raw msg)
      | _ -> Alcotest.fail "Expected Transport_failed when STARTTLS omitted");
      let rec wait_first attempts =
        match Smtp_mock_server.sessions mock with
        | s :: _ -> s
        | [] when attempts > 0 ->
            Eio.Time.sleep clock 0.01;
            wait_first (attempts - 1)
        | [] -> Alcotest.fail "Expected mock SMTP server to record a session"
      in
      let s = wait_first 100 in
      Alcotest.(check (option string))
        "AUTH PLAIN was never sent" None s.authenticated_user);

  (* 2. CVE-2011-0411 pipelined pre-TLS bytes injected after 220 Ready *)
  Smtp_mock_server.with_server ~sw ~net
    ~fault:(Inject_pipelined_bytes_after_starttls_220 "250 spoofed\r\n") ()
    (fun mock ->
      let cfg =
        Result.get_ok
          (Smtp_driver.Config.make ~host:"127.0.0.1"
             ~port:(Smtp_mock_server.port mock)
             ~tls_mode:Smtp_driver.Starttls_required
             ~auth:(Smtp_driver.Plain { username = "user"; password = pw })
             ())
      in
      let drv =
        Smtp_driver.make ~config:cfg ~net ~clock
          ~tls_upgrader:(Smtp_mock_server.client_tls_upgrader mock)
          ()
      in
      (match Smtp_driver.send drv sample_message with
      | Error (`Transport_failed msg) ->
          Alcotest.(check bool)
            "mentions pipelined injection" true
            (contains_sub ~sub:"CVE-2011-0411" msg)
      | _ -> Alcotest.fail "Expected Transport_failed for CVE-2011-0411");
      let rec wait_first attempts =
        match Smtp_mock_server.sessions mock with
        | s :: _ -> s
        | [] when attempts > 0 ->
            Eio.Time.sleep clock 0.01;
            wait_first (attempts - 1)
        | [] -> Alcotest.fail "Expected mock SMTP server to record a session"
      in
      let s = wait_first 100 in
      Alcotest.(check bool)
        "TLS not upgraded after injection" false s.tls_upgraded;
      Alcotest.(check (option string))
        "AUTH never sent after injection" None s.authenticated_user);

  (* 3. Cleartext AUTH PLAIN refused on non-loopback host by default *)
  let remote_cfg =
    Result.get_ok
      (Smtp_driver.Config.make ~host:"smtp.remote.example" ~port:25
         ~tls_mode:Smtp_driver.Cleartext_local_only
         ~auth:(Smtp_driver.Plain { username = "user"; password = pw })
         ())
  in
  let remote_drv = Smtp_driver.make ~config:remote_cfg ~net ~clock () in
  (match Smtp_driver.send remote_drv sample_message with
  | Error (`Transport_failed msg) ->
      Alcotest.(check bool)
        "refuses cleartext AUTH PLAIN" true
        (contains_sub ~sub:"Refusing cleartext AUTH PLAIN" msg)
  | _ -> Alcotest.fail "Expected cleartext AUTH PLAIN refusal");
  Alcotest.(check bool)
    "is_loopback_host localhost" true
    (Tls_transport.is_loopback_host "LOCALHOST");
  Alcotest.(check bool)
    "is_loopback_host 127.0.0.1" true
    (Tls_transport.is_loopback_host "127.0.0.1");
  Alcotest.(check bool)
    "is_loopback_host remote false" false
    (Tls_transport.is_loopback_host "smtp.remote.example");

  (* 4. CRLF header/address injection rejected before socket *)
  let injected_msg =
    { sample_message with subject = "Hello\r\nBcc: evil@attacker.test" }
  in
  (match (Smtp_driver.to_mail remote_drv).send injected_msg with
  | Error (`Invalid_header _) -> ()
  | _ -> Alcotest.fail "Expected Invalid_header for CRLF subject injection");

  (* 5. 535 AUTH failure, 550 RCPT rejection, and 421 transient DATA error *)
  Smtp_mock_server.with_server ~sw ~net ~fault:Reject_auth_535 () (fun mock ->
      let cfg =
        Result.get_ok
          (Smtp_driver.Config.make ~host:"127.0.0.1"
             ~port:(Smtp_mock_server.port mock)
             ~tls_mode:Smtp_driver.Cleartext_local_only
             ~auth:(Smtp_driver.Plain { username = "user"; password = pw })
             ())
      in
      let drv = Smtp_driver.make ~config:cfg ~net ~clock () in
      match Smtp_driver.send drv sample_message with
      | Error (`Transport_failed msg) ->
          Alcotest.(check bool)
            "535 in detail" true
            (contains_sub ~sub:"535" msg);
          Alcotest.(check bool)
            "535 does not leak password" false
            (contains_sub ~sub:pw_raw msg)
      | _ -> Alcotest.fail "Expected Transport_failed on 535");

  Smtp_mock_server.with_server ~sw ~net
    ~fault:(Reject_rcpt_550 "audit-bcc@acme.test") () (fun mock ->
      let cfg =
        Result.get_ok
          (Smtp_driver.Config.make ~host:"127.0.0.1"
             ~port:(Smtp_mock_server.port mock)
             ~tls_mode:Smtp_driver.Cleartext_local_only ())
      in
      let drv = Smtp_driver.make ~config:cfg ~net ~clock () in
      match Smtp_driver.send drv sample_message with
      | Error (`Invalid_recipient msg) ->
          Alcotest.(check bool)
            "550 in detail" true
            (contains_sub ~sub:"550" msg)
      | _ -> Alcotest.fail "Expected Invalid_recipient on 550");

  Smtp_mock_server.with_server ~sw ~net ~fault:Transient_421_on_data ()
    (fun mock ->
      let cfg =
        Result.get_ok
          (Smtp_driver.Config.make ~host:"127.0.0.1"
             ~port:(Smtp_mock_server.port mock)
             ~tls_mode:Smtp_driver.Cleartext_local_only ())
      in
      let drv = Smtp_driver.make ~config:cfg ~net ~clock () in
      match Smtp_driver.send drv sample_message with
      | Error (`Transport_failed msg) ->
          Alcotest.(check bool)
            "421 in detail" true
            (contains_sub ~sub:"421" msg)
      | _ -> Alcotest.fail "Expected Transport_failed on 421")

(* The first resolved address refuses the connection, so the next one has to be
   tried. The resolver is a mock, because a build environment may not resolve
   localhost or may give it only one address. *)
let test_smtp_tries_every_address () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net stdenv in
  let clock = Eio.Stdenv.clock stdenv in
  Smtp_mock_server.with_server ~sw ~net () (fun mock ->
      let port = Smtp_mock_server.port mock in
      let relay = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
      let resolver = Eio_mock.Net.make "resolver" in
      Eio_mock.Net.on_getaddrinfo resolver
        [ `Return [ `Tcp (Eio.Net.Ipaddr.V6.loopback, port); relay ] ];
      Eio_mock.Net.on_connect resolver
        [
          `Raise
            (Eio.Net.err
               (Connection_failure (Refused Eio_mock.Simulated_failure)));
          `Run (fun () -> Eio.Net.connect ~sw net relay);
        ];
      let config =
        Result.get_ok
          (Smtp_driver.Config.make ~host:"relay.test" ~port
             ~tls_mode:Smtp_driver.Cleartext_local_only ())
      in
      match
        Smtp_driver.send
          (Smtp_driver.make ~config ~net:resolver ~clock ())
          sample_message
      with
      | Ok _ -> ()
      | Error error -> Alcotest.fail (Camavel.Mail.error_to_string error))

let test_smtp_leaves_unresponsive_address () =
  Eio_main.run @@ fun stdenv ->
  let clock = Eio.Stdenv.clock stdenv in
  let net = Eio_mock.Net.make "net" in
  let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, 25) in
  Eio_mock.Net.on_getaddrinfo net [ `Return [ addr; addr ] ];
  let second = ref false in
  Eio_mock.Net.on_connect net
    [
      `Run Eio.Fiber.await_cancel;
      `Run
        (fun () ->
          second := true;
          failwith "second address reached");
    ];
  let config =
    Result.get_ok
      (Smtp_driver.Config.make ~host:"relay.test" ~port:25
         ~tls_mode:Smtp_driver.Cleartext_local_only ~command_timeout_s:0.6 ())
  in
  (match
     Smtp_driver.send (Smtp_driver.make ~config ~net ~clock ()) sample_message
   with
  | Ok _ -> Alcotest.fail "the mock relay does not accept mail"
  | Error _ -> ());
  Alcotest.(check bool) "the next address is tried in time" true !second

(* ---- 4. Http_transactional_mail ---- *)

let test_http_mail_resend_and_postmark () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net stdenv in
  let clock = Eio.Stdenv.clock stdenv in

  (* 1. Resend *)
  let resend_tok_raw = "re_live_secret_token_987654" in
  let resend_tok = secret_exn resend_tok_raw in
  Http_mail_mock_server.with_server ~sw ~net
    ~expected_provider:Http_mail_driver.Resend ~expected_token:resend_tok_raw
    (fun mock ->
      let cfg =
        Result.get_ok
          (Http_mail_driver.Config.make ~provider:Http_mail_driver.Resend
             ~api_token:resend_tok
             ~endpoint:(Http_mail_mock_server.endpoint_uri mock)
             ())
      in
      let printed = Format.asprintf "%a" Http_mail_driver.Config.pp cfg in
      Alcotest.(check bool)
        "Http Config.pp redacts token" false
        (contains_sub ~sub:resend_tok_raw printed);
      let drv = Http_mail_driver.make ~config:cfg ~net ~clock () in
      let mail = Http_mail_driver.to_mail drv in
      let receipt = Result.get_ok (mail.send sample_message) in
      Alcotest.(check string) "Resend receipt driver" "resend" receipt.driver;
      Alcotest.(check string)
        "Resend receipt message_id" "re_mock_0001" receipt.message_id;
      let calls = Http_mail_mock_server.calls mock in
      Alcotest.(check int) "1 Resend call" 1 (List.length calls);
      let c = List.hd calls in
      Alcotest.(check string) "Resend path" "/emails" c.path;
      let header_ci k =
        List.find_map
          (fun (hk, hv) ->
            if String.equal (String.lowercase_ascii hk) k then Some hv else None)
          c.headers
      in
      Alcotest.(check (option string))
        "Resend Bearer header"
        (Some ("Bearer " ^ resend_tok_raw))
        (header_ci "authorization");
      Alcotest.(check (option string))
        "Resend Idempotency-Key header" (Some "password_reset:req_0195")
        (header_ci "idempotency-key");
      (* 422 maps to Invalid_recipient *)
      Http_mail_mock_server.fail_next mock ~status:422
        ~body_json:
          (`Assoc [ ("message", `String "Invalid recipient address for token") ]);
      (match mail.send sample_message with
      | Error (`Invalid_recipient msg) ->
          Alcotest.(check bool) "422 detail" true (contains_sub ~sub:"422" msg)
      | _ -> Alcotest.fail "Expected Invalid_recipient for Resend 422");
      (* 401 / 429 / 500 map to Transport_failed with token redacted *)
      List.iter
        (fun status ->
          Http_mail_mock_server.fail_next mock ~status
            ~body_json:
              (`Assoc
                 [
                   ( "message",
                     `String ("Upstream error echoing " ^ resend_tok_raw) );
                 ]);
          match mail.send sample_message with
          | Error (`Transport_failed msg) ->
              Alcotest.(check bool)
                (Printf.sprintf "status %d in error" status)
                true
                (contains_sub ~sub:(string_of_int status) msg);
              Alcotest.(check bool)
                (Printf.sprintf "token redacted on %d" status)
                false
                (contains_sub ~sub:resend_tok_raw msg)
          | _ ->
              Alcotest.fail
                (Printf.sprintf "Expected Transport_failed for HTTP %d" status))
        [ 401; 429; 500 ]);

  (* 2. Postmark *)
  let pm_tok_raw = "pm-server-token-secret-456" in
  let pm_tok = secret_exn pm_tok_raw in
  Http_mail_mock_server.with_server ~sw ~net
    ~expected_provider:Http_mail_driver.Postmark ~expected_token:pm_tok_raw
    (fun mock ->
      let cfg =
        Result.get_ok
          (Http_mail_driver.Config.make ~provider:Http_mail_driver.Postmark
             ~api_token:pm_tok
             ~endpoint:(Http_mail_mock_server.endpoint_uri mock)
             ~message_stream:"transactional" ())
      in
      let drv = Http_mail_driver.make ~config:cfg ~net ~clock () in
      let mail = Http_mail_driver.to_mail drv in
      let receipt = Result.get_ok (mail.send sample_message) in
      Alcotest.(check string)
        "Postmark receipt driver" "postmark" receipt.driver;
      Alcotest.(check string)
        "Postmark receipt message_id" "pm_mock_0001" receipt.message_id;
      let c = List.hd (Http_mail_mock_server.calls mock) in
      Alcotest.(check string) "Postmark path" "/email" c.path;
      let stream_val =
        Yojson.Safe.Util.(member "MessageStream" c.json_body |> to_string)
      in
      Alcotest.(check string)
        "Postmark MessageStream" "transactional" stream_val;
      let bcc_val = Yojson.Safe.Util.(member "Bcc" c.json_body |> to_string) in
      Alcotest.(check string) "Postmark Bcc" "audit-bcc@acme.test" bcc_val;
      (* Postmark 422 ErrorCode=300 maps to Invalid_recipient *)
      Http_mail_mock_server.fail_next mock ~status:422
        ~body_json:
          (`Assoc
             [ ("ErrorCode", `Int 300); ("Message", `String "Invalid email") ]);
      match mail.send sample_message with
      | Error (`Invalid_recipient _) -> ()
      | _ -> Alcotest.fail "Expected Invalid_recipient for Postmark 422");

  (* 3. Config.decode check *)
  let decoded =
    Result.get_ok
      (Http_mail_driver.Config.decode
         (Camavel.Config.Source.of_assoc
            [
              ("MAIL_HTTP_PROVIDER", "postmark");
              ("MAIL_HTTP_API_TOKEN", pm_tok_raw);
              ("MAIL_HTTP_MESSAGE_STREAM", "outbound");
            ]))
  in
  Alcotest.(check string)
    "decoded Postmark default endpoint" "https://api.postmarkapp.com/email"
    (Uri.to_string decoded.endpoint)

let () =
  Alcotest.run "camavel_driver_smtp"
    [
      ( "Mime_and_dot_stuffing",
        [
          Alcotest.test_case
            "RFC 5322/2046 multipart/alternative, <=76B lines, RFC 2047 UTF-8, \
             zero Bcc header"
            `Quick test_mime_builder_rfc5322_and_bcc_privacy;
          Alcotest.test_case
            "1,000 QCheck2 adversarial RFC 5321 dot-stuffing roundtrips" `Quick
            test_qcheck_dot_stuffing_1000;
        ] );
      ( "Smtp_starttls_and_implicit",
        [
          Loopback_case.test_case
            "Starttls_required (587) and Implicit_tls (465) delivery, Bcc \
             envelope, Config decode/pp"
            `Quick test_smtp_starttls_and_implicit_tls;
        ] );
      ( "Smtp_security_and_errors",
        [
          Loopback_case.test_case
            "Missing STARTTLS, CVE-2011-0411 injection, cleartext auth guard, \
             CRLF guard, 535/550/421 mapping"
            `Quick test_smtp_security_and_error_guards;
          Loopback_case.test_case "every resolved relay address is tried" `Quick
            test_smtp_tries_every_address;
          Alcotest.test_case "an unresponsive address is left in time" `Quick
            test_smtp_leaves_unresponsive_address;
        ] );
      ( "Http_transactional_mail",
        [
          Loopback_case.test_case
            "Resend and Postmark delivery, 422 vs 401/429/500 mapping, token \
             redaction, Config decode"
            `Quick test_http_mail_resend_and_postmark;
        ] );
    ]
