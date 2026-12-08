(* MIT License. Coverage for Camavel_test.Mail_assertions helpers. *)

module Mail = Camavel.Mail
module Assertions = Camavel_test.Mail_assertions
module Contract = Camavel_shared.Contract

type payload = { code : string }

let payload_contract : payload Contract.t =
  Contract.object_ ~name:"MailAssertionsPayload"
    (Contract.Obj.make (fun code -> { code })
    |> Contract.Obj.field "code" Contract.string (fun p -> p.code))

let mailable : payload Mail.Mailable.t =
  Mail.Mailable.make ~name:"test.assertions" ~contract:payload_contract
    ~envelope:(fun p ->
      match Mail.Address.make "ada@example.test" with
      | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
      | Ok to_addr ->
          Mail.Envelope.make ~to_:[ to_addr ] ~subject:("Code " ^ p.code) ())
    ~render_html:(fun _ _ -> Camavel_html.(html [] [ body [] [] ]))
    ~render_text:(fun _ _ -> "code")
    ()

let message : Mail.message =
  {
    from_ = { name = Some "Camavel"; email = "noreply@example.test" };
    to_ = [ { name = Some "Ada"; email = "Ada@Example.Test" } ];
    cc = [ { name = None; email = "cc@example.test" } ];
    bcc = [ { name = None; email = "bcc@example.test" } ];
    reply_to = None;
    subject = "Your verification code";
    html_body =
      Some
        "<!DOCTYPE html><html><body><a \
         href=\"https://example.test/verify?token=abc\">Verify</a></body></html>";
    text_body = "Verify https://example.test/verify?token=abc";
    headers = [ ("X-Camavel-Mailable", "test.assertions") ];
    idempotency_key = None;
  }

let test_mail_assertions () =
  Eio_main.run @@ fun stdenv ->
  let handle = Mail.Fake.make ~clock:stdenv#clock () in
  let service = Mail.Fake.service handle in
  Assertions.assert_nothing_sent handle;
  (match service.send message with
  | Ok _ -> ()
  | Error err -> Alcotest.fail ("fake send failed: " ^ Mail.error_to_string err));
  Assertions.assert_sent_count 1 handle;
  let latest = Assertions.assert_sent_to ~email:"ada@example.test" handle in
  Alcotest.(check string)
    "latest message subject" "Your verification code" latest.subject;
  ignore
    (Assertions.assert_sent_to ~subject_contains:"verification"
       ~email:"ada@example.test" handle);
  ignore
    (Assertions.assert_sent_to ~include_cc_bcc:true ~email:"cc@example.test"
       handle);
  ignore
    (Assertions.assert_sent_to ~include_cc_bcc:true ~email:"bcc@example.test"
       handle);
  Assertions.assert_not_sent_to ~email:"nobody@example.test" handle;
  let matched = Assertions.assert_mailable_sent mailable handle in
  Alcotest.(check int) "one mailable message" 1 (List.length matched);
  let matched_to =
    Assertions.assert_mailable_sent mailable ~to_email:"ada@example.test" handle
  in
  Alcotest.(check int)
    "one mailable message to recipient" 1 (List.length matched_to);
  Assertions.assert_both_bodies_present latest;
  let links = Assertions.extract_action_links latest in
  Alcotest.(check bool) "action link extracted" true (links <> []);
  let url = Assertions.find_link_matching ~substring:"/verify" latest in
  Alcotest.(check bool)
    "matching link returned" true
    (String.length url > 0
    &&
    let rec has sub s i =
      if i + String.length sub > String.length s then false
      else if String.sub s i (String.length sub) = sub then true
      else has sub s (i + 1)
    in
    has "/verify" url 0)

let () =
  Alcotest.run "camavel_test_mail_assertions"
    [
      ( "mail_assertions",
        [
          Alcotest.test_case "sent, recipient, mailable, body, and link checks"
            `Quick test_mail_assertions;
        ] );
    ]
