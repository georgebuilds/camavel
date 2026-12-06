(* MIT License. In-memory Alcotest assertions over Camavel.Mail.Fake deliveries. *)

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

let norm_email s = String.lowercase_ascii (String.trim s)

let msg_has_recipient_email ?(include_cc_bcc = false) email
    (msg : Camavel.Mail.message) =
  let target = norm_email email in
  let rcpts = if include_cc_bcc then msg.to_ @ msg.cc @ msg.bcc else msg.to_ in
  List.exists
    (fun (a : Camavel.Mail.address) -> norm_email a.email = target)
    rcpts

let find_header_ci headers key =
  let k_low = String.lowercase_ascii key in
  List.find_map
    (fun (k, v) -> if String.lowercase_ascii k = k_low then Some v else None)
    headers

let sent_messages handle = Camavel.Mail.Fake.sent handle |> List.map snd

let assert_nothing_sent handle =
  let msgs = sent_messages handle in
  Alcotest.(check int) "expected zero sent emails" 0 (List.length msgs)

let assert_sent_count expected handle =
  let msgs = sent_messages handle in
  Alcotest.(check int)
    (Printf.sprintf "expected %d sent email(s)" expected)
    expected (List.length msgs)

let assert_sent_to ?(include_cc_bcc = false) ?subject_contains ~email handle =
  let msgs = sent_messages handle in
  let matches =
    List.filter
      (fun (m : Camavel.Mail.message) ->
        msg_has_recipient_email ~include_cc_bcc email m
        &&
        match subject_contains with
        | None -> true
        | Some sub -> contains_sub ~needle:sub m.subject)
      msgs
  in
  match List.rev matches with
  | latest :: _ -> latest
  | [] ->
      let summary =
        msgs
        |> List.map (fun (m : Camavel.Mail.message) ->
            let rcpts =
              String.concat ", "
                (List.map (fun (a : Camavel.Mail.address) -> a.email) m.to_)
            in
            let cc_s =
              match m.cc with
              | [] -> ""
              | xs ->
                  Printf.sprintf " cc=[%s]"
                    (String.concat ", "
                       (List.map (fun (a : Camavel.Mail.address) -> a.email) xs))
            in
            let bcc_s =
              match m.bcc with
              | [] -> ""
              | xs ->
                  Printf.sprintf " bcc=[%s]"
                    (String.concat ", "
                       (List.map (fun (a : Camavel.Mail.address) -> a.email) xs))
            in
            Printf.sprintf "to=[%s]%s%s subject=%S" rcpts cc_s bcc_s m.subject)
        |> String.concat "; "
      in
      Alcotest.fail
        (Printf.sprintf
           "Expected email sent to %S%s, but found none among %d sent \
            message(s): [%s]"
           email
           (match subject_contains with
           | Some s -> Printf.sprintf " with subject containing %S" s
           | None -> "")
           (List.length msgs) summary)

let assert_not_sent_to ~email handle =
  let msgs = sent_messages handle in
  let hits =
    List.filter (msg_has_recipient_email ~include_cc_bcc:true email) msgs
  in
  if hits <> [] then
    Alcotest.fail
      (Printf.sprintf "Expected no emails sent to %S, but found %d" email
         (List.length hits))

let assert_mailable_sent ?(include_cc_bcc = false)
    (mailable : 'a Camavel.Mail.Mailable.t) ?to_email handle =
  let msgs = sent_messages handle in
  let matches =
    List.filter
      (fun (m : Camavel.Mail.message) ->
        match find_header_ci m.headers "X-Camavel-Mailable" with
        | Some name when String.equal name mailable.name -> (
            match to_email with
            | None -> true
            | Some email -> msg_has_recipient_email ~include_cc_bcc email m)
        | _ -> false)
      msgs
  in
  if matches <> [] then matches
  else
    let seen =
      msgs
      |> List.map (fun (m : Camavel.Mail.message) ->
          let name =
            Option.value ~default:"<none>"
              (find_header_ci m.headers "X-Camavel-Mailable")
          in
          let rcpts =
            String.concat ", "
              (List.map (fun (a : Camavel.Mail.address) -> a.email) m.to_)
          in
          Printf.sprintf "%s->[%s]" name rcpts)
      |> String.concat ", "
    in
    Alcotest.fail
      (Printf.sprintf
         "Expected mailable %S%s to have been sent, but found none (sent: [%s])"
         mailable.name
         (match to_email with
         | Some e -> Printf.sprintf " to %S" e
         | None -> "")
         seen)

let assert_both_bodies_present (msg : Camavel.Mail.message) =
  (match msg.html_body with
  | None -> Alcotest.fail "Expected html_body = Some _, got None"
  | Some html ->
      Alcotest.(check bool)
        "html_body is non-empty" true
        (String.trim html <> "");
      Alcotest.(check bool)
        "html_body starts with <!DOCTYPE html>" true
        (String.starts_with ~prefix:"<!DOCTYPE html>" html));
  Alcotest.(check bool)
    "text_body is non-empty" true
    (String.trim msg.text_body <> "");
  Alcotest.(check bool)
    "subject has no CR/LF" false
    (Camavel.Mail.Header.contains_forbidden_ctl ~allow_htab:false msg.subject);
  List.iter
    (fun (k, v) ->
      Alcotest.(check bool)
        (Printf.sprintf "header %S name has no control chars" k)
        false
        (Camavel.Mail.Header.contains_forbidden_ctl ~allow_htab:false k);
      Alcotest.(check bool)
        (Printf.sprintf "header %S value has no control chars" k)
        false
        (Camavel.Mail.Header.contains_forbidden_ctl ~allow_htab:false v))
    msg.headers

let extract_action_links (msg : Camavel.Mail.message) =
  Camavel.Mail.Capture_driver.extract_links ~html_body:msg.html_body
    ~text_body:msg.text_body

let find_link_matching ~substring (msg : Camavel.Mail.message) =
  let links = extract_action_links msg in
  match
    List.find_opt
      (fun (l : Camavel.Mail.Capture_driver.extracted_link) ->
        contains_sub ~needle:substring l.url)
      links
  with
  | Some l -> l.url
  | None ->
      let found =
        links
        |> List.map (fun (l : Camavel.Mail.Capture_driver.extracted_link) ->
            l.url)
        |> String.concat ", "
      in
      Alcotest.fail
        (Printf.sprintf
           "Expected an extracted action link containing %S, found [%s]"
           substring found)
