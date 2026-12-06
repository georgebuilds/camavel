(* MIT License. RFC 5322, RFC 2045/2046/2047 MIME builder with RFC 5321 dot-stuffing. *)

type rendered_mime = {
  message_id : string;
  envelope_from : string;
  envelope_recipients : string list;
  crlf_message : string;
  dot_stuffed_data_payload : string;
}

let canonicalize_crlf s =
  let len = String.length s in
  let buf = Buffer.create (len + (len / 16)) in
  let rec loop i =
    if i >= len then ()
    else
      match s.[i] with
      | '\r' ->
          Buffer.add_string buf "\r\n";
          if i + 1 < len && s.[i + 1] = '\n' then loop (i + 2) else loop (i + 1)
      | '\n' ->
          Buffer.add_string buf "\r\n";
          loop (i + 1)
      | c ->
          Buffer.add_char buf c;
          loop (i + 1)
  in
  loop 0;
  Buffer.contents buf

let split_crlf s =
  let len = String.length s in
  let rec loop start acc =
    if start > len then List.rev acc
    else
      let rec find i =
        if i + 1 < len && s.[i] = '\r' && s.[i + 1] = '\n' then Some i
        else if i >= len then None
        else find (i + 1)
      in
      match find start with
      | None -> List.rev (String.sub s start (len - start) :: acc)
      | Some idx ->
          let line = String.sub s start (idx - start) in
          loop (idx + 2) (line :: acc)
  in
  loop 0 []

let qp_hex c = Printf.sprintf "=%02X" (Char.code c)

let encode_qp_line line =
  let len = String.length line in
  let buf = Buffer.create (len + (len / 4)) in
  let col = ref 0 in
  let emit tok is_last =
    let tlen = String.length tok in
    let limit = if is_last then 76 else 75 in
    if !col + tlen > limit && !col > 0 then (
      Buffer.add_string buf "=\r\n";
      col := 0);
    Buffer.add_string buf tok;
    col := !col + tlen
  in
  for i = 0 to len - 1 do
    let c = line.[i] in
    let code = Char.code c in
    let is_last = i = len - 1 in
    let tok =
      if (c = ' ' || c = '\t') && not is_last then String.make 1 c
      else if code >= 33 && code <= 126 && c <> '=' then String.make 1 c
      else qp_hex c
    in
    (* If a literal space/tab would land right before a soft break, encode it *)
    if (c = ' ' || c = '\t') && (not is_last) && !col + 1 >= 75 then (
      if !col + 3 > 75 && !col > 0 then (
        Buffer.add_string buf "=\r\n";
        col := 0);
      Buffer.add_string buf (qp_hex c);
      col := !col + 3)
    else emit tok is_last
  done;
  Buffer.contents buf

let encode_quoted_printable raw =
  let crlf = canonicalize_crlf raw in
  let lines = split_crlf crlf in
  lines |> List.map encode_qp_line |> String.concat "\r\n"

let is_plain_ascii_word s =
  let len = String.length s in
  let rec loop i =
    if i >= len then true
    else
      let code = Char.code s.[i] in
      if code < 0x20 || code > 0x7e then false
      else if s.[i] = '=' && i + 1 < len && s.[i + 1] = '?' then false
      else loop (i + 1)
  in
  loop 0

let utf8_char_len first_byte =
  if first_byte land 0x80 = 0 then 1
  else if first_byte land 0xe0 = 0xc0 then 2
  else if first_byte land 0xf0 = 0xe0 then 3
  else if first_byte land 0xf8 = 0xf0 then 4
  else 1

let split_utf8_chunks ~max_bytes s =
  let len = String.length s in
  let rec loop i acc =
    if i >= len then List.rev acc
    else
      let rec advance j =
        if j >= len then j
        else
          let step = utf8_char_len (Char.code s.[j]) in
          let next = min len (j + step) in
          if next - i > max_bytes && j > i then j else advance next
      in
      let stop = advance i in
      loop stop (String.sub s i (stop - i) :: acc)
  in
  loop 0 []

let encode_rfc2047_phrase_or_subject s =
  if String.length s <= 72 && is_plain_ascii_word s then s
  else
    (* 39 raw bytes -> 52 base64 bytes -> 64 bytes with =?UTF-8?B?...?=,
       guaranteed <= 76 octets even with "Subject: " (9 bytes) prefix. *)
    let chunks = split_utf8_chunks ~max_bytes:39 s in
    let words =
      List.map
        (fun chunk -> "=?UTF-8?B?" ^ Base64.encode_string chunk ^ "?=")
        chunks
    in
    String.concat "\r\n " words

let ensure_trailing_crlf s =
  if String.ends_with ~suffix:"\r\n" s then s else s ^ "\r\n"

let dot_stuff raw =
  let crlf = ensure_trailing_crlf (canonicalize_crlf raw) in
  let len = String.length crlf in
  let buf = Buffer.create (len + 16) in
  let rec loop i at_line_start =
    if i >= len then ()
    else
      let c = crlf.[i] in
      if at_line_start && c = '.' then Buffer.add_char buf '.';
      Buffer.add_char buf c;
      if c = '\n' then loop (i + 1) true else loop (i + 1) false
  in
  loop 0 true;
  Buffer.contents buf

let dot_unstuff stuffed =
  let len = String.length stuffed in
  let buf = Buffer.create len in
  let rec loop i at_line_start =
    if i >= len then ()
    else
      let c = stuffed.[i] in
      if at_line_start && c = '.' && i + 1 < len && stuffed.[i + 1] = '.' then (
        Buffer.add_char buf '.';
        loop (i + 2) false)
      else (
        Buffer.add_char buf c;
        if c = '\n' then loop (i + 1) true else loop (i + 1) false)
  in
  loop 0 true;
  Buffer.contents buf

let random_hex_32 () =
  let key = Camavel.Storage.Key.generate () |> Camavel.Storage.Key.to_string in
  let digest = Digestif.SHA256.(digest_string key |> to_hex) in
  String.sub digest 0 32

let format_rfc5322_date now =
  let (year, month, day), ((hour, min, sec), _tz) = Ptime.to_date_time now in
  let weekday =
    match Ptime.weekday now with
    | `Sun -> "Sun"
    | `Mon -> "Mon"
    | `Tue -> "Tue"
    | `Wed -> "Wed"
    | `Thu -> "Thu"
    | `Fri -> "Fri"
    | `Sat -> "Sat"
  in
  let month_name =
    match month with
    | 1 -> "Jan"
    | 2 -> "Feb"
    | 3 -> "Mar"
    | 4 -> "Apr"
    | 5 -> "May"
    | 6 -> "Jun"
    | 7 -> "Jul"
    | 8 -> "Aug"
    | 9 -> "Sep"
    | 10 -> "Oct"
    | 11 -> "Nov"
    | 12 -> "Dec"
    | _ -> "Jan"
  in
  Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d +0000" weekday day month_name
    year hour min sec

let validate_envelope_addr (raw : Camavel.Mail.address) =
  match Camavel.Mail.Address.of_raw raw with
  | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
  | Ok addr ->
      let email = Camavel.Mail.Address.email addr in
      let has_bad =
        String.exists
          (fun c ->
            c = '<' || c = '>' || c = ' ' || c = '\t' || c = '\r' || c = '\n')
          email
      in
      if has_bad then Error (`Invalid_recipient email) else Ok addr

let validate_addr_list addrs =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | a :: rest -> (
        match validate_envelope_addr a with
        | Error _ as e -> e
        | Ok valid -> loop (valid :: acc) rest)
  in
  loop [] addrs

let format_header_address addr =
  match Camavel.Mail.Address.name addr with
  | None -> Camavel.Mail.Address.email addr
  | Some name ->
      let email = Camavel.Mail.Address.email addr in
      if
        is_plain_ascii_word name
        && String.length name + String.length email <= 62
      then Camavel.Mail.Address.format_rfc5322 addr
      else
        let encoded_name = encode_rfc2047_phrase_or_subject name in
        Printf.sprintf "%s\r\n <%s>" encoded_name email

let dedup_preserve xs =
  let rec loop seen acc = function
    | [] -> List.rev acc
    | x :: rest ->
        let key = String.lowercase_ascii x in
        if List.mem key seen then loop seen acc rest
        else loop (key :: seen) (x :: acc) rest
  in
  loop [] [] xs

let sender_domain_of email =
  match String.rindex_opt email '@' with
  | Some idx when idx + 1 < String.length email ->
      String.sub email (idx + 1) (String.length email - idx - 1)
  | _ -> "camavel.local"

let build ~now ?boundary ?message_id (msg : Camavel.Mail.message) =
  match Camavel.Mail.validate_message msg with
  | Error _ as err -> err
  | Ok () -> (
      match
        ( validate_envelope_addr msg.from_,
          validate_addr_list msg.to_,
          validate_addr_list msg.cc,
          validate_addr_list msg.bcc,
          match msg.reply_to with
          | None -> Ok None
          | Some r -> Result.map (fun a -> Some a) (validate_envelope_addr r) )
      with
      | Error e, _, _, _, _
      | _, Error e, _, _, _
      | _, _, Error e, _, _
      | _, _, _, Error e, _
      | _, _, _, _, Error e ->
          Error e
      | Ok from_a, Ok to_a, Ok cc_a, Ok bcc_a, Ok reply_to_a ->
          let envelope_from = Camavel.Mail.Address.email from_a in
          let envelope_recipients =
            dedup_preserve
              (List.map Camavel.Mail.Address.email (to_a @ cc_a @ bcc_a))
          in
          let msg_id =
            match message_id with
            | Some id when String.trim id <> "" -> String.trim id
            | _ ->
                Printf.sprintf "%s@%s" (random_hex_32 ())
                  (sender_domain_of envelope_from)
          in
          if Camavel.Mail.Header.contains_forbidden_ctl ~allow_htab:false msg_id
          then Error (`Invalid_header ("Message-ID", "invalid characters"))
          else
            let headers = ref [] in
            let add_header name value =
              headers := Printf.sprintf "%s: %s" name value :: !headers
            in
            add_header "Date" (format_rfc5322_date now);
            add_header "Message-ID" ("<" ^ msg_id ^ ">");
            add_header "From" (format_header_address from_a);
            add_header "To"
              (to_a |> List.map format_header_address |> String.concat ",\r\n ");
            if cc_a <> [] then
              add_header "Cc"
                (cc_a
                |> List.map format_header_address
                |> String.concat ",\r\n ");
            Option.iter
              (fun r -> add_header "Reply-To" (format_header_address r))
              reply_to_a;
            add_header "Subject" (encode_rfc2047_phrase_or_subject msg.subject);
            add_header "MIME-Version" "1.0";
            List.iter
              (fun (k, v) ->
                if not (String.equal (String.lowercase_ascii k) "bcc") then
                  add_header k v)
              msg.headers;
            let qp_text = encode_quoted_printable msg.text_body in
            let body_section =
              match msg.html_body with
              | None ->
                  add_header "Content-Type" "text/plain; charset=utf-8";
                  add_header "Content-Transfer-Encoding" "quoted-printable";
                  qp_text
              | Some html ->
                  let bnd =
                    match boundary with
                    | Some b when String.trim b <> "" -> String.trim b
                    | _ -> "=_camavel_" ^ String.sub (random_hex_32 ()) 0 20
                  in
                  add_header "Content-Type"
                    (Printf.sprintf "multipart/alternative;\r\n boundary=\"%s\""
                       bnd);
                  let qp_html = encode_quoted_printable html in
                  String.concat "\r\n"
                    [
                      "--" ^ bnd;
                      "Content-Type: text/plain; charset=utf-8";
                      "Content-Transfer-Encoding: quoted-printable";
                      "";
                      qp_text;
                      "--" ^ bnd;
                      "Content-Type: text/html; charset=utf-8";
                      "Content-Transfer-Encoding: quoted-printable";
                      "";
                      qp_html;
                      "--" ^ bnd ^ "--";
                    ]
            in
            let header_block = String.concat "\r\n" (List.rev !headers) in
            let crlf_message =
              ensure_trailing_crlf (header_block ^ "\r\n\r\n" ^ body_section)
            in
            let dot_stuffed_data_payload = dot_stuff crlf_message ^ ".\r\n" in
            Ok
              {
                message_id = msg_id;
                envelope_from;
                envelope_recipients;
                crlf_message;
                dot_stuffed_data_payload;
              })
