(* MIT License. Atomic local development mail capture driver (.eml + .json) and link extractor. *)

type link_source = Html_anchor of { label : string } | Plain_text
type extracted_link = { url : string; source : link_source }

type captured_entry = {
  id : string;
  message_id : string;
  captured_at : string;
  captured_at_s : float;
  mailable_name : string option;
  message : Mail_mailable.message;
  extracted_links : extracted_link list;
  eml_filename : string;
  eml_bytes : int;
}

let ensure_rng = Rng_init.ensure

let hex_of_bytes s =
  let hex = "0123456789abcdef" in
  let len = String.length s in
  let buf = Bytes.create (len * 2) in
  for i = 0 to len - 1 do
    let b = Char.code s.[i] in
    Bytes.set buf (2 * i) hex.[b lsr 4];
    Bytes.set buf ((2 * i) + 1) hex.[b land 0x0f]
  done;
  Bytes.unsafe_to_string buf

let is_digit = function '0' .. '9' -> true | _ -> false
let is_lower_hex = function '0' .. '9' | 'a' .. 'f' -> true | _ -> false

let is_valid_entry_id s =
  if String.length s <> 52 then false
  else if s.[8] <> 'T' || s.[18] <> 'Z' || s.[19] <> '-' then false
  else
    let ok = ref true in
    for i = 0 to 7 do
      if not (is_digit s.[i]) then ok := false
    done;
    for i = 9 to 17 do
      if not (is_digit s.[i]) then ok := false
    done;
    for i = 20 to 51 do
      if not (is_lower_hex s.[i]) then ok := false
    done;
    !ok

let ptime_of_float_safe ts =
  match Ptime.of_float_s ts with Some t -> t | None -> Ptime.epoch

let compact_utc_timestamp (t : Ptime.t) =
  let (y, m, d), ((hh, mm, ss), _) = Ptime.to_date_time ~tz_offset_s:0 t in
  let frac_s = Ptime.frac_s t in
  let ms =
    let f = Ptime.Span.to_float_s frac_s in
    max 0 (min 999 (int_of_float (floor (f *. 1000.0))))
  in
  Printf.sprintf "%04d%02d%02dT%02d%02d%02d%03dZ" y m d hh mm ss ms

let weekday_name = function
  | `Sun -> "Sun"
  | `Mon -> "Mon"
  | `Tue -> "Tue"
  | `Wed -> "Wed"
  | `Thu -> "Thu"
  | `Fri -> "Fri"
  | `Sat -> "Sat"

let month_name = function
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

let rfc5322_date (t : Ptime.t) =
  let wd = weekday_name (Ptime.weekday ~tz_offset_s:0 t) in
  let (y, m, d), ((hh, mm, ss), _) = Ptime.to_date_time ~tz_offset_s:0 t in
  Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d +0000" wd d (month_name m) y
    hh mm ss

let unescape_html_entities s =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len then ()
    else if s.[i] = '&' then
      let remaining = len - i in
      if remaining >= 5 && String.sub s i 5 = "&amp;" then (
        Buffer.add_char buf '&';
        loop (i + 5))
      else if remaining >= 4 && String.sub s i 4 = "&lt;" then (
        Buffer.add_char buf '<';
        loop (i + 4))
      else if remaining >= 4 && String.sub s i 4 = "&gt;" then (
        Buffer.add_char buf '>';
        loop (i + 4))
      else if remaining >= 6 && String.sub s i 6 = "&quot;" then (
        Buffer.add_char buf '"';
        loop (i + 6))
      else if remaining >= 5 && String.sub s i 5 = "&#39;" then (
        Buffer.add_char buf '\'';
        loop (i + 5))
      else if remaining >= 6 && String.sub s i 6 = "&#x27;" then (
        Buffer.add_char buf '\'';
        loop (i + 6))
      else if remaining >= 6 && String.sub s i 6 = "&#X27;" then (
        Buffer.add_char buf '\'';
        loop (i + 6))
      else (
        Buffer.add_char buf '&';
        loop (i + 1))
    else (
      Buffer.add_char buf s.[i];
      loop (i + 1))
  in
  loop 0;
  Buffer.contents buf

let collapse_whitespace s =
  let len = String.length s in
  let buf = Buffer.create len in
  let prev_ws = ref true in
  for i = 0 to len - 1 do
    match s.[i] with
    | ' ' | '\t' | '\r' | '\n' ->
        if not !prev_ws then (
          Buffer.add_char buf ' ';
          prev_ws := true)
    | c ->
        Buffer.add_char buf c;
        prev_ws := false
  done;
  String.trim (Buffer.contents buf)

let strip_html_tags s =
  let len = String.length s in
  let buf = Buffer.create len in
  let in_tag = ref false in
  for i = 0 to len - 1 do
    match s.[i] with
    | '<' -> in_tag := true
    | '>' -> in_tag := false
    | c -> if not !in_tag then Buffer.add_char buf c
  done;
  collapse_whitespace (unescape_html_entities (Buffer.contents buf))

let is_http_url u =
  let low = String.lowercase_ascii (String.trim u) in
  String.starts_with ~prefix:"http://" low
  || String.starts_with ~prefix:"https://" low

let is_ws = function ' ' | '\t' | '\r' | '\n' -> true | _ -> false

let find_ci_from ~haystack ~needle start =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then Some start
  else
    let needle_l = String.lowercase_ascii needle in
    let rec loop i =
      if i + nlen > hlen then None
      else
        let rec match_at j =
          if j >= nlen then true
          else if Char.lowercase_ascii haystack.[i + j] = needle_l.[j] then
            match_at (j + 1)
          else false
        in
        if match_at 0 then Some i else loop (i + 1)
    in
    loop start

let extract_href_from_tag_attrs attrs =
  let len = String.length attrs in
  let rec scan i =
    match find_ci_from ~haystack:attrs ~needle:"href" i with
    | None -> None
    | Some idx ->
        let before_ok = idx = 0 || is_ws attrs.[idx - 1] in
        let after = idx + 4 in
        if not before_ok then scan (idx + 1)
        else
          let j = ref after in
          while !j < len && is_ws attrs.[!j] do
            incr j
          done;
          if !j < len && attrs.[!j] = '=' then (
            incr j;
            while !j < len && is_ws attrs.[!j] do
              incr j
            done;
            if !j >= len then None
            else if attrs.[!j] = '"' || attrs.[!j] = '\'' then
              let quote = attrs.[!j] in
              let vstart = !j + 1 in
              match String.index_from_opt attrs vstart quote with
              | Some vend ->
                  Some
                    (unescape_html_entities
                       (String.sub attrs vstart (vend - vstart)))
              | None -> None
            else
              let vstart = !j in
              while !j < len && (not (is_ws attrs.[!j])) && attrs.[!j] <> '>' do
                incr j
              done;
              Some
                (unescape_html_entities (String.sub attrs vstart (!j - vstart))))
          else scan (idx + 1)
  in
  scan 0

let extract_html_anchor_links html =
  let len = String.length html in
  let rec loop acc i =
    if i >= len then List.rev acc
    else
      match find_ci_from ~haystack:html ~needle:"<a" i with
      | None -> List.rev acc
      | Some tag_start -> (
          let after_a = tag_start + 2 in
          if after_a >= len then List.rev acc
          else if not (is_ws html.[after_a] || html.[after_a] = '>') then
            loop acc (tag_start + 2)
          else
            match String.index_from_opt html after_a '>' with
            | None -> List.rev acc
            | Some tag_end -> (
                let attrs = String.sub html after_a (tag_end - after_a) in
                let close_opt =
                  find_ci_from ~haystack:html ~needle:"</a>" (tag_end + 1)
                in
                let label, next_i =
                  match close_opt with
                  | Some cpos ->
                      let inner =
                        String.sub html (tag_end + 1) (cpos - tag_end - 1)
                      in
                      (strip_html_tags inner, cpos + 4)
                  | None -> ("", tag_end + 1)
                in
                match extract_href_from_tag_attrs attrs with
                | Some raw_url ->
                    let url = String.trim raw_url in
                    if is_http_url url then
                      loop
                        ({ url; source = Html_anchor { label } } :: acc)
                        next_i
                    else loop acc next_i
                | None -> loop acc next_i))
  in
  loop [] 0

let is_plain_url_stop = function
  | ' ' | '\t' | '\r' | '\n' | '<' | '>' | '"' | '\'' -> true
  | _ -> false

let trim_trailing_url_punct s =
  let len = String.length s in
  let rec trim_end j =
    if j <= 0 then 0
    else
      match s.[j - 1] with
      | '.' | ',' | ';' | ':' | '!' | '?' | ')' | ']' | '}' -> trim_end (j - 1)
      | _ -> j
  in
  String.sub s 0 (trim_end len)

let extract_plain_text_links text =
  let len = String.length text in
  let rec loop acc i =
    if i >= len then List.rev acc
    else
      let next_http = find_ci_from ~haystack:text ~needle:"http://" i in
      let next_https = find_ci_from ~haystack:text ~needle:"https://" i in
      let next_pos =
        match (next_http, next_https) with
        | Some a, Some b -> Some (min a b)
        | Some a, None -> Some a
        | None, Some b -> Some b
        | None, None -> None
      in
      match next_pos with
      | None -> List.rev acc
      | Some start ->
          let j = ref start in
          while !j < len && not (is_plain_url_stop text.[!j]) do
            incr j
          done;
          let raw = String.sub text start (!j - start) in
          let url = trim_trailing_url_punct raw in
          let acc' =
            if is_http_url url && String.length url > 8 then
              { url; source = Plain_text } :: acc
            else acc
          in
          loop acc' !j
  in
  loop [] 0

let dedup_links links =
  let seen = Hashtbl.create 16 in
  List.filter
    (fun (l : extracted_link) ->
      if Hashtbl.mem seen l.url then false
      else (
        Hashtbl.add seen l.url ();
        true))
    links

let extract_links ~html_body ~text_body =
  let html_links =
    match html_body with Some h -> extract_html_anchor_links h | None -> []
  in
  let text_links = extract_plain_text_links text_body in
  dedup_links (html_links @ text_links)

let encode_quoted_printable input =
  let len = String.length input in
  let out = Buffer.create (len + (len / 8) + 16) in
  let col = ref 0 in
  let soft_break () =
    Buffer.add_string out "=\r\n";
    col := 0
  in
  let emit_hex c =
    if !col + 3 > 75 then soft_break ();
    Buffer.add_string out (Printf.sprintf "=%02X" (Char.code c));
    col := !col + 3
  in
  let emit_literal c =
    if !col + 1 > 75 then soft_break ();
    Buffer.add_char out c;
    col := !col + 1
  in
  let is_eol idx = idx >= len || input.[idx] = '\n' || input.[idx] = '\r' in
  let i = ref 0 in
  while !i < len do
    let c = input.[!i] in
    if c = '\r' then (
      if !i + 1 < len && input.[!i + 1] = '\n' then incr i;
      Buffer.add_string out "\r\n";
      col := 0;
      incr i)
    else if c = '\n' then (
      Buffer.add_string out "\r\n";
      col := 0;
      incr i)
    else if c = ' ' || c = '\t' then (
      if is_eol (!i + 1) then emit_hex c else emit_literal c;
      incr i)
    else
      let code = Char.code c in
      if (code >= 33 && code <= 60) || (code >= 62 && code <= 126) then
        emit_literal c
      else emit_hex c;
      incr i
  done;
  Buffer.contents out

let has_non_ascii s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else if Char.code s.[i] >= 0x80 then true
    else loop (i + 1)
  in
  loop 0

let encode_rfc2047_words s =
  let len = String.length s in
  let max_raw_chunk = 42 in
  let words = ref [] in
  let rec split pos =
    if pos >= len then ()
    else
      let rec advance i count =
        if i >= len then i
        else
          let d = String.get_utf_8_uchar s i in
          let step =
            if Uchar.utf_decode_is_valid d then Uchar.utf_decode_length d else 1
          in
          if count > 0 && count + step > max_raw_chunk then i
          else advance (i + step) (count + step)
      in
      let next = advance pos 0 in
      let chunk = String.sub s pos (next - pos) in
      let b64 = Base64.encode_string chunk in
      words := ("=?UTF-8?B?" ^ b64 ^ "?=") :: !words;
      split next
  in
  split 0;
  match List.rev !words with [] -> "" | ws -> String.concat "\r\n " ws

let fold_ascii_header_value ~name_len value =
  let max_first = max 16 (78 - name_len - 2) in
  let max_cont = 76 in
  let hard_max_first = max 32 (998 - name_len - 2) in
  let hard_max_cont = 996 in
  let vlen = String.length value in
  if name_len + 2 + vlen <= 998 && name_len + 2 + vlen <= 78 then value
  else if name_len + 2 + vlen <= 998 && not (String.contains value ' ') then
    value
  else
    let out = Buffer.create (vlen + 32) in
    let rec loop pos is_first =
      let rem = vlen - pos in
      if rem <= 0 then ()
      else
        let soft_limit = if is_first then max_first else max_cont in
        let hard_limit = if is_first then hard_max_first else hard_max_cont in
        if rem <= soft_limit then Buffer.add_substring out value pos rem
        else
          let find_ws_backward lo hi =
            let rec scan i =
              if i < lo then None
              else if value.[i] = ' ' || value.[i] = '\t' then Some i
              else scan (i - 1)
            in
            scan hi
          in
          let split_opt =
            match
              find_ws_backward (pos + 1) (min (vlen - 1) (pos + soft_limit))
            with
            | Some i -> Some i
            | None ->
                if rem <= hard_limit then None
                else
                  find_ws_backward (pos + 1) (min (vlen - 1) (pos + hard_limit))
          in
          match split_opt with
          | Some sp ->
              Buffer.add_substring out value pos (sp - pos);
              let rec skip_ws i =
                if i < vlen && (value.[i] = ' ' || value.[i] = '\t') then
                  skip_ws (i + 1)
                else i
              in
              let next = skip_ws sp in
              if next < vlen then (
                Buffer.add_string out "\r\n ";
                loop next false)
          | None ->
              if rem <= hard_limit then Buffer.add_substring out value pos rem
              else
                (* Unbreakable ASCII token longer than 998 octets: RFC 2047 encode
                   so every physical line stays strictly within 75 octets. *)
                let rest = String.sub value pos rem in
                if not is_first then Buffer.add_string out "\r\n ";
                Buffer.add_string out (encode_rfc2047_words rest)
    in
    loop 0 true;
    Buffer.contents out

let format_header_value ~name value =
  if has_non_ascii value then encode_rfc2047_words value
  else fold_ascii_header_value ~name_len:(String.length name) value

let format_addr_raw (a : Mail_mailable.address) =
  match a.name with
  | Some n when has_non_ascii n ->
      Printf.sprintf "%s <%s>" (encode_rfc2047_words n) a.email
  | _ -> (
      match Mail_address.of_raw a with
      | Ok valid -> Mail_address.format_rfc5322 valid
      | Error _ -> a.email)

let format_addr_list ~name addrs =
  let formatted = List.map format_addr_raw addrs in
  let buf = Buffer.create 128 in
  let cur_len = ref (String.length name + 2) in
  List.iteri
    (fun idx item ->
      let item_len = String.length item in
      if idx = 0 then (
        Buffer.add_string buf item;
        cur_len := !cur_len + item_len)
      else if !cur_len + 2 + item_len > 78 then (
        Buffer.add_string buf ",\r\n ";
        Buffer.add_string buf item;
        cur_len := 1 + item_len)
      else (
        Buffer.add_string buf ", ";
        Buffer.add_string buf item;
        cur_len := !cur_len + 2 + item_len))
    formatted;
  Buffer.contents buf

let format_eml ~entry_id ~message_id ~now (msg : Mail_mailable.message) =
  let buf = Buffer.create 1024 in
  let add_hdr_raw k v =
    Buffer.add_string buf k;
    Buffer.add_string buf ": ";
    Buffer.add_string buf v;
    Buffer.add_string buf "\r\n"
  in
  let add_hdr k v = add_hdr_raw k (format_header_value ~name:k v) in
  add_hdr_raw "Date" (rfc5322_date now);
  add_hdr_raw "Message-ID" ("<" ^ message_id ^ ">");
  add_hdr_raw "From" (format_addr_raw msg.from_);
  if msg.to_ <> [] then add_hdr_raw "To" (format_addr_list ~name:"To" msg.to_);
  if msg.cc <> [] then add_hdr_raw "Cc" (format_addr_list ~name:"Cc" msg.cc);
  (match msg.reply_to with
  | Some r -> add_hdr_raw "Reply-To" (format_addr_raw r)
  | None -> ());
  add_hdr "Subject" msg.subject;
  let seen_camavel = Hashtbl.create 4 in
  List.iter
    (fun (k, v) ->
      let kl = String.lowercase_ascii k in
      if kl = "x-camavel-capture-id" then ()
      else if kl = "x-camavel-mailable" || kl = "x-camavel-idempotency-key" then (
        if not (Hashtbl.mem seen_camavel kl) then (
          Hashtbl.add seen_camavel kl ();
          add_hdr k v))
      else add_hdr k v)
    msg.headers;
  add_hdr_raw "X-Camavel-Capture-Id" entry_id;
  add_hdr "MIME-Version" "1.0";
  (match msg.html_body with
  | Some html ->
      let suffix =
        if String.length entry_id >= 36 then String.sub entry_id 20 16
        else entry_id
      in
      let boundary = "camavel-alt-" ^ suffix in
      add_hdr "Content-Type"
        (Printf.sprintf "multipart/alternative; boundary=\"%s\"" boundary);
      Buffer.add_string buf "\r\n";
      Buffer.add_string buf ("--" ^ boundary ^ "\r\n");
      add_hdr "Content-Type" "text/plain; charset=UTF-8";
      add_hdr "Content-Transfer-Encoding" "quoted-printable";
      Buffer.add_string buf "\r\n";
      Buffer.add_string buf (encode_quoted_printable msg.text_body);
      Buffer.add_string buf "\r\n";
      Buffer.add_string buf ("--" ^ boundary ^ "\r\n");
      add_hdr "Content-Type" "text/html; charset=UTF-8";
      add_hdr "Content-Transfer-Encoding" "quoted-printable";
      Buffer.add_string buf "\r\n";
      Buffer.add_string buf (encode_quoted_printable html);
      Buffer.add_string buf "\r\n";
      Buffer.add_string buf ("--" ^ boundary ^ "--\r\n")
  | None ->
      add_hdr "Content-Type" "text/plain; charset=UTF-8";
      add_hdr "Content-Transfer-Encoding" "quoted-printable";
      Buffer.add_string buf "\r\n";
      Buffer.add_string buf (encode_quoted_printable msg.text_body);
      Buffer.add_string buf "\r\n");
  Buffer.contents buf

let address_to_yojson (a : Mail_mailable.address) =
  `Assoc
    [
      ("name", match a.name with Some n -> `String n | None -> `Null);
      ("email", `String a.email);
    ]

let address_of_yojson json =
  let open Yojson.Safe.Util in
  let name = member "name" json |> to_string_option in
  let email = member "email" json |> to_string in
  { Mail_mailable.name; email }

let link_to_yojson (l : extracted_link) =
  match l.source with
  | Html_anchor { label } ->
      `Assoc
        [
          ("url", `String l.url);
          ("source", `String "html_anchor");
          ("label", `String label);
        ]
  | Plain_text ->
      `Assoc [ ("url", `String l.url); ("source", `String "plain_text") ]

let link_of_yojson json =
  let open Yojson.Safe.Util in
  let url = member "url" json |> to_string in
  let source =
    match member "source" json |> to_string with
    | "html_anchor" ->
        let label =
          Option.value ~default:"" (member "label" json |> to_string_option)
        in
        Html_anchor { label }
    | _ -> Plain_text
  in
  { url; source }

let entry_to_yojson (e : captured_entry) =
  `Assoc
    [
      ("schemaVersion", `Int 1);
      ("id", `String e.id);
      ("messageId", `String e.message_id);
      ("driver", `String "capture");
      ("capturedAt", `String e.captured_at);
      ("capturedAtEpochSeconds", `Float e.captured_at_s);
      ( "mailable",
        match e.mailable_name with Some m -> `String m | None -> `Null );
      ( "idempotencyKey",
        match e.message.idempotency_key with
        | Some k -> `String k
        | None -> `Null );
      ("emlFilename", `String e.eml_filename);
      ("emlBytes", `Int e.eml_bytes);
      ("from", address_to_yojson e.message.from_);
      ("to", `List (List.map address_to_yojson e.message.to_));
      ("cc", `List (List.map address_to_yojson e.message.cc));
      ("bcc", `List (List.map address_to_yojson e.message.bcc));
      ( "replyTo",
        match e.message.reply_to with
        | Some r -> address_to_yojson r
        | None -> `Null );
      ("subject", `String e.message.subject);
      ( "headers",
        `List
          (List.map
             (fun (k, v) -> `List [ `String k; `String v ])
             e.message.headers) );
      ("extractedLinks", `List (List.map link_to_yojson e.extracted_links));
      ("textBody", `String e.message.text_body);
      ( "htmlBody",
        match e.message.html_body with Some h -> `String h | None -> `Null );
    ]

let entry_of_yojson json =
  try
    let open Yojson.Safe.Util in
    let id = member "id" json |> to_string in
    let message_id = member "messageId" json |> to_string in
    let captured_at = member "capturedAt" json |> to_string in
    let captured_at_s = member "capturedAtEpochSeconds" json |> to_number in
    let mailable_name = member "mailable" json |> to_string_option in
    let idempotency_key = member "idempotencyKey" json |> to_string_option in
    let eml_filename = member "emlFilename" json |> to_string in
    let eml_bytes = member "emlBytes" json |> to_int in
    let from_ = member "from" json |> address_of_yojson in
    let to_ = member "to" json |> to_list |> List.map address_of_yojson in
    let cc = member "cc" json |> to_list |> List.map address_of_yojson in
    let bcc = member "bcc" json |> to_list |> List.map address_of_yojson in
    let reply_to =
      match member "replyTo" json with
      | `Null -> None
      | r -> Some (address_of_yojson r)
    in
    let subject = member "subject" json |> to_string in
    let headers =
      match member "headers" json with
      | `List rows ->
          List.filter_map
            (function
              | `List [ `String k; `String v ] -> Some (k, v) | _ -> None)
            rows
      | `Assoc pairs ->
          List.filter_map
            (function k, `String v -> Some (k, v) | _ -> None)
            pairs
      | _ -> []
    in
    let extracted_links =
      member "extractedLinks" json |> to_list |> List.map link_of_yojson
    in
    let text_body = member "textBody" json |> to_string in
    let html_body = member "htmlBody" json |> to_string_option in
    let message : Mail_mailable.message =
      {
        from_;
        to_;
        cc;
        bcc;
        reply_to;
        subject;
        html_body;
        text_body;
        headers;
        idempotency_key;
      }
    in
    Ok
      {
        id;
        message_id;
        captured_at;
        captured_at_s;
        mailable_name;
        message;
        extracted_links;
        eml_filename;
        eml_bytes;
      }
  with exn -> Error (Printexc.to_string exn)

let find_header_ci headers key =
  let key_l = String.lowercase_ascii key in
  List.find_map
    (fun (k, v) -> if String.lowercase_ascii k = key_l then Some v else None)
    headers

let valid_json_ids_in_dir target_dir =
  if not (Eio.Path.is_directory target_dir) then []
  else
    Eio.Path.read_dir target_dir
    |> List.filter_map (fun fname ->
        if Filename.check_suffix fname ".json" then
          let stem = Filename.chop_suffix fname ".json" in
          if is_valid_entry_id stem then Some stem else None
        else None)

let unlink_if_exists p =
  try Eio.Path.unlink p with Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> ()

let prune_excess target_dir ~max_entries =
  let max_entries = max 1 max_entries in
  let ids = valid_json_ids_in_dir target_dir |> List.sort String.compare in
  let excess = List.length ids - max_entries in
  if excess > 0 then
    let rec drop n = function
      | [] -> ()
      | _ when n <= 0 -> ()
      | id :: rest ->
          unlink_if_exists Eio.Path.(target_dir / (id ^ ".json"));
          unlink_if_exists Eio.Path.(target_dir / (id ^ ".eml"));
          drop (n - 1) rest
    in
    drop excess ids

let make ~fs ~clock ?(max_entries = 200) ~dir () : Mail_mailable.t =
  let driver_name = "capture" in
  let send (msg : Mail_mailable.message) =
    match Mail_mailable.validate_message msg with
    | Error _ as err -> err
    | Ok () -> (
        try
          ensure_rng ();
          let target_dir = Eio.Path.(fs / dir) in
          let tmp_dir = Eio.Path.(target_dir / ".tmp") in
          Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 target_dir;
          Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 tmp_dir;
          let sent_at_s = Eio.Time.now clock in
          let now = ptime_of_float_safe sent_at_s in
          let rand_hex = hex_of_bytes (Mirage_crypto_rng.generate 16) in
          let entry_id = compact_utc_timestamp now ^ "-" ^ rand_hex in
          let message_id = rand_hex ^ "@camavel.local" in
          let captured_at = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 now in
          let eml_content = format_eml ~entry_id ~message_id ~now msg in
          let eml_filename = entry_id ^ ".eml" in
          let eml_bytes = String.length eml_content in
          let extracted_links =
            extract_links ~html_body:msg.html_body ~text_body:msg.text_body
          in
          let mailable_name = find_header_ci msg.headers "X-Camavel-Mailable" in
          let entry : captured_entry =
            {
              id = entry_id;
              message_id;
              captured_at;
              captured_at_s = sent_at_s;
              mailable_name;
              message = msg;
              extracted_links;
              eml_filename;
              eml_bytes;
            }
          in
          let json_content =
            Yojson.Safe.pretty_to_string (entry_to_yojson entry) ^ "\n"
          in
          let tmp_eml = Eio.Path.(tmp_dir / eml_filename) in
          let final_eml = Eio.Path.(target_dir / eml_filename) in
          let tmp_json = Eio.Path.(tmp_dir / (entry_id ^ ".json")) in
          let final_json = Eio.Path.(target_dir / (entry_id ^ ".json")) in
          Eio.Path.save ~create:(`Or_truncate 0o600) tmp_eml eml_content;
          Eio.Path.rename tmp_eml final_eml;
          Eio.Path.save ~create:(`Or_truncate 0o600) tmp_json json_content;
          Eio.Path.rename tmp_json final_json;
          prune_excess target_dir ~max_entries;
          Ok { Mail_mailable.message_id; driver = driver_name; sent_at_s }
        with
        | Eio.Cancel.Cancelled _ as exn -> raise exn
        | exn -> Error (`Transport_failed (Printexc.to_string exn)))
  in
  { Mail_mailable.driver_name; send }

let load_entry target_dir id =
  let path = Eio.Path.(target_dir / (id ^ ".json")) in
  if not (Eio.Path.is_file path) then Ok None
  else
    try
      let raw = Eio.Path.load path in
      let json = Yojson.Safe.from_string raw in
      match entry_of_yojson json with
      | Ok entry -> Ok (Some entry)
      | Error msg -> Error msg
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error (Printexc.to_string exn)

let list ~fs ~dir =
  try
    let target_dir = Eio.Path.(fs / dir) in
    if not (Eio.Path.is_directory target_dir) then Ok []
    else
      let ids =
        valid_json_ids_in_dir target_dir
        |> List.sort (fun a b -> String.compare b a)
      in
      let rec collect acc = function
        | [] -> Ok (List.rev acc)
        | id :: rest -> (
            Eio.Fiber.check ();
            match load_entry target_dir id with
            | Ok (Some e) -> collect (e :: acc) rest
            | Ok None -> collect acc rest
            | Error _ -> collect acc rest)
      in
      collect [] ids
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn -> Error (Printexc.to_string exn)

let get ~fs ~dir ~id =
  if not (is_valid_entry_id id) then Ok None
  else
    try
      let target_dir = Eio.Path.(fs / dir) in
      load_entry target_dir id
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error (Printexc.to_string exn)

let read_eml ~fs ~dir ~id =
  if not (is_valid_entry_id id) then Ok None
  else
    try
      let path = Eio.Path.(fs / dir / (id ^ ".eml")) in
      if not (Eio.Path.is_file path) then Ok None
      else Ok (Some (Eio.Path.load path))
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error (Printexc.to_string exn)

let clear ~fs ~dir =
  try
    let target_dir = Eio.Path.(fs / dir) in
    if not (Eio.Path.is_directory target_dir) then Ok 0
    else
      let seen = Hashtbl.create 32 in
      Eio.Path.read_dir target_dir
      |> List.iter (fun fname ->
          if Filename.check_suffix fname ".json" then (
            let stem = Filename.chop_suffix fname ".json" in
            if is_valid_entry_id stem then (
              unlink_if_exists Eio.Path.(target_dir / fname);
              Hashtbl.replace seen stem ()))
          else if Filename.check_suffix fname ".eml" then
            let stem = Filename.chop_suffix fname ".eml" in
            if is_valid_entry_id stem then (
              unlink_if_exists Eio.Path.(target_dir / fname);
              Hashtbl.replace seen stem ()));
      Ok (Hashtbl.length seen)
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn -> Error (Printexc.to_string exn)
