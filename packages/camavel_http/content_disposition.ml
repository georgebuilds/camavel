(* MIT License. Filename sanitization, RFC 6266/5987 Content-Disposition, and download security headers. *)

let max_filename_bytes = 200

let is_bidi_control cp =
  cp = 0x200E || cp = 0x200F
  || (cp >= 0x202A && cp <= 0x202E)
  || (cp >= 0x2066 && cp <= 0x2069)

let is_ascii_control cp = cp <= 0x1F || cp = 0x7F || (cp >= 0x80 && cp <= 0x9F)

let basename_unix_and_windows s =
  let len = String.length s in
  let rec find_last i =
    if i < 0 then 0
    else match s.[i] with '/' | '\\' -> i + 1 | _ -> find_last (i - 1)
  in
  let start = find_last (len - 1) in
  if start = 0 then s else String.sub s start (len - start)

let trim_dots_and_spaces s =
  let len = String.length s in
  let is_trim = function '.' | ' ' -> true | _ -> false in
  let i = ref 0 in
  while !i < len && is_trim s.[!i] do
    incr i
  done;
  let j = ref (len - 1) in
  while !j >= !i && is_trim s.[!j] do
    decr j
  done;
  if !i > !j then "" else String.sub s !i (!j - !i + 1)

let truncate_utf8_bytes ~max_bytes s =
  let len = String.length s in
  if len <= max_bytes then s
  else
    let rec loop i =
      if i >= len then i
      else
        let d = String.get_utf_8_uchar s i in
        let step =
          if Uchar.utf_decode_is_valid d then Uchar.utf_decode_length d else 1
        in
        if i + step > max_bytes then i else loop (i + step)
    in
    String.sub s 0 (loop 0)

let sanitize_filename raw =
  let base = basename_unix_and_windows raw in
  let len = String.length base in
  let buf = Buffer.create (min len max_filename_bytes) in
  let rec loop i =
    if i < len then
      let d = String.get_utf_8_uchar base i in
      if Uchar.utf_decode_is_valid d then (
        let cp = Uchar.to_int (Uchar.utf_decode_uchar d) in
        let step = Uchar.utf_decode_length d in
        if (not (is_ascii_control cp)) && not (is_bidi_control cp) then
          Buffer.add_substring buf base i step;
        loop (i + step))
      else (
        Buffer.add_char buf '_';
        loop (i + 1))
  in
  loop 0;
  let trimmed = trim_dots_and_spaces (Buffer.contents buf) in
  let bounded =
    trim_dots_and_spaces
      (truncate_utf8_bytes ~max_bytes:max_filename_bytes trimmed)
  in
  if String.length bounded = 0 then "attachment" else bounded

let ascii_fallback clean =
  let len = String.length clean in
  let buf = Buffer.create len in
  let rec loop i =
    if i < len then
      let d = String.get_utf_8_uchar clean i in
      if Uchar.utf_decode_is_valid d then (
        let cp = Uchar.to_int (Uchar.utf_decode_uchar d) in
        let step = Uchar.utf_decode_length d in
        if
          cp >= 0x20 && cp <= 0x7E
          && cp <> Char.code '"'
          && cp <> Char.code '\\'
          && cp <> Char.code ';'
          && cp <> Char.code '%'
        then Buffer.add_char buf (Char.chr cp)
        else Buffer.add_char buf '_';
        loop (i + step))
      else (
        Buffer.add_char buf '_';
        loop (i + 1))
  in
  loop 0;
  Buffer.contents buf

let is_rfc5987_attr_char = function
  | 'A' .. 'Z'
  | 'a' .. 'z'
  | '0' .. '9'
  | '!' | '#' | '$' | '&' | '+' | '-' | '.' | '^' | '_' | '`' | '|' | '~' ->
      true
  | _ -> false

let rfc5987_encode clean =
  let len = String.length clean in
  let buf = Buffer.create (len * 2) in
  for i = 0 to len - 1 do
    let c = clean.[i] in
    if is_rfc5987_attr_char c then Buffer.add_char buf c
    else Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c))
  done;
  Buffer.contents buf

let attachment_header_value ~filename =
  let clean = sanitize_filename filename in
  Printf.sprintf "attachment; filename=\"%s\"; filename*=UTF-8''%s"
    (ascii_fallback clean) (rfc5987_encode clean)

let is_mime_token_char = function
  | 'A' .. 'Z'
  | 'a' .. 'z'
  | '0' .. '9'
  | '!' | '#' | '$' | '&' | '^' | '_' | '.' | '+' | '-' ->
      true
  | _ -> false

let validate_mime_type raw =
  let trimmed = String.trim raw in
  match String.split_on_char '/' trimmed with
  | [ ty; sub ] when String.length ty > 0 && String.length sub > 0 ->
      let check_part p =
        let len = String.length p in
        let rec loop i =
          if i >= len then true
          else if is_mime_token_char p.[i] then loop (i + 1)
          else false
        in
        ((p.[0] >= 'a' && p.[0] <= 'z')
        || (p.[0] >= 'A' && p.[0] <= 'Z')
        || (p.[0] >= '0' && p.[0] <= '9'))
        && loop 1
      in
      if check_part ty && check_part sub then trimmed
      else
        invalid_arg
          (Printf.sprintf
             "Camavel_http.Content_disposition: invalid mime_type %S" raw)
  | _ ->
      invalid_arg
        (Printf.sprintf "Camavel_http.Content_disposition: invalid mime_type %S"
           raw)

let validate_sha256_hex raw =
  let len = String.length raw in
  if len <> 64 then
    invalid_arg
      "Camavel_http.Content_disposition: sha256_hex must be 64 hex characters";
  for i = 0 to len - 1 do
    match raw.[i] with
    | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> ()
    | _ ->
        invalid_arg
          "Camavel_http.Content_disposition: sha256_hex must be lowercase or \
           uppercase hex"
  done;
  raw

let download_headers ~filename ~mime_type ~byte_size ~sha256_hex =
  let valid_mime = validate_mime_type mime_type in
  let valid_sha = validate_sha256_hex sha256_hex in
  let content_type =
    if String.equal (String.lowercase_ascii valid_mime) "text/plain" then
      "text/plain; charset=utf-8"
    else valid_mime
  in
  Headers.of_list
    [
      ("Content-Type", content_type);
      ("Content-Length", Int64.to_string byte_size);
      ("Content-Disposition", attachment_header_value ~filename);
      ("X-Content-Type-Options", "nosniff");
      ("Cache-Control", "private, no-store");
      ("Content-Security-Policy", "sandbox");
      ("Cross-Origin-Resource-Policy", "same-origin");
      ("ETag", Printf.sprintf "\"sha256:%s\"" valid_sha);
    ]
