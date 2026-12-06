(* MIT License. CRLF-proof email header and subject validation. *)

let contains_forbidden_ctl ?(allow_htab = false) s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let code = Char.code s.[i] in
      if code = 0x7f then true
      else if code <= 0x1f then
        if allow_htab && code = 0x09 then loop (i + 1) else true
      else loop (i + 1)
  in
  loop 0

let trim_spaces s =
  let len = String.length s in
  let i = ref 0 in
  while !i < len && s.[!i] = ' ' do
    incr i
  done;
  let j = ref (len - 1) in
  while !j >= !i && s.[!j] = ' ' do
    decr j
  done;
  if !i > !j then "" else String.sub s !i (!j - !i + 1)

let validate_subject raw =
  if contains_forbidden_ctl ~allow_htab:false raw then
    Error
      (`Invalid_header
         ("Subject", "contains forbidden control character or newline"))
  else
    let trimmed = trim_spaces raw in
    let len = String.length trimmed in
    if len = 0 then
      Error (`Invalid_header ("Subject", "subject cannot be empty"))
    else if len > 998 then
      Error (`Invalid_header ("Subject", "subject exceeds 998 bytes"))
    else Ok trimmed

let is_ftext_char c =
  let code = Char.code c in
  code >= 33 && code <= 126 && code <> 58

let is_valid_header_name name =
  let len = String.length name in
  if len < 1 || len > 126 then false
  else
    let rec loop i =
      if i >= len then true
      else if is_ftext_char name.[i] then loop (i + 1)
      else false
    in
    loop 0

let reserved_headers =
  [
    "from";
    "to";
    "cc";
    "bcc";
    "reply-to";
    "subject";
    "date";
    "message-id";
    "mime-version";
    "content-type";
    "content-transfer-encoding";
    "return-path";
    "sender";
    "x-camavel-capture-id";
  ]

let validate_custom ~name ~value =
  if not (is_valid_header_name name) then
    Error
      (`Invalid_header
         ( name,
           "header name must be 1..126 RFC 5322 ftext characters without ':' \
            or control bytes" ))
  else if List.mem (String.lowercase_ascii name) reserved_headers then
    Error (`Invalid_header (name, "reserved envelope or MIME header"))
  else if contains_forbidden_ctl ~allow_htab:false value then
    Error
      (`Invalid_header
         (name, "header value contains forbidden control character or newline"))
  else
    let trimmed = trim_spaces value in
    if String.length name + 2 + String.length trimmed > 998 then
      Error
        (`Invalid_header
           (name, "header line exceeds 998 bytes including name and separator"))
    else Ok (name, trimmed)
