(* MIT License. Pure 512-byte magic-signature MIME classifier for streaming uploads. *)

type verified_mime = Pdf | Png | Jpeg | Webp | Text_plain

type rejection =
  | Empty_payload
  | Blocked_active_content of { detected : string }
  | Blocked_executable of { detected : string }
  | Binary_or_invalid_utf8
  | Disallowed_mime of { detected : string; allowed : string list }

let max_sniff_bytes = 512
let default_allowlist = [ Pdf; Png; Jpeg; Webp; Text_plain ]

let to_mime_string = function
  | Pdf -> "application/pdf"
  | Png -> "image/png"
  | Jpeg -> "image/jpeg"
  | Webp -> "image/webp"
  | Text_plain -> "text/plain"

let of_mime_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "application/pdf" -> Some Pdf
  | "image/png" -> Some Png
  | "image/jpeg" -> Some Jpeg
  | "image/webp" -> Some Webp
  | "text/plain" -> Some Text_plain
  | _ -> None

let equal a b = a = b
let pp fmt m = Format.pp_print_string fmt (to_mime_string m)

let pp_rejection fmt = function
  | Empty_payload -> Format.pp_print_string fmt "empty_payload"
  | Blocked_active_content { detected } ->
      Format.fprintf fmt "blocked_active_content(%s)" detected
  | Blocked_executable { detected } ->
      Format.fprintf fmt "blocked_executable(%s)" detected
  | Binary_or_invalid_utf8 ->
      Format.pp_print_string fmt "binary_or_invalid_utf8"
  | Disallowed_mime { detected; allowed } ->
      Format.fprintf fmt "disallowed_mime(%s; allowed=%s)" detected
        (String.concat "," allowed)

let rejection_to_user_message = function
  | Empty_payload -> "Uploaded file is empty."
  | Blocked_active_content _ ->
      "Active HTML, XML, or SVG content is not permitted in file uploads."
  | Blocked_executable _ ->
      "Executable binaries and script files are not permitted in file uploads."
  | Binary_or_invalid_utf8 ->
      "Uploaded file type is not supported. Upload a PDF, PNG, JPEG, WebP, or \
       UTF-8 plain text file."
  | Disallowed_mime { detected; allowed } ->
      Printf.sprintf "File type %s is not allowed (accepted types: %s)."
        detected
        (String.concat ", " allowed)

let index_substring ~haystack ~needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then Some 0
  else if nlen > hlen then None
  else
    let rec loop i =
      if i + nlen > hlen then None
      else if String.sub haystack i nlen = needle then Some i
      else loop (i + 1)
    in
    loop 0

let contains_substring ~haystack ~needle =
  Option.is_some (index_substring ~haystack ~needle)

let check_allowlist allowlist mime =
  if List.exists (equal mime) allowlist then Ok mime
  else
    Error
      (Disallowed_mime
         {
           detected = to_mime_string mime;
           allowed = List.map to_mime_string allowlist;
         })

let detect_executable s =
  let len = String.length s in
  if len >= 4 && String.starts_with ~prefix:"\x7fELF" s then
    Some "application/x-elf"
  else if len >= 2 && s.[0] = 'M' && s.[1] = 'Z' then
    Some "application/x-dosexec"
  else if
    len >= 4
    && (String.starts_with ~prefix:"\xfe\xed\xfa\xce" s
       || String.starts_with ~prefix:"\xce\xfa\xed\xfe" s
       || String.starts_with ~prefix:"\xfe\xed\xfa\xcf" s
       || String.starts_with ~prefix:"\xcf\xfa\xed\xfe" s
       || String.starts_with ~prefix:"\xca\xfe\xba\xbe" s)
  then Some "application/x-mach-binary"
  else if len >= 4 && String.starts_with ~prefix:"\x00asm" s then
    Some "application/wasm"
  else
    let after_bom =
      if len >= 3 && String.starts_with ~prefix:"\xef\xbb\xbf" s then
        String.sub s 3 (len - 3)
      else s
    in
    if String.starts_with ~prefix:"#!" after_bom then Some "text/x-shellscript"
    else None

let find_pdf_stream_keyword_pos lower =
  let len = String.length lower in
  let seen_obj_or_dict = ref false in
  let rec scan_line pos =
    if pos >= len then None
    else
      let line_end =
        let rec find_eol i =
          if i >= len then len
          else if lower.[i] = '\n' || lower.[i] = '\r' then i
          else find_eol (i + 1)
        in
        find_eol pos
      in
      let line = String.sub lower pos (line_end - pos) in
      let trimmed = String.trim line in
      let next_pos =
        if
          line_end < len
          && lower.[line_end] = '\r'
          && line_end + 1 < len
          && lower.[line_end + 1] = '\n'
        then line_end + 2
        else if line_end < len then line_end + 1
        else len
      in
      if String.starts_with ~prefix:"%" trimmed then scan_line next_pos
      else if String.equal trimmed "stream" && !seen_obj_or_dict then Some pos
      else (
        if
          contains_substring ~haystack:line ~needle:">>"
          || contains_substring ~haystack:line ~needle:" obj"
        then seen_obj_or_dict := true;
        if !seen_obj_or_dict && String.ends_with ~suffix:">>stream" trimmed then
          Some pos
        else scan_line next_pos)
  in
  scan_line 0

let active_html_tags =
  [
    "<!doctype";
    "<html";
    "<head";
    "<body";
    "<script";
    "<iframe";
    "<object";
    "<embed";
    "<math";
    "<meta";
    "<base";
  ]

let detect_active_content s =
  let lower = String.lowercase_ascii s in
  let is_xml = contains_substring ~haystack:lower ~needle:"<?xml" in
  if contains_substring ~haystack:lower ~needle:"<svg" then Some "image/svg+xml"
  else if
    List.exists
      (fun tag -> contains_substring ~haystack:lower ~needle:tag)
      active_html_tags
  then if is_xml then Some "application/xhtml+xml" else Some "text/html"
  else if is_xml then Some "application/xml"
  else None

let detect_pdf_active_polyglot s =
  let lower = String.lowercase_ascii s in
  let header_region =
    match find_pdf_stream_keyword_pos lower with
    | Some pos -> String.sub lower 0 pos
    | None -> lower
  in
  detect_active_content header_region

let is_pdf_header s =
  let len = String.length s in
  len >= 8
  && (String.starts_with ~prefix:"%PDF-1." s
     || String.starts_with ~prefix:"%PDF-2." s)
  && s.[7] >= '0'
  && s.[7] <= '9'
  && (len = 8 || s.[8] = '\r' || s.[8] = '\n' || s.[8] = ' ' || s.[8] = '%')

let is_valid_utf8_trailing_prefix s pos =
  let rem = String.length s - pos in
  if rem < 1 || rem > 3 then false
  else
    let b0 = Char.code s.[pos] in
    let is_cont b = b >= 0x80 && b <= 0xBF in
    if b0 >= 0xC2 && b0 <= 0xDF then rem = 1
    else if b0 >= 0xE0 && b0 <= 0xEF then
      if rem = 1 then true
      else if rem = 2 then
        let b1 = Char.code s.[pos + 1] in
        if b0 = 0xE0 then b1 >= 0xA0 && b1 <= 0xBF
        else if b0 = 0xED then b1 >= 0x80 && b1 <= 0x9F
        else is_cont b1
      else false
    else if b0 >= 0xF0 && b0 <= 0xF4 then
      if rem = 1 then true
      else
        let b1 = Char.code s.[pos + 1] in
        let b1_ok =
          if b0 = 0xF0 then b1 >= 0x90 && b1 <= 0xBF
          else if b0 = 0xF4 then b1 >= 0x80 && b1 <= 0x8F
          else is_cont b1
        in
        if not b1_ok then false
        else if rem = 2 then true
        else is_cont (Char.code s.[pos + 2])
    else false

let is_clean_utf8_text ~allow_trailing_split s =
  let len = String.length s in
  let rec loop i =
    if i >= len then true
    else
      let d = String.get_utf_8_uchar s i in
      if Uchar.utf_decode_is_valid d then
        let cp = Uchar.to_int (Uchar.utf_decode_uchar d) in
        let step = Uchar.utf_decode_length d in
        if (cp < 0x20 && cp <> 0x09 && cp <> 0x0A && cp <> 0x0D) || cp = 0x7F
        then false
        else loop (i + step)
      else if allow_trailing_split && len - i <= 3 then
        is_valid_utf8_trailing_prefix s i
      else false
  in
  loop 0

let sniff ?(allowlist = default_allowlist) ~is_complete raw =
  let raw_len = String.length raw in
  if raw_len = 0 then Error Empty_payload
  else
    let truncated = raw_len > max_sniff_bytes in
    let s = if truncated then String.sub raw 0 max_sniff_bytes else raw in
    let len = String.length s in
    let effective_complete = is_complete && not truncated in
    match detect_executable s with
    | Some detected -> Error (Blocked_executable { detected })
    | None -> (
        if
          len >= 24
          && String.starts_with ~prefix:"\x89PNG\r\n\x1a\n" s
          && String.sub s 12 4 = "IHDR"
        then check_allowlist allowlist Png
        else if len >= 4 && String.starts_with ~prefix:"\xff\xd8\xff" s then
          check_allowlist allowlist Jpeg
        else if
          len >= 12 && String.sub s 0 4 = "RIFF" && String.sub s 8 4 = "WEBP"
        then check_allowlist allowlist Webp
        else if is_pdf_header s then
          match detect_pdf_active_polyglot s with
          | Some detected -> Error (Blocked_active_content { detected })
          | None -> check_allowlist allowlist Pdf
        else
          match detect_active_content s with
          | Some detected -> Error (Blocked_active_content { detected })
          | None ->
              let allow_trailing_split =
                (not effective_complete) && len = max_sniff_bytes
              in
              if is_clean_utf8_text ~allow_trailing_split s then
                check_allowlist allowlist Text_plain
              else Error Binary_or_invalid_utf8)
