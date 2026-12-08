(* MIT License. Pure magic-signature MIME classifier and image-header dimension
   parser for streaming uploads. *)

type verified_mime = Pdf | Png | Jpeg | Webp | Text_plain
type dimensions = { width : int; height : int }

type rejection =
  | Empty_payload
  | Blocked_active_content of { detected : string }
  | Blocked_executable of { detected : string }
  | Binary_or_invalid_utf8
  | Disallowed_mime of { detected : string; allowed : string list }
  | Invalid_image_header of { detected : string; reason : string }
  | Image_dimensions_exceeded of {
      detected : string;
      width : int64;
      height : int64;
      max_width : int;
      max_height : int;
    }

let max_sniff_bytes = 512
let max_image_header_bytes = 65_536
let default_max_image_width = 8_192
let default_max_image_height = 8_192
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
  | Invalid_image_header { detected; reason } ->
      Format.fprintf fmt "invalid_image_header(%s; %s)" detected reason
  | Image_dimensions_exceeded { detected; width; height; max_width; max_height }
    ->
      Format.fprintf fmt "image_dimensions_exceeded(%s; %Ldx%Ld; max=%dx%d)"
        detected width height max_width max_height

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
  | Invalid_image_header { detected; reason } ->
      Printf.sprintf "The %s header is incomplete or invalid (%s)." detected
        reason
  | Image_dimensions_exceeded { detected; width; height; max_width; max_height }
    ->
      Printf.sprintf
        "The %s dimensions %Ldx%Ld exceed the maximum allowed %dx%d pixels."
        detected width height max_width max_height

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

let byte s i = Char.code s.[i]
let u16_be s i = (byte s i lsl 8) lor byte s (i + 1)
let u16_le s i = byte s i lor (byte s (i + 1) lsl 8)

let u24_le s i =
  Int64.logor
    (Int64.of_int (byte s i))
    (Int64.logor
       (Int64.shift_left (Int64.of_int (byte s (i + 1))) 8)
       (Int64.shift_left (Int64.of_int (byte s (i + 2))) 16))

let u32_be s i =
  Int64.logor
    (Int64.shift_left (Int64.of_int (byte s i)) 24)
    (Int64.logor
       (Int64.shift_left (Int64.of_int (byte s (i + 1))) 16)
       (Int64.logor
          (Int64.shift_left (Int64.of_int (byte s (i + 2))) 8)
          (Int64.of_int (byte s (i + 3)))))

let u32_le s i =
  Int64.logor
    (Int64.of_int (byte s i))
    (Int64.logor
       (Int64.shift_left (Int64.of_int (byte s (i + 1))) 8)
       (Int64.logor
          (Int64.shift_left (Int64.of_int (byte s (i + 2))) 16)
          (Int64.shift_left (Int64.of_int (byte s (i + 3))) 24)))

let invalid_image detected reason =
  Error (Invalid_image_header { detected; reason })

let checked_dimensions ~detected ~max_width ~max_height (width, height) =
  if Int64.compare width 1L < 0 || Int64.compare height 1L < 0 then
    invalid_image detected "width and height must both be positive"
  else if
    Int64.compare width (Int64.of_int max_width) > 0
    || Int64.compare height (Int64.of_int max_height) > 0
  then
    Error
      (Image_dimensions_exceeded
         { detected; width; height; max_width; max_height })
  else Ok { width = Int64.to_int width; height = Int64.to_int height }

let parse_png_dimensions s =
  let detected = "image/png" in
  let len = String.length s in
  if len < 24 then invalid_image detected "truncated IHDR"
  else if u32_be s 8 <> 13L then
    invalid_image detected "IHDR length must be 13 bytes"
  else Ok (u32_be s 16, u32_be s 20)

let parse_jpeg_dimensions s =
  let detected = "image/jpeg" in
  let len = String.length s in
  let rec scan pos =
    if pos >= len then invalid_image detected "missing SOF0, SOF1, or SOF2"
    else if s.[pos] <> '\xff' then
      invalid_image detected "expected a JPEG marker"
    else
      let rec skip_fill i =
        if i < len && s.[i] = '\xff' then skip_fill (i + 1) else i
      in
      let marker_pos = skip_fill pos in
      if marker_pos >= len then invalid_image detected "truncated JPEG marker"
      else
        let marker = byte s marker_pos in
        let segment = marker_pos + 1 in
        match marker with
        | 0xD8 | 0x01 | 0xD0 | 0xD1 | 0xD2 | 0xD3 | 0xD4 | 0xD5 | 0xD6 | 0xD7 ->
            scan segment
        | 0xD9 | 0xDA ->
            invalid_image detected "scan started before a supported SOF"
        | 0xC0 | 0xC1 | 0xC2 ->
            if segment + 2 > len then
              invalid_image detected "truncated SOF segment length"
            else
              let segment_len = u16_be s segment in
              if segment_len < 7 then
                invalid_image detected "SOF segment is shorter than 7 bytes"
              else if segment + segment_len > len then
                invalid_image detected "truncated SOF segment"
              else
                let height = u16_be s (segment + 3) in
                let width = u16_be s (segment + 5) in
                Ok (Int64.of_int width, Int64.of_int height)
        | 0x00 ->
            invalid_image detected "unexpected stuffed byte outside scan data"
        | _ ->
            if segment + 2 > len then
              invalid_image detected "truncated segment length"
            else
              let segment_len = u16_be s segment in
              if segment_len < 2 then
                invalid_image detected "segment length is smaller than 2"
              else if segment + segment_len > len then
                invalid_image detected "truncated segment before SOF"
              else scan (segment + segment_len)
  in
  if len < 2 || not (String.starts_with ~prefix:"\xff\xd8" s) then
    invalid_image detected "missing SOI signature"
  else scan 2

let parse_webp_lossy s ~data ~chunk_size =
  let detected = "image/webp" in
  let len = String.length s in
  if chunk_size < 10 || data + 10 > len then
    invalid_image detected "truncated VP8 frame header"
  else if
    byte s data land 1 <> 0 || not (String.sub s (data + 3) 3 = "\x9d\x01\x2a")
  then invalid_image detected "VP8 key-frame start code is missing"
  else
    let width = u16_le s (data + 6) land 0x3fff in
    let height = u16_le s (data + 8) land 0x3fff in
    Ok (Int64.of_int width, Int64.of_int height)

let parse_webp_lossless s ~data ~chunk_size =
  let detected = "image/webp" in
  let len = String.length s in
  if chunk_size < 5 || data + 5 > len then
    invalid_image detected "truncated VP8L header"
  else if byte s data <> 0x2f then
    invalid_image detected "VP8L signature is missing"
  else
    let bits = u32_le s (data + 1) in
    let width = Int64.add (Int64.logand bits 0x3fffL) 1L in
    let height =
      Int64.add (Int64.logand (Int64.shift_right_logical bits 14) 0x3fffL) 1L
    in
    Ok (width, height)

let parse_webp_extended s ~data ~chunk_size =
  let detected = "image/webp" in
  let len = String.length s in
  if chunk_size < 10 || data + 10 > len then
    invalid_image detected "truncated VP8X canvas"
  else
    let width = Int64.add (u24_le s (data + 4)) 1L in
    let height = Int64.add (u24_le s (data + 7)) 1L in
    Ok (width, height)

let parse_webp_dimensions s =
  let detected = "image/webp" in
  let len = String.length s in
  let rec scan pos =
    if pos + 8 > len then
      invalid_image detected "missing VP8, VP8L, or VP8X chunk"
    else
      let chunk_size64 = u32_le s (pos + 4) in
      if chunk_size64 > Int64.of_int max_int then
        invalid_image detected "chunk is too large"
      else
        let chunk_size = Int64.to_int chunk_size64 in
        let data = pos + 8 in
        match String.sub s pos 4 with
        | "VP8 " -> parse_webp_lossy s ~data ~chunk_size
        | "VP8L" -> parse_webp_lossless s ~data ~chunk_size
        | "VP8X" -> parse_webp_extended s ~data ~chunk_size
        | _ ->
            if chunk_size > len - data then
              invalid_image detected "truncated chunk before image dimensions"
            else scan (data + chunk_size + (chunk_size land 1))
  in
  if len < 12 then invalid_image detected "truncated RIFF header" else scan 12

let image_dimensions ?(max_width = default_max_image_width)
    ?(max_height = default_max_image_height) raw =
  if max_width < 1 || max_height < 1 then
    invalid_arg
      "Mime_sniff.image_dimensions: maximum dimensions must be positive";
  let parsed =
    if String.starts_with ~prefix:"\x89PNG\r\n\x1a\n" raw then
      if String.length raw >= 16 && String.sub raw 12 4 = "IHDR" then
        parse_png_dimensions raw
      else invalid_image "image/png" "IHDR is missing"
    else if String.starts_with ~prefix:"\xff\xd8" raw then
      parse_jpeg_dimensions raw
    else if
      String.length raw >= 12
      && String.sub raw 0 4 = "RIFF"
      && String.sub raw 8 4 = "WEBP"
    then parse_webp_dimensions raw
    else
      invalid_image "application/octet-stream"
        "expected a PNG, JPEG, or WebP signature"
  in
  match parsed with
  | Error _ as err -> err
  | Ok dimensions ->
      checked_dimensions
        ~detected:
          (if String.starts_with ~prefix:"\x89PNG\r\n\x1a\n" raw then
             "image/png"
           else if String.starts_with ~prefix:"\xff\xd8" raw then "image/jpeg"
           else "image/webp")
        ~max_width ~max_height dimensions
