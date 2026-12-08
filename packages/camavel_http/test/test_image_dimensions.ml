module Http = Camavel_http
module Sniff = Camavel_http.Mime_sniff
module Multipart = Camavel_http.Multipart

let set_u16_be buffer offset value =
  Bytes.set buffer offset (Char.chr ((value lsr 8) land 0xff));
  Bytes.set buffer (offset + 1) (Char.chr (value land 0xff))

let set_u16_le buffer offset value =
  Bytes.set buffer offset (Char.chr (value land 0xff));
  Bytes.set buffer (offset + 1) (Char.chr ((value lsr 8) land 0xff))

let set_u24_le buffer offset value =
  Bytes.set buffer offset (Char.chr (value land 0xff));
  Bytes.set buffer (offset + 1) (Char.chr ((value lsr 8) land 0xff));
  Bytes.set buffer (offset + 2) (Char.chr ((value lsr 16) land 0xff))

let set_u32_be buffer offset value =
  Bytes.set buffer offset
    (Char.chr
       (Int64.to_int (Int64.logand (Int64.shift_right_logical value 24) 0xffL)));
  Bytes.set buffer (offset + 1)
    (Char.chr
       (Int64.to_int (Int64.logand (Int64.shift_right_logical value 16) 0xffL)));
  Bytes.set buffer (offset + 2)
    (Char.chr
       (Int64.to_int (Int64.logand (Int64.shift_right_logical value 8) 0xffL)));
  Bytes.set buffer (offset + 3)
    (Char.chr (Int64.to_int (Int64.logand value 0xffL)))

let set_u32_le buffer offset value =
  Bytes.set buffer offset (Char.chr (Int64.to_int (Int64.logand value 0xffL)));
  Bytes.set buffer (offset + 1)
    (Char.chr
       (Int64.to_int (Int64.logand (Int64.shift_right_logical value 8) 0xffL)));
  Bytes.set buffer (offset + 2)
    (Char.chr
       (Int64.to_int (Int64.logand (Int64.shift_right_logical value 16) 0xffL)));
  Bytes.set buffer (offset + 3)
    (Char.chr
       (Int64.to_int (Int64.logand (Int64.shift_right_logical value 24) 0xffL)))

let png ~width ~height =
  let bytes = Bytes.make 33 '\x00' in
  Bytes.blit_string "\x89PNG\r\n\x1a\n" 0 bytes 0 8;
  set_u32_be bytes 8 13L;
  Bytes.blit_string "IHDR" 0 bytes 12 4;
  set_u32_be bytes 16 (Int64.of_int width);
  set_u32_be bytes 20 (Int64.of_int height);
  Bytes.set bytes 24 '\x08';
  Bytes.set bytes 25 '\x02';
  Bytes.unsafe_to_string bytes

let jpeg_segment marker payload =
  let segment = Bytes.create (String.length payload + 4) in
  Bytes.set segment 0 '\xff';
  Bytes.set segment 1 (Char.chr marker);
  set_u16_be segment 2 (String.length payload + 2);
  Bytes.blit_string payload 0 segment 4 (String.length payload);
  Bytes.unsafe_to_string segment

let jpeg ~sof ~width ~height ?(app_bytes = 0) () =
  let sof_payload = Bytes.make 9 '\x00' in
  Bytes.set sof_payload 0 '\x08';
  set_u16_be sof_payload 1 height;
  set_u16_be sof_payload 3 width;
  Bytes.set sof_payload 5 '\x01';
  Bytes.set sof_payload 6 '\x01';
  Bytes.set sof_payload 7 '\x11';
  Bytes.set sof_payload 8 '\x00';
  "\xff\xd8"
  ^ jpeg_segment 0xE0 (String.make app_bytes 'A')
  ^ jpeg_segment sof (Bytes.unsafe_to_string sof_payload)
  ^ "\xff\xd9"

let webp ~fourcc ~chunk_data =
  let chunk_padding = String.length chunk_data land 1 in
  let riff_size = 4 + 8 + String.length chunk_data + chunk_padding in
  let bytes = Bytes.make (8 + riff_size) '\x00' in
  Bytes.blit_string "RIFF" 0 bytes 0 4;
  set_u32_le bytes 4 (Int64.of_int riff_size);
  Bytes.blit_string "WEBP" 0 bytes 8 4;
  Bytes.blit_string fourcc 0 bytes 12 4;
  set_u32_le bytes 16 (Int64.of_int (String.length chunk_data));
  Bytes.blit_string chunk_data 0 bytes 20 (String.length chunk_data);
  Bytes.unsafe_to_string bytes

let webp_lossy ~width ~height =
  let data = Bytes.make 10 '\x00' in
  Bytes.blit_string "\x9d\x01\x2a" 0 data 3 3;
  set_u16_le data 6 width;
  set_u16_le data 8 height;
  webp ~fourcc:"VP8 " ~chunk_data:(Bytes.unsafe_to_string data)

let webp_lossless ~width ~height =
  let bits = (width - 1) lor ((height - 1) lsl 14) in
  let data = Bytes.make 5 '\x00' in
  Bytes.set data 0 '\x2f';
  set_u32_le data 1 (Int64.of_int bits);
  webp ~fourcc:"VP8L" ~chunk_data:(Bytes.unsafe_to_string data)

let webp_extended ~width ~height =
  let data = Bytes.make 10 '\x00' in
  set_u24_le data 4 (width - 1);
  set_u24_le data 7 (height - 1);
  webp ~fourcc:"VP8X" ~chunk_data:(Bytes.unsafe_to_string data)

let check_dimensions label ~width ~height ?max_width ?max_height payload =
  match Sniff.image_dimensions ?max_width ?max_height payload with
  | Ok actual ->
      Alcotest.(check int) (label ^ " width") width actual.width;
      Alcotest.(check int) (label ^ " height") height actual.height
  | Error rejection ->
      Alcotest.fail
        (Format.asprintf "%s: unexpected rejection %a" label Sniff.pp_rejection
           rejection)

let check_oversized label ~width ~height payload =
  match Sniff.image_dimensions ~max_width:64 ~max_height:32 payload with
  | Error
      (Sniff.Image_dimensions_exceeded
         { width = actual_width; height = actual_height; _ }) ->
      Alcotest.(check bool)
        (label ^ " width reported")
        true
        (Int64.equal actual_width (Int64.of_int width)
        || Int64.compare actual_width 64L > 0);
      Alcotest.(check bool)
        (label ^ " height reported")
        true
        (Int64.equal actual_height (Int64.of_int height)
        || Int64.compare actual_height 32L > 0)
  | Error rejection ->
      Alcotest.fail
        (Format.asprintf "%s: wrong rejection %a" label Sniff.pp_rejection
           rejection)
  | Ok dimensions ->
      Alcotest.failf "%s: expected dimension cap, got %dx%d" label
        dimensions.width dimensions.height

let test_png_dimensions () =
  check_dimensions "PNG IHDR" ~width:640 ~height:480
    (png ~width:640 ~height:480);
  check_dimensions "PNG custom cap accepts boundary" ~width:64 ~height:32
    ~max_width:64 ~max_height:32 (png ~width:64 ~height:32);
  check_oversized "PNG rejects oversized dimensions" ~width:65 ~height:480
    (png ~width:65 ~height:480);
  check_oversized "PNG rejects maximum 32-bit width before decode"
    ~width:0xFFFF_FFFF ~height:1
    (png ~width:0xFFFF_FFFF ~height:1);
  (match Sniff.image_dimensions (png ~width:0 ~height:10) with
  | Error (Sniff.Invalid_image_header { detected = "image/png"; _ }) -> ()
  | _ -> Alcotest.fail "PNG zero width must be rejected");
  match Sniff.image_dimensions "\x89PNG\r\n\x1a\n\x00\x00" with
  | Error (Sniff.Invalid_image_header _) -> ()
  | _ -> Alcotest.fail "truncated PNG IHDR must be rejected"

let test_jpeg_dimensions () =
  List.iter
    (fun sof ->
      check_dimensions
        (Printf.sprintf "JPEG SOF%d" (sof - 0xC0))
        ~width:320 ~height:200
        (jpeg ~sof ~width:320 ~height:200 ~app_bytes:75 ()))
    [ 0xC0; 0xC1; 0xC2 ];
  check_dimensions "JPEG SOF2 beyond sniff prefix" ~width:1920 ~height:1080
    (jpeg ~sof:0xC2 ~width:1920 ~height:1080 ~app_bytes:2_000 ());
  check_oversized "JPEG dimension cap" ~width:100 ~height:200
    (jpeg ~sof:0xC0 ~width:100 ~height:200 ());
  (match Sniff.image_dimensions (jpeg ~sof:0xC3 ~width:10 ~height:10 ()) with
  | Error (Sniff.Invalid_image_header _) -> ()
  | _ -> Alcotest.fail "unsupported JPEG SOF must be rejected");
  match Sniff.image_dimensions "\xff\xd8\xff\xe0\x00\x20short" with
  | Error (Sniff.Invalid_image_header _) -> ()
  | _ -> Alcotest.fail "truncated JPEG segment must be rejected"

let test_webp_dimensions () =
  check_dimensions "WebP VP8 lossy" ~width:640 ~height:480
    (webp_lossy ~width:640 ~height:480);
  check_dimensions "WebP VP8L lossless" ~width:321 ~height:123
    (webp_lossless ~width:321 ~height:123);
  check_dimensions "WebP VP8X extended canvas" ~width:1024 ~height:768
    (webp_extended ~width:1024 ~height:768);
  check_oversized "WebP VP8L dimension cap" ~width:100 ~height:20
    (webp_lossless ~width:100 ~height:20);
  check_oversized "WebP VP8X dimension cap" ~width:10 ~height:100
    (webp_extended ~width:10 ~height:100);
  let bad_signature = Bytes.of_string (webp_lossless ~width:10 ~height:10) in
  Bytes.set bad_signature 20 '\x00';
  match Sniff.image_dimensions (Bytes.unsafe_to_string bad_signature) with
  | Error (Sniff.Invalid_image_header _) -> ()
  | _ -> Alcotest.fail "bad VP8L signature must be rejected"

let test_non_image_and_limit_validation () =
  (match Sniff.image_dimensions "plain text" with
  | Error (Sniff.Invalid_image_header _) -> ()
  | _ -> Alcotest.fail "non-image input must be rejected");
  match Sniff.image_dimensions ~max_width:0 (png ~width:1 ~height:1) with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "non-positive maximum width must raise Invalid_argument"

let test_sniff_classification_and_invalid_headers () =
  let sniff ?(allowlist = Sniff.default_allowlist) ?(complete = true) raw =
    Sniff.sniff ~allowlist ~is_complete:complete raw
  in
  let expect_mime label expected raw =
    match sniff raw with
    | Ok mime ->
        Alcotest.(check string) label expected (Sniff.to_mime_string mime)
    | Error rejection ->
        Alcotest.fail
          (Format.asprintf "%s: unexpected sniff rejection %a" label
             Sniff.pp_rejection rejection)
  in
  expect_mime "PDF sniff" "application/pdf" "%PDF-1.7\n1 0 obj\n";
  expect_mime "PNG sniff" "image/png" (png ~width:2 ~height:2);
  expect_mime "JPEG sniff" "image/jpeg" (jpeg ~sof:0xC0 ~width:2 ~height:2 ());
  expect_mime "WebP sniff" "image/webp" (webp_lossy ~width:2 ~height:2);
  expect_mime "text sniff" "text/plain" "hello\nworld\t!";
  expect_mime "BOM text sniff" "text/plain" "\xef\xbb\xbfhello";

  let expect_blocked label raw =
    match sniff raw with
    | Error (Sniff.Blocked_active_content _ | Sniff.Blocked_executable _) -> ()
    | Error rejection ->
        Alcotest.fail
          (Format.asprintf "%s: wrong rejection %a" label Sniff.pp_rejection
             rejection)
    | Ok mime ->
        Alcotest.fail
          (Printf.sprintf "%s: unexpectedly accepted %s" label
             (Sniff.to_mime_string mime))
  in
  List.iter
    (fun raw -> expect_blocked "active content" raw)
    [
      "<!doctype html><html></html>";
      "<html><body>x</body></html>";
      "<script>alert(1)</script>";
      "<svg xmlns=\"http://www.w3.org/2000/svg\"></svg>";
      "<?xml version=\"1.0\"?>";
      "<iframe src=x></iframe>";
      "<object data=x></object>";
      "<embed src=x>";
      "%PDF-1.7\n<html><script>x</script></html>";
    ];
  List.iter
    (fun raw -> expect_blocked "executable" raw)
    [
      "\x7fELF\x02\x01\x01";
      "MZ\x90\x00";
      "\xfe\xed\xfa\xce";
      "\xcf\xfa\xed\xfe";
      "\xca\xfe\xba\xbe";
      "\x00asm\x01\x00\x00\x00";
      "#!/bin/sh\necho hi";
      "\xef\xbb\xbf#!/usr/bin/env python3";
    ];
  (match sniff "" with
  | Error Sniff.Empty_payload -> ()
  | _ -> Alcotest.fail "empty upload should be Empty_payload");
  (match sniff "a\x00b" with
  | Error Sniff.Binary_or_invalid_utf8 -> ()
  | _ -> Alcotest.fail "NUL text should be Binary_or_invalid_utf8");
  (match sniff "a\x01b" with
  | Error Sniff.Binary_or_invalid_utf8 -> ()
  | _ -> Alcotest.fail "control text should be Binary_or_invalid_utf8");
  (match sniff "\xff\xfe\xfd" with
  | Error Sniff.Binary_or_invalid_utf8 -> ()
  | _ -> Alcotest.fail "invalid UTF-8 should be Binary_or_invalid_utf8");
  (match sniff ~complete:false (String.make 512 '\xe2') with
  | Error Sniff.Binary_or_invalid_utf8 -> ()
  | _ -> Alcotest.fail "truncated UTF-8 split should be rejected");
  (match sniff ~allowlist:[ Sniff.Pdf ] (png ~width:2 ~height:2) with
  | Error
      (Sniff.Disallowed_mime
         { detected = "image/png"; allowed = [ "application/pdf" ] }) ->
      ()
  | _ -> Alcotest.fail "allowlist should reject PNG");

  List.iter
    (fun (label, raw) ->
      match Sniff.image_dimensions raw with
      | Error (Sniff.Invalid_image_header _) -> ()
      | _ -> Alcotest.fail (label ^ " should be Invalid_image_header"))
    [
      ( "PNG bad IHDR length",
        String.sub (png ~width:2 ~height:2) 0 12
        ^ "\x00\x00\x00\x0cIHDR" ^ String.make 12 '\x00' );
      ("PNG missing IHDR", String.make 32 '\x00');
      ("JPEG missing SOF", "\xff\xd8\xff\xe0\x00\x02\xff\xd9");
      ("JPEG truncated SOF", "\xff\xd8\xff\xc0\x00\x01\x00");
      ("JPEG bad segment length", "\xff\xd8\xff\xe0\x00\x01\x00\xff\xd9");
      ("VP8 truncated", webp ~fourcc:"VP8 " ~chunk_data:"\x00\x00");
      ( "VP8 bad keyframe",
        webp ~fourcc:"VP8 " ~chunk_data:(String.make 10 '\x00') );
      ("VP8L truncated", webp ~fourcc:"VP8L" ~chunk_data:"\x2f");
      ("VP8X truncated", webp ~fourcc:"VP8X" ~chunk_data:(String.make 5 '\x00'));
      ("RIFF truncated", "RIFF");
    ];
  (match Sniff.image_dimensions (png ~width:0 ~height:1) with
  | Error (Sniff.Invalid_image_header _) -> ()
  | _ -> Alcotest.fail "zero PNG width should be rejected");
  (match Sniff.image_dimensions ~max_width:0 (png ~width:1 ~height:1) with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.fail "max_width 0 should raise Invalid_argument");
  List.iter
    (fun (rejection, expected) ->
      Alcotest.(check bool)
        ("user message " ^ expected)
        true
        (String.length (Sniff.rejection_to_user_message rejection) > 0);
      Alcotest.(check bool)
        ("pp rejection " ^ expected)
        true
        (String.length (Format.asprintf "%a" Sniff.pp_rejection rejection) > 0))
    [
      (Sniff.Empty_payload, "empty");
      (Sniff.Binary_or_invalid_utf8, "binary");
      (Sniff.Blocked_active_content { detected = "text/html" }, "active");
      (Sniff.Blocked_executable { detected = "application/x-elf" }, "exec");
      ( Sniff.Disallowed_mime
          { detected = "image/png"; allowed = [ "application/pdf" ] },
        "disallowed" );
      ( Sniff.Invalid_image_header { detected = "image/png"; reason = "x" },
        "header" );
      ( Sniff.Image_dimensions_exceeded
          {
            detected = "image/png";
            width = 10L;
            height = 20L;
            max_width = 5;
            max_height = 5;
          },
        "dims" );
    ];
  Alcotest.(check (option string))
    "of_mime_string png" (Some "image/png")
    (Option.map Sniff.to_mime_string (Sniff.of_mime_string "IMAGE/PNG"));
  Alcotest.(check bool)
    "of_mime_string unknown" true
    (Sniff.of_mime_string "application/zip" = None)

let test_random_headers_never_raise () =
  let gen_tail =
    QCheck2.Gen.(
      let* len = int_range 0 512 in
      string_size ~gen:char (return len))
  in
  let check_prefix label prefix =
    QCheck2.Test.check_exn
      (QCheck2.Test.make ~count:250
         ~name:(label ^ " random headers return a result without raising")
         gen_tail (fun tail ->
           match Sniff.image_dimensions (prefix ^ tail) with
           | Ok _ | Error _ -> true))
  in
  check_prefix "PNG" "\x89PNG\r\n\x1a\n";
  check_prefix "JPEG" "\xff\xd8\xff";
  check_prefix "WebP" "RIFF\x00\x00\x00\x00WEBP"

let multipart_boundary = "----CamavelImageDimensionsBoundary"

let multipart_content_type =
  "multipart/form-data; boundary=" ^ multipart_boundary

let multipart_image payload =
  Printf.sprintf
    "--%s\r\n\
     Content-Disposition: form-data; name=\"file\"; filename=\"image.bin\"\r\n\
     Content-Type: application/octet-stream\r\n\
     \r\n\
     %s\r\n\
     --%s--\r\n"
    multipart_boundary payload multipart_boundary

let count_part_files path =
  if not (Sys.file_exists path) then 0
  else
    Sys.readdir path |> Array.to_list
    |> List.filter (Filename.check_suffix ".part")
    |> List.length

let test_multipart_dimension_enforcement () =
  Eio_main.run @@ fun stdenv ->
  let path_str =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_image_dimensions_%d" (Unix.getpid ()))
  in
  let root = Eio.Path.(stdenv#fs / path_str) in
  let temp_dir = Eio.Path.(root / "tmp") in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 temp_dir;
  Fun.protect
    ~finally:(fun () -> Eio.Path.rmtree ~missing_ok:true root)
    (fun () ->
      let parse ~limits payload =
        Eio.Switch.run @@ fun sw ->
        let request =
          Http.Request.make_test ~sw
            ~headers:[ ("Content-Type", multipart_content_type) ]
            ~body:(multipart_image payload) POST "/upload"
        in
        Multipart.parse_request ~limits ~temp_dir request
      in
      let valid_jpeg =
        jpeg ~sof:0xC2 ~width:640 ~height:480 ~app_bytes:2_000 ()
      in
      (match parse ~limits:Multipart.default_limits valid_jpeg with
      | Ok parsed ->
          Alcotest.(check int)
            "valid delayed SOF2 stages one file" 1 (List.length parsed.files);
          Multipart.cleanup_all parsed
      | Error error ->
          Alcotest.fail
            (Format.asprintf "valid delayed SOF2 rejected: %a"
               Multipart.pp_error error));
      let limits =
        {
          Multipart.default_limits with
          max_image_width = 64;
          max_image_height = 32;
        }
      in
      match parse ~limits (png ~width:65 ~height:480) with
      | Error
          (Multipart.Mime_rejected
             { rejection = Sniff.Image_dimensions_exceeded _; _ }) ->
          Alcotest.(check int)
            "oversized image leaves no staged files" 0
            (count_part_files (Filename.concat path_str "tmp"))
      | Error error ->
          Alcotest.fail
            (Format.asprintf "unexpected multipart error: %a" Multipart.pp_error
               error)
      | Ok parsed ->
          Multipart.cleanup_all parsed;
          Alcotest.fail "oversized multipart image was accepted")

let () =
  Alcotest.run "image_dimensions"
    [
      ( "png",
        [ Alcotest.test_case "PNG IHDR and caps" `Quick test_png_dimensions ] );
      ( "jpeg",
        [
          Alcotest.test_case "JPEG SOF0 through SOF2" `Quick
            test_jpeg_dimensions;
        ] );
      ( "webp",
        [ Alcotest.test_case "WebP VP8 VP8L VP8X" `Quick test_webp_dimensions ]
      );
      ( "errors",
        [
          Alcotest.test_case "non-images and invalid limits" `Quick
            test_non_image_and_limit_validation;
          Alcotest.test_case "random headers never raise" `Quick
            test_random_headers_never_raise;
          Alcotest.test_case "sniff classification and malformed headers" `Quick
            test_sniff_classification_and_invalid_headers;
        ] );
      ( "multipart",
        [
          Alcotest.test_case "dimension limits and cleanup" `Quick
            test_multipart_dimension_enforcement;
        ] );
    ]
