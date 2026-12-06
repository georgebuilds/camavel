(* MIT License. Unit and QCheck2 tests for Mime_sniff, Content_disposition, Storage.Key, Storage.Local, and Storage.Fake. *)

module Sniff = Camavel_http.Mime_sniff
module Cd = Camavel_http.Content_disposition
module Storage = Camavel.Storage

let png_fixture =
  "\x89PNG\r\n\
   \x1a\n\
   \x00\x00\x00\x0dIHDR\x00\x00\x00\x01\x00\x00\x00\x01\x08\x02\x00\x00\x00"

let jpeg_fixture =
  "\xff\xd8\xff\xe0\x00\x10JFIF\x00\x01\x01\x00\x00\x01\x00\x01\x00\x00"

let webp_fixture = "RIFF\x24\x00\x00\x00WEBPVP8 \x18\x00\x00\x00"
let pdf_17_fixture = "%PDF-1.7\n1 0 obj\n<< /Type /Catalog >>\nendobj\n%%EOF\n"

let pdf_20_fixture =
  "%PDF-2.0\n\
   1 0 obj\n\
   << /Length 2 >>\n\
   stream\n\
   <script>ok_inside_stream</script>\n\
   endstream\n\
   %%EOF\n"

let assert_sniff_ok ~label ~expected ~is_complete ?allowlist payload =
  match Sniff.sniff ?allowlist ~is_complete payload with
  | Ok actual ->
      Alcotest.(check string)
        label
        (Sniff.to_mime_string expected)
        (Sniff.to_mime_string actual)
  | Error rej ->
      Alcotest.fail
        (Format.asprintf "%s: expected %a, got rejection %a" label Sniff.pp
           expected Sniff.pp_rejection rej)

let assert_sniff_error ~label ~is_complete ?allowlist pred payload =
  match Sniff.sniff ?allowlist ~is_complete payload with
  | Ok m ->
      Alcotest.fail
        (Format.asprintf "%s: expected rejection, got %a" label Sniff.pp m)
  | Error rej ->
      if not (pred rej) then
        Alcotest.fail
          (Format.asprintf "%s: unexpected rejection %a" label
             Sniff.pp_rejection rej)

let test_mime_sniff_positive_and_adversarial () =
  (* Positive fixtures *)
  assert_sniff_ok ~label:"PDF 1.7" ~expected:Sniff.Pdf ~is_complete:true
    pdf_17_fixture;
  assert_sniff_ok ~label:"PDF 2.0 with stream body" ~expected:Sniff.Pdf
    ~is_complete:true pdf_20_fixture;
  assert_sniff_ok ~label:"PNG" ~expected:Sniff.Png ~is_complete:true png_fixture;
  assert_sniff_ok ~label:"JPEG" ~expected:Sniff.Jpeg ~is_complete:true
    jpeg_fixture;
  assert_sniff_ok ~label:"WebP" ~expected:Sniff.Webp ~is_complete:true
    webp_fixture;
  assert_sniff_ok ~label:"UTF-8 text" ~expected:Sniff.Text_plain
    ~is_complete:true
    "Hello Camavel!\tLine 2\r\n\
     R\xc3\xa9sum\xc3\xa9 \xe6\x97\xa5\xe6\x9c\xac\xe8\xaa\x9e\n";

  (* 512-byte chunk split across multibyte UTF-8 scalar *)
  let split_512 = String.make 511 'a' ^ "\xc3" in
  assert_sniff_ok ~label:"512-byte split UTF-8 streaming"
    ~expected:Sniff.Text_plain ~is_complete:false split_512;
  assert_sniff_error ~label:"512-byte truncated UTF-8 complete"
    ~is_complete:true
    (function Sniff.Binary_or_invalid_utf8 -> true | _ -> false)
    split_512;

  (* Empty payload *)
  assert_sniff_error ~label:"empty payload" ~is_complete:true
    (function Sniff.Empty_payload -> true | _ -> false)
    "";

  (* Disallowed MIME when allowlist narrowed *)
  assert_sniff_error ~label:"disallowed pdf when only png allowed"
    ~is_complete:true ~allowlist:[ Sniff.Png ]
    (function
      | Sniff.Disallowed_mime { detected = "application/pdf"; _ } -> true
      | _ -> false)
    pdf_17_fixture;

  (* Active content corpus *)
  List.iter
    (fun (label, payload) ->
      assert_sniff_error ~label ~is_complete:true
        (function Sniff.Blocked_active_content _ -> true | _ -> false)
        payload)
    [
      ("HTML doctype", "<!DOCTYPE html><html><body>hi</body></html>");
      ("HTML tag", "<html><head></head></html>");
      ("Inline script", "Hello <ScRiPt>alert(1)</script>");
      ("SVG root", "<svg xmlns=\"http://www.w3.org/2000/svg\"></svg>");
      ("XML + SVG", "<?xml version=\"1.0\"?><svg onload=\"alert(1)\"/>");
      ("XML document", "<?xml version=\"1.0\"?><root/>");
      ("XHTML", "<?xml version=\"1.0\"?><html><body>x</body></html>");
      ("Iframe", "<iframe src=\"https://evil.example\"></iframe>");
      ("Object tag", "<object data=\"x\"></object>");
      ("Embed tag", "<embed src=\"x\">");
      ("PDF+script polyglot", "%PDF-1.7\n<script>alert(1)</script>\n%%EOF");
      ("PDF+svg polyglot", "%PDF-1.7\n%<svg onload=alert(1)>\n%%EOF");
      ( "PDF+html polyglot",
        "%PDF-1.4\n<!doctype html><html><body>x</body></html>" );
      ("PDF+iframe polyglot", "%PDF-2.0\n<iframe src=x></iframe>\n%%EOF");
      ( "PDF comment stream bypass polyglot",
        "%PDF-1.7\n%stream\n<script>alert(1)</script>\n%%EOF" );
      ("PDF body tag polyglot", "%PDF-1.7\n<body onload=alert(1)>\n%%EOF");
      ( "PDF meta refresh polyglot",
        "%PDF-1.7\n<meta http-equiv=\"refresh\" content=\"0\">\n%%EOF" );
      ( "PDF base tag polyglot",
        "%PDF-1.7\n<base href=\"https://evil.example\">\n%%EOF" );
    ];

  (* Invalid PDF minor version bytes are rejected *)
  assert_sniff_error ~label:"PDF invalid minor version bytes" ~is_complete:true
    (function Sniff.Binary_or_invalid_utf8 -> true | _ -> false)
    "%PDF-1.\x00\xff";

  (* Executable corpus *)
  List.iter
    (fun (label, payload) ->
      assert_sniff_error ~label ~is_complete:true
        (function Sniff.Blocked_executable _ -> true | _ -> false)
        payload)
    [
      ("ELF", "\x7fELF\x02\x01\x01\x00\x00\x00");
      ("PE MZ", "MZ\x90\x00\x03\x00\x00\x00");
      ("Mach-O 32 BE", "\xfe\xed\xfa\xce\x00\x00\x00\x0c");
      ("Mach-O 32 LE", "\xce\xfa\xed\xfe\x00\x00\x00\x0c");
      ("Mach-O 64 BE", "\xfe\xed\xfa\xcf\x00\x00\x00\x0c");
      ("Mach-O 64 LE", "\xcf\xfa\xed\xfe\x00\x00\x00\x0c");
      ("Mach-O universal", "\xca\xfe\xba\xbe\x00\x00\x00\x02");
      ("WebAssembly", "\x00asm\x01\x00\x00\x00");
      ("Shebang", "#!/bin/sh\necho hi\n");
      ("BOM + shebang", "\xef\xbb\xbf#!/usr/bin/env bash\n");
    ];

  (* NUL, control bytes, invalid UTF-8, truncated PNG *)
  List.iter
    (fun (label, payload) ->
      assert_sniff_error ~label ~is_complete:true
        (function Sniff.Binary_or_invalid_utf8 -> true | _ -> false)
        payload)
    [
      ("NUL byte", "hello\x00world");
      ("BEL control", "hello\x07world");
      ("ESC control", "hello\x1b[31m");
      ("DEL control", "hello\x7fworld");
      ("Invalid UTF-8", "\xff\xfe\xfd");
      ("Truncated PNG", "\x89PNG\r\n\x1a\nshort");
    ]

let test_mime_sniff_qcheck_500 () =
  let safe_ascii_char =
    QCheck2.Gen.(
      oneof
        [
          char_range 'a' 'z';
          char_range 'A' 'Z';
          char_range '0' '9';
          oneof_list [ ' '; '\t'; '\n'; '.'; ','; '-'; '_'; ':'; '/' ];
        ])
  in
  let gen_safe_text =
    QCheck2.Gen.(
      let* len = int_range 1 200 in
      let* s = string_size ~gen:safe_ascii_char (return len) in
      return ("Note: " ^ s))
  in
  let prop_safe =
    QCheck2.Test.make ~count:250
      ~name:"250 QCheck2 clean text strings classify as Text_plain"
      gen_safe_text (fun s ->
        match Sniff.sniff ~is_complete:true s with
        | Ok Sniff.Text_plain -> true
        | _ -> false)
  in
  QCheck2.Test.check_exn prop_safe;

  let adversarial_prefixes =
    [|
      "\x7fELF";
      "MZ\x90\x00";
      "\x00asm\x01\x00\x00\x00";
      "#!/bin/sh\n";
      "<svg xmlns='http://www.w3.org/2000/svg'>";
      "<script>alert(1)</script>";
      "<!DOCTYPE html><html>";
      "%PDF-1.7\n<script>alert(1)</script>";
      "%PDF-1.7\n<svg>";
    |]
  in
  let gen_adv =
    QCheck2.Gen.(
      let* idx = int_range 0 (Array.length adversarial_prefixes - 1) in
      let* tail = string_size ~gen:printable (int_range 0 128) in
      return (adversarial_prefixes.(idx) ^ tail))
  in
  let prop_adv =
    QCheck2.Test.make ~count:250
      ~name:"250 QCheck2 adversarial active/executable prefixes always rejected"
      gen_adv (fun payload ->
        Result.is_error (Sniff.sniff ~is_complete:true payload))
  in
  QCheck2.Test.check_exn prop_adv

let test_content_disposition_sanitization () =
  Alcotest.(check string)
    "strip unix and windows paths" "notes.pdf"
    (Cd.sanitize_filename "../../dir\\sub/notes.pdf");
  Alcotest.(check string)
    "strip BiDi override and CRLF" "reportfdp.exe.pdf"
    (Cd.sanitize_filename "report\xE2\x80\xAE\r\nfdp.exe.pdf");
  Alcotest.(check string)
    "strip C1 control characters" "report.pdf"
    (Cd.sanitize_filename "rep\xc2\x85\xc2\x9bort.pdf");
  Alcotest.(check string)
    "empty fallback" "attachment"
    (Cd.sanitize_filename "   ....   ");
  let long_utf8 = String.concat "" (List.init 120 (fun _ -> "\xc3\xa9")) in
  let truncated = Cd.sanitize_filename long_utf8 in
  Alcotest.(check bool)
    "truncated <= 200 bytes" true
    (String.length truncated <= 200);
  Alcotest.(check bool)
    "truncated valid UTF-8" true
    (String.is_valid_utf_8 truncated);
  let header =
    Cd.attachment_header_value
      ~filename:"Architecture Notes (2026); r\xc3\xa9sum\xc3\xa9.pdf"
  in
  Alcotest.(check string)
    "exact RFC 6266 + RFC 5987 header"
    "attachment; filename=\"Architecture Notes (2026)_ r_sum_.pdf\"; \
     filename*=UTF-8''Architecture%20Notes%20%282026%29%3B%20r%C3%A9sum%C3%A9.pdf"
    header;
  let sha = String.make 64 'a' in
  let hdrs =
    Cd.download_headers ~filename:"notes.txt" ~mime_type:"text/plain"
      ~byte_size:42L ~sha256_hex:sha
  in
  Alcotest.(check (option string))
    "text/plain gets utf-8 charset" (Some "text/plain; charset=utf-8")
    (Camavel_http.Headers.get hdrs "Content-Type");
  Alcotest.(check (option string))
    "nosniff" (Some "nosniff")
    (Camavel_http.Headers.get hdrs "X-Content-Type-Options");
  Alcotest.(check (option string))
    "cache-control" (Some "private, no-store")
    (Camavel_http.Headers.get hdrs "Cache-Control");
  Alcotest.(check (option string))
    "csp sandbox" (Some "sandbox")
    (Camavel_http.Headers.get hdrs "Content-Security-Policy");
  Alcotest.(check (option string))
    "corp same-origin" (Some "same-origin")
    (Camavel_http.Headers.get hdrs "Cross-Origin-Resource-Policy");
  Alcotest.(check (option string))
    "etag"
    (Some ("\"sha256:" ^ sha ^ "\""))
    (Camavel_http.Headers.get hdrs "ETag");
  let raises_invalid f =
    try
      ignore (f ());
      false
    with Invalid_argument _ -> true
  in
  Alcotest.(check bool)
    "download_headers rejects invalid mime_type with CRLF" true
    (raises_invalid (fun () ->
         Cd.download_headers ~filename:"a.txt"
           ~mime_type:"text/plain\r\nX-Injected: 1" ~byte_size:1L
           ~sha256_hex:sha));
  Alcotest.(check bool)
    "download_headers rejects non-MIME type" true
    (raises_invalid (fun () ->
         Cd.download_headers ~filename:"a.txt" ~mime_type:"not a mime"
           ~byte_size:1L ~sha256_hex:sha));
  Alcotest.(check bool)
    "download_headers rejects invalid sha256_hex" true
    (raises_invalid (fun () ->
         Cd.download_headers ~filename:"a.txt" ~mime_type:"text/plain"
           ~byte_size:1L ~sha256_hex:"not-a-valid-sha"))

let test_storage_key_generation_and_validation () =
  let k1 = Storage.Key.generate ~namespace:"attachments" () in
  let k2 = Storage.Key.generate ~namespace:"attachments" () in
  Alcotest.(check bool)
    "generated keys distinct" false (Storage.Key.equal k1 k2);
  let s1 = Storage.Key.to_string k1 in
  Alcotest.(check bool)
    "starts with attachments/" true
    (String.starts_with ~prefix:"attachments/" s1);
  Alcotest.(check bool)
    "roundtrips through Key.of_string" true
    (match Storage.Key.of_string s1 with
    | Ok parsed -> Storage.Key.equal parsed k1
    | Error _ -> false);
  let bad_keys =
    [
      "";
      "/";
      "/etc/passwd";
      "attachments/";
      "attachments//file";
      ".";
      "..";
      "../escape";
      "attachments/../escape";
      ".tmp/abc.part";
      "attachments/.hidden";
      "a\\b";
      "bad\x00key";
      "bad\x07ctrl";
      "space key.txt";
      String.make 513 'a';
      "a/b/c/d/e/f/g/h/i";
      String.make 121 'a';
    ]
  in
  List.iter
    (fun bad ->
      match Storage.Key.of_string bad with
      | Error (`Invalid_key _) -> ()
      | Ok k ->
          Alcotest.fail
            (Printf.sprintf "Expected Invalid_key for %S, got %S" bad
               (Storage.Key.to_string k)))
    bad_keys

let with_temp_dir stdenv prefix fn =
  let root_fs = Eio.Stdenv.fs stdenv in
  let path_str =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s_%d_%d" prefix (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1_000_000.0) mod 1_000_000))
  in
  let dir = Eio.Path.(root_fs / path_str) in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 dir;
  Fun.protect
    ~finally:(fun () -> try Eio.Path.rmtree ~missing_ok:true dir with _ -> ())
    (fun () -> fn ~path_str ~dir)

let test_storage_local_and_fake () =
  Eio_main.run @@ fun stdenv ->
  with_temp_dir stdenv "camavel_storage_test" @@ fun ~path_str ~dir ->
  let mock_clock = Eio_mock.Clock.make () in
  let now = 1_750_000_000.0 in
  Eio_mock.Clock.set_time mock_clock now;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let local = Storage.Local.make ~fs:dir ~clock ~root:"app" in

  (* 1. Atomic store_staged promotion from <root>/.tmp/<uuid>.part *)
  let tmp_dir = Result.get_ok (Storage.staging_dir local ~fallback_fs:dir) in
  let part_path = Eio.Path.(tmp_dir / "staged-test.part") in
  let payload = "Atomic staged local promotion payload" in
  let expected_sha = Digestif.SHA256.(digest_string payload |> to_hex) in
  Eio.Path.save ~create:(`Exclusive 0o600) part_path payload;
  let promoted_flag = ref false in
  let staged : Camavel_http.Multipart.staged_file =
    {
      field_name = "file";
      original_filename = "notes.txt";
      client_content_type = Some "text/plain";
      detected_mime = Sniff.Text_plain;
      mime_type = "text/plain";
      byte_size = Int64.of_int (String.length payload);
      sha256_hex = expected_sha;
      temp_path = part_path;
      mark_promoted = (fun () -> promoted_flag := true);
      cleanup =
        (fun () ->
          try Eio.Path.unlink ~missing_ok:true part_path with _ -> ());
    }
  in
  let key, meta =
    Result.get_ok (Storage.store_staged local ~namespace:"attachments" staged)
  in
  Alcotest.(check bool) "mark_promoted invoked" true !promoted_flag;
  Alcotest.(check bool)
    "staged .part moved atomically" false
    (Eio.Path.is_file part_path);
  Alcotest.(check string) "promoted sha256" expected_sha meta.sha256_hex;
  let read_data, read_meta =
    Result.get_ok (local.get ~key:(Storage.Key.to_string key))
  in
  Alcotest.(check string) "promoted content matches" payload read_data;
  Alcotest.(check string)
    "promoted mime matches" "text/plain" read_meta.content_type;

  (* 2. Symlink escape rejection (both leaf symlink and intermediate dir symlink) *)
  let outside_file = Filename.concat path_str "secret_outside.txt" in
  let oc = open_out_bin outside_file in
  output_string oc "top-secret";
  close_out oc;
  let app_dir_native = Filename.concat path_str "app" in
  Unix.symlink outside_file (Filename.concat app_dir_native "leaf_link.txt");
  Unix.symlink path_str (Filename.concat app_dir_native "dir_link");
  List.iter
    (fun bad_key ->
      Alcotest.(check bool)
        ("get rejects symlink " ^ bad_key)
        true
        (match local.get ~key:bad_key with
        | Error (`Io_error _) -> true
        | _ -> false);
      Alcotest.(check bool)
        ("exists rejects symlink " ^ bad_key)
        true
        (match local.exists ~key:bad_key with
        | Error (`Io_error _) -> true
        | _ -> false);
      Alcotest.(check bool)
        ("with_stream rejects symlink " ^ bad_key)
        true
        (match local.with_stream ~key:bad_key (fun _ _ -> ()) with
        | Error (`Io_error _) -> true
        | _ -> false))
    [ "leaf_link.txt"; "dir_link/secret_outside.txt" ];

  (* 3. sweep_stale_tmp age filtering on mock clock *)
  let tmp_native = Filename.concat app_dir_native ".tmp" in
  let old_part = Filename.concat tmp_native "old-orphan.part" in
  let fresh_part = Filename.concat tmp_native "fresh-inflight.part" in
  let keep_other = Filename.concat tmp_native "README.txt" in
  List.iter
    (fun (p, mtime) ->
      let o = open_out_bin p in
      output_string o "part";
      close_out o;
      Unix.utimes p mtime mtime)
    [
      (old_part, now -. 7200.0);
      (fresh_part, now -. 60.0);
      (keep_other, now -. 7200.0);
    ];
  let swept =
    Result.get_ok
      (Storage.Local.sweep_stale_tmp ~fs:dir ~clock ~root:"app"
         ~max_age_s:3600.0 ())
  in
  Alcotest.(check int) "swept exactly 1 stale .part" 1 swept;
  Alcotest.(check bool) "old .part removed" false (Sys.file_exists old_part);
  Alcotest.(check bool)
    "fresh .part preserved" true
    (Sys.file_exists fresh_part);
  Alcotest.(check bool) "non-.part preserved" true (Sys.file_exists keep_other);

  (* 4. Storage.Fake fail_next_on + delete_calls + store_staged *)
  let fake_h = Storage.Fake.make ~clock () in
  let fake = Storage.Fake.service fake_h in
  Storage.Fake.fail_next_on fake_h `Put (`Io_error "disk full");
  Alcotest.(check bool)
    "fail_next_on Put triggers on put" true
    (match fake.put ~key:"a/b" ~content_type:"text/plain" "hi" with
    | Error (`Io_error "disk full") -> true
    | _ -> false);
  let _ = Result.get_ok (fake.put ~key:"a/b" ~content_type:"text/plain" "hi") in
  Storage.Fake.fail_next_on fake_h `With_stream (`Io_error "stream broken");
  Alcotest.(check bool)
    "fail_next_on With_stream does not break get" true
    (Result.is_ok (fake.get ~key:"a/b"));
  Alcotest.(check bool)
    "fail_next_on With_stream triggers on with_stream" true
    (match fake.with_stream ~key:"a/b" (fun _ _ -> ()) with
    | Error (`Io_error "stream broken") -> true
    | _ -> false);
  Storage.Fake.fail_next_on fake_h `Promote (`Io_error "promote fault");
  let part2 = Eio.Path.(tmp_dir / "fake-staged.part") in
  Eio.Path.save ~create:(`Exclusive 0o600) part2 "hello fake";
  let staged2 : Camavel_http.Multipart.staged_file =
    {
      staged with
      byte_size = 10L;
      sha256_hex = Digestif.SHA256.(digest_string "hello fake" |> to_hex);
      temp_path = part2;
      cleanup =
        (fun () -> try Eio.Path.unlink ~missing_ok:true part2 with _ -> ());
    }
  in
  Alcotest.(check bool)
    "fail_next_on Promote triggers on store_staged" true
    (match Storage.store_staged fake ~namespace:"attachments" staged2 with
    | Error (`Io_error "promote fault") -> true
    | _ -> false);
  ignore (fake.delete ~key:"a/b");
  Alcotest.(check (list string))
    "delete_calls recorded" [ "a/b" ]
    (Storage.Fake.delete_calls fake_h);

  (* 5. Read-only .camavel_meta leaves zero orphaned blobs on store_staged failure *)
  let meta_dir_native = Filename.concat app_dir_native ".camavel_meta" in
  let count_files_in dir_p =
    if not (Sys.file_exists dir_p) then 0 else Array.length (Sys.readdir dir_p)
  in
  let attachments_dir = Filename.concat app_dir_native "attachments" in
  let blobs_before = count_files_in attachments_dir in
  let part_ro = Eio.Path.(tmp_dir / "ro-meta-test.part") in
  let ro_payload = "must not orphan blob when meta dir is read-only" in
  Eio.Path.save ~create:(`Exclusive 0o600) part_ro ro_payload;
  let promoted_ro = ref false in
  let staged_ro : Camavel_http.Multipart.staged_file =
    {
      staged with
      byte_size = Int64.of_int (String.length ro_payload);
      sha256_hex = Digestif.SHA256.(digest_string ro_payload |> to_hex);
      temp_path = part_ro;
      mark_promoted = (fun () -> promoted_ro := true);
      cleanup =
        (fun () -> try Eio.Path.unlink ~missing_ok:true part_ro with _ -> ());
    }
  in
  Unix.chmod meta_dir_native 0o500;
  Fun.protect
    ~finally:(fun () ->
      (try Unix.chmod meta_dir_native 0o700 with _ -> ());
      try Eio.Path.unlink ~missing_ok:true part_ro with _ -> ())
    (fun () ->
      (* Skip permission assertion only if running as root (uid 0 ignores 0o500) *)
      if Unix.geteuid () <> 0 then (
        Alcotest.(check bool)
          "store_staged fails when .camavel_meta is read-only" true
          (match
             Storage.store_staged local ~namespace:"attachments" staged_ro
           with
          | Error (`Io_error _) -> true
          | _ -> false);
        Alcotest.(check bool)
          "mark_promoted not called on meta write failure" false !promoted_ro;
        Alcotest.(check int)
          "zero orphaned blobs created in attachments/" blobs_before
          (count_files_in attachments_dir)));

  (* 6. sweep_stale_tmp also removes stale .camavel_meta/.tmp_*.json files *)
  let stale_meta_tmp = Filename.concat meta_dir_native ".tmp_orphan.json" in
  let oc_mt = open_out_bin stale_meta_tmp in
  output_string oc_mt "{}";
  close_out oc_mt;
  Unix.utimes stale_meta_tmp (now -. 7200.0) (now -. 7200.0);
  let swept_meta =
    Result.get_ok
      (Storage.Local.sweep_stale_tmp ~fs:dir ~clock ~root:"app"
         ~max_age_s:3600.0 ())
  in
  Alcotest.(check int) "swept 1 stale meta tmp" 1 swept_meta;
  Alcotest.(check bool)
    "stale meta tmp removed" false
    (Sys.file_exists stale_meta_tmp)

let () =
  Alcotest.run "storage_and_sniff_test"
    [
      ( "Mime_sniff",
        [
          Alcotest.test_case "positive fixtures and adversarial polyglot corpus"
            `Quick test_mime_sniff_positive_and_adversarial;
          Alcotest.test_case "500-case QCheck2 safety and rejection properties"
            `Quick test_mime_sniff_qcheck_500;
          Alcotest.test_case "Content_disposition sanitization and RFC 5987"
            `Quick test_content_disposition_sanitization;
        ] );
      ( "Storage_key",
        [
          Alcotest.test_case "CSPRNG UUIDv4 generation and traversal rejection"
            `Quick test_storage_key_generation_and_validation;
        ] );
      ( "Storage_local_and_fake",
        [
          Alcotest.test_case
            "atomic promotion, symlink rejection, sweep_stale_tmp, Fake faults"
            `Quick test_storage_local_and_fake;
        ] );
    ]
