(* MIT License. Multipart parser limits, MIME rejection, and staging cleanup. *)

module Http = Camavel_http
module Multipart = Camavel_http.Multipart
module Mime_sniff = Camavel_http.Mime_sniff

let boundary = "----CamavelMultipartTestBoundary"
let content_type = "multipart/form-data; boundary=" ^ boundary

let field name value =
  Printf.sprintf
    "--%s\r\nContent-Disposition: form-data; name=\"%s\"\r\n\r\n%s\r\n" boundary
    name value

let file ?(filename = "upload.txt") ?(content_type = "text/plain") name value =
  Printf.sprintf
    "--%s\r\n\
     Content-Disposition: form-data; name=\"%s\"; filename=\"%s\"\r\n\
     Content-Type: %s\r\n\
     \r\n\
     %s\r\n"
    boundary name filename content_type value

let body parts = String.concat "" parts ^ "--" ^ boundary ^ "--\r\n"

let count_part_files path =
  if not (Sys.file_exists path) then 0
  else
    Sys.readdir path |> Array.to_list
    |> List.filter (Filename.check_suffix ".part")
    |> List.length

let with_temp_dir fn =
  Eio_main.run @@ fun stdenv ->
  let path_str =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_multipart_%d_%06x" (Unix.getpid ())
         (Random.bits () land 0xFFFFFF))
  in
  let root = Eio.Path.(stdenv#fs / path_str) in
  let temp_dir = Eio.Path.(root / "tmp") in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 temp_dir;
  Fun.protect
    ~finally:(fun () -> Eio.Path.rmtree ~missing_ok:true root)
    (fun () -> fn ~stdenv ~path_str ~temp_dir)

let parse ~temp_dir ?limits ?(content_type = content_type) body =
  Eio.Switch.run @@ fun sw ->
  let request =
    Http.Request.make_test ~sw
      ~headers:[ ("Content-Type", content_type) ]
      ~body POST "/upload"
  in
  Multipart.parse_request ?limits ~temp_dir request

let test_errors_and_limits () =
  with_temp_dir @@ fun ~stdenv:_ ~path_str:_ ~temp_dir ->
  let parse = parse ~temp_dir in
  (match parse ~content_type:"" (body [ field "name" "value" ]) with
  | Error (Multipart.Missing_or_invalid_content_type _) -> ()
  | _ -> Alcotest.fail "missing content type was accepted");
  (match parse ~content_type:"application/json" (body []) with
  | Error (Multipart.Missing_or_invalid_content_type _) -> ()
  | _ -> Alcotest.fail "non-multipart content type was accepted");
  (match
     parse ~content_type:"multipart/form-data" (body [ field "name" "value" ])
   with
  | Error (Multipart.Missing_or_invalid_content_type _) -> ()
  | _ -> Alcotest.fail "multipart without boundary was accepted");
  let too_many_fields = { Multipart.default_limits with max_fields = 1 } in
  (match
     parse ~limits:too_many_fields (body [ field "one" "1"; field "two" "2" ])
   with
  | Error (Multipart.Too_many_fields { max_fields = 1 }) -> ()
  | _ -> Alcotest.fail "too many fields was accepted");
  let field_too_large = { Multipart.default_limits with max_field_bytes = 4 } in
  (match parse ~limits:field_too_large (body [ field "name" "value" ]) with
  | Error
      (Multipart.Field_too_large { field_name = "name"; max_field_bytes = 4 })
    ->
      ()
  | _ -> Alcotest.fail "oversized field was accepted");
  let too_many_files = { Multipart.default_limits with max_files = 1 } in
  (match
     parse ~limits:too_many_files (body [ file "one" "a"; file "two" "b" ])
   with
  | Error (Multipart.Too_many_files { max_files = 1 }) -> ()
  | _ -> Alcotest.fail "too many files was accepted");
  let file_too_large = { Multipart.default_limits with max_file_bytes = 3L } in
  (match parse ~limits:file_too_large (body [ file "upload" "hello" ]) with
  | Error
      (Multipart.File_too_large { field_name = "upload"; max_file_bytes = 3L })
    ->
      ()
  | _ -> Alcotest.fail "oversized file was accepted");
  let disallowed =
    { Multipart.default_limits with allowed_mimes = [ Mime_sniff.Png ] }
  in
  (match parse ~limits:disallowed (body [ file "upload" "hello" ]) with
  | Error
      (Multipart.Mime_rejected
         { field_name = "upload"; rejection = Mime_sniff.Disallowed_mime _; _ })
    ->
      ()
  | _ -> Alcotest.fail "disallowed MIME was accepted");
  let total_exceeded = { Multipart.default_limits with max_total_bytes = 32 } in
  (match
     parse ~limits:total_exceeded (body [ field "name" (String.make 64 'x') ])
   with
  | Error (Multipart.Total_bytes_exceeded _) -> ()
  | _ -> Alcotest.fail "oversized total body was accepted");
  List.iter
    (fun error ->
      Alcotest.(check bool)
        ("payload too large " ^ Multipart.error_to_code error)
        true
        (Multipart.is_payload_too_large error);
      Alcotest.(check bool)
        ("error message non-empty " ^ Multipart.error_to_code error)
        true
        (String.length (Multipart.error_to_message error) > 0);
      Alcotest.(check bool)
        ("pp error " ^ Multipart.error_to_code error)
        true
        (String.length (Format.asprintf "%a" Multipart.pp_error error) > 0))
    [
      Multipart.Too_many_files { max_files = 1 };
      Multipart.Too_many_fields { max_fields = 1 };
      Multipart.Field_too_large { field_name = "x"; max_field_bytes = 1 };
      Multipart.File_too_large { field_name = "x"; max_file_bytes = 1L };
      Multipart.Total_bytes_exceeded { max_total_bytes = 1 };
    ];
  Alcotest.(check bool)
    "malformed multipart is not payload too large" false
    (Multipart.is_payload_too_large (Multipart.Malformed_multipart "bad"))

let test_valid_fields_and_staged_file () =
  with_temp_dir @@ fun ~stdenv:_ ~path_str:_ ~temp_dir ->
  let payload = "hello multipart" in
  Eio.Switch.run @@ fun sw ->
  let request =
    Http.Request.make_test ~sw
      ~headers:[ ("Content-Type", content_type) ]
      ~body:
        (body
           [
             field "title" "Hello";
             file ~filename:"" "optional" "";
             file ~filename:"../unsafe.txt" "upload" payload;
           ])
      POST "/upload"
  in
  let parsed =
    match Multipart.parse_request ~temp_dir request with
    | Ok parsed -> parsed
    | Error error ->
        Alcotest.fail
          (Format.asprintf "valid multipart rejected: %a" Multipart.pp_error
             error)
  in
  Alcotest.(check int) "one field parsed" 1 (List.length parsed.fields);
  Alcotest.(check (option string))
    "field value" (Some "Hello")
    (List.assoc_opt "title" parsed.fields);
  Alcotest.(check int) "one file staged" 1 (List.length parsed.files);
  let staged = List.hd parsed.files in
  Alcotest.(check string) "field name" "upload" staged.field_name;
  Alcotest.(check string)
    "filename sanitized" "unsafe.txt" staged.original_filename;
  Alcotest.(check string) "detected mime" "text/plain" staged.mime_type;
  Alcotest.(check int64)
    "staged byte size"
    (Int64.of_int (String.length payload))
    staged.byte_size;
  Alcotest.(check string)
    "staged sha256"
    Digestif.SHA256.(digest_string payload |> to_hex)
    staged.sha256_hex;
  let staged_path = Option.get (Eio.Path.native staged.temp_path) in
  Alcotest.(check bool) "staged part exists" true (Sys.file_exists staged_path);
  Multipart.cleanup_all parsed;
  Alcotest.(check bool)
    "cleanup removes staged part" false
    (Sys.file_exists staged_path);
  Multipart.cleanup_all parsed;
  Alcotest.(check int)
    "cleanup is idempotent" 0
    (count_part_files (Option.get (Eio.Path.native temp_dir)))

let () =
  Random.self_init ();
  Alcotest.run "Camavel.Multipart"
    [
      ( "limits",
        [
          Alcotest.test_case "content type, field, file, MIME, and total limits"
            `Quick test_errors_and_limits;
          Alcotest.test_case "valid fields, filename sanitizing, and cleanup"
            `Quick test_valid_fields_and_staged_file;
        ] );
    ]
