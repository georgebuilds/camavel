module Generator = Camavel_migrations.Generator
module Splitter = Camavel_migrations.Splitter

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path

let with_temp_dir f =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_gen_%d_%d" (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1_000_000.0)))
  in
  Unix.mkdir dir 0o755;
  Fun.protect ~finally:(fun () -> rm_rf dir) (fun () -> f dir)

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let test_normalize_slug () =
  Alcotest.(check (result string string))
    "CamelCase" (Ok "add_post_tags")
    (Generator.normalize_slug "AddPostTags");
  Alcotest.(check (result string string))
    "Acronym CamelCase" (Ok "add_http_headers")
    (Generator.normalize_slug "AddHTTPHeaders");
  Alcotest.(check (result string string))
    "kebab-case" (Ok "create_audit_log")
    (Generator.normalize_slug "create-audit-log");
  Alcotest.(check (result string string))
    "snake_case" (Ok "drop_old_idx")
    (Generator.normalize_slug "drop_old_idx");
  Alcotest.(check bool)
    "empty rejected" true
    (Result.is_error (Generator.normalize_slug "   "));
  Alcotest.(check bool)
    "leading digit rejected" true
    (Result.is_error (Generator.normalize_slug "123_bad"));
  Alcotest.(check bool)
    "path traversal rejected" true
    (Result.is_error (Generator.normalize_slug "../escape"))

let test_utc_and_collision_advance () =
  with_temp_dir (fun dir ->
      let fixed_now =
        Option.get (Ptime.of_date_time ((2026, 12, 5), ((21, 50, 0), 0)))
      in
      let opts1 : Generator.options =
        {
          migrations_dir = dir;
          name = "AddPostTags";
          tx_mode = Splitter.Non_transactional;
          numbering = Generator.Utc_timestamp;
          sqlite_override = true;
          postgres_override = true;
          now = Some fixed_now;
        }
      in
      match Generator.create opts1 with
      | Error msg -> Alcotest.fail msg
      | Ok g1 -> (
          Alcotest.(check string) "first version" "20261205215000" g1.version;
          Alcotest.(check string) "normalized slug" "add_post_tags" g1.slug;
          Alcotest.(check int)
            "3 files created" 3
            (List.length g1.created_files);
          let first_content = read_file (List.hd g1.created_files) in
          Alcotest.(check bool)
            "line 1 is -- camavel: transaction=false" true
            (String.starts_with ~prefix:"-- camavel: transaction=false\n"
               first_content);
          let json = Generator.generated_data_to_yojson g1 in
          Alcotest.(check string)
            "json txMode" "non_transactional"
            Yojson.Safe.Util.(member "txMode" json |> to_string);
          (* Rapid second call in same UTC second advances +1s *)
          match
            Generator.create
              {
                opts1 with
                name = "add-more-tags";
                sqlite_override = false;
                postgres_override = false;
              }
          with
          | Error msg -> Alcotest.fail msg
          | Ok g2 ->
              Alcotest.(check string)
                "second version incremented +1s" "20261205215001" g2.version))

let test_sequential_and_no_overwrite () =
  with_temp_dir (fun dir ->
      let existing = Filename.concat dir "0004_existing.sql" in
      let oc = open_out_bin existing in
      output_string oc "SELECT 1;\n";
      close_out oc;
      let opts : Generator.options =
        {
          migrations_dir = dir;
          name = "AddWebhooks";
          tx_mode = Splitter.Transactional;
          numbering = Generator.Sequential;
          sqlite_override = false;
          postgres_override = false;
          now = None;
        }
      in
      (match Generator.create opts with
      | Error msg -> Alcotest.fail msg
      | Ok g ->
          Alcotest.(check string) "next sequential 0005" "0005" g.version;
          Alcotest.(check string)
            "existing file untouched" "SELECT 1;\n" (read_file existing));
      (* Pre-seed 9999 to verify sequential overflow rejection *)
      let max_file = Filename.concat dir "9999_cap.sql" in
      let oc2 = open_out_bin max_file in
      output_string oc2 "SELECT 1;\n";
      close_out oc2;
      Alcotest.(check bool)
        "sequential 9999 cap rejected" true
        (Result.is_error (Generator.create opts));
      (* Regular file as migrations_dir rejected *)
      Alcotest.(check bool)
        "file path as migrations_dir rejected" true
        (Result.is_error
           (Generator.create { opts with migrations_dir = existing })))

let () =
  Alcotest.run "camavel_migrations_generator"
    [
      ( "generator",
        [
          Alcotest.test_case "normalize_slug cases" `Quick test_normalize_slug;
          Alcotest.test_case "UTC timestamp, --nontx, overrides, +1s advance"
            `Quick test_utc_and_collision_advance;
          Alcotest.test_case "sequential numbering and refusal to overwrite"
            `Quick test_sequential_and_no_overwrite;
        ] );
    ]
