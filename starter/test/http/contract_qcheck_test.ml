module Contract = Camavel_shared.Contract
module Patch = Camavel_shared.Patch
module Ids = Starter_shared.Ids
module Posts_contract = Starter_shared.Posts_contract
module Contract_yojson = Camavel_http.Contract_yojson
module Contract_ts = Camavel_http.Contract_ts

let gen_ascii_word min_l max_l =
  let ch =
    QCheck2.Gen.oneof_list
      [
        'a';
        'b';
        'c';
        'd';
        'e';
        'f';
        'g';
        'h';
        'm';
        'n';
        'p';
        'q';
        'r';
        's';
        't';
        'u';
        'v';
        'w';
        'x';
        'y';
        'z';
        '0';
        '1';
        '2';
        '3';
        '4';
        '5';
        '6';
        '7';
        '8';
        '9';
      ]
  in
  QCheck2.Gen.(string_size ~gen:ch (int_range min_l max_l))

let gen_int32_count =
  QCheck2.Gen.(map (fun n -> Result.get_ok (Ids.Int32_count.of_int32 n)) int32)

let gen_patch gen_a =
  QCheck2.Gen.oneof
    [
      QCheck2.Gen.return Patch.Keep;
      QCheck2.Gen.return Patch.Clear;
      QCheck2.Gen.map (fun v -> Patch.Set v) gen_a;
    ]

let gen_iso_date =
  QCheck2.Gen.(
    let* y = int_range 1970 2099 in
    let* m = int_range 1 12 in
    let max_d =
      match m with
      | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
      | 4 | 6 | 9 | 11 -> 30
      | 2 -> if (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0 then 29 else 28
      | _ -> 28
    in
    let+ d = int_range 1 max_d in
    Printf.sprintf "%04d-%02d-%02d" y m d)

let gen_rfc3339_utc =
  QCheck2.Gen.(
    let* date = gen_iso_date in
    let* h = int_range 0 23 in
    let* mi = int_range 0 59 in
    let+ s = int_range 0 59 in
    Printf.sprintf "%sT%02d:%02d:%02dZ" date h mi s)

let test_uses_bigint () =
  Alcotest.(check bool)
    "posts_edit_props uses_bigint" true
    (Contract.uses_bigint Posts_contract.posts_edit_props);
  Alcotest.(check bool)
    "posts_index_props uses_bigint" true
    (Contract.uses_bigint Posts_contract.posts_index_props);
  Alcotest.(check bool)
    "update_post_input does not use bigint" false
    (Contract.uses_bigint Posts_contract.update_post_input);
  Alcotest.(check bool)
    "post_status_dto does not use bigint" false
    (Contract.uses_bigint Posts_contract.post_status_dto);
  Alcotest.(check bool)
    "option bigint" true
    (Contract.uses_bigint (Contract.option Contract.int64_bigint));
  Alcotest.(check bool)
    "patch bigint" true
    (Contract.uses_bigint (Contract.patch Contract.int64_bigint));
  Alcotest.(check bool)
    "list bigint" true
    (Contract.uses_bigint (Contract.list Contract.int64_bigint));
  let variant_with_bigint =
    Contract.variant ~name:"WithBig" ~discriminator:"kind"
      [
        Contract.case ~tag:"big"
          ~fields:
            (Contract.Obj.make (fun n -> n)
            |> Contract.Obj.field "n" Contract.int64_bigint (fun x -> x))
          ~inject:(fun x -> x)
          ~project:(fun x -> Some x);
      ]
  in
  Alcotest.(check bool)
    "variant nested bigint" true
    (Contract.uses_bigint variant_with_bigint)

let test_qcheck_patch_field_roundtrip () =
  let gen_input =
    QCheck2.Gen.(
      let* title = gen_patch (gen_ascii_word 1 20) in
      let* slug = gen_patch (gen_ascii_word 1 20) in
      let* subtitle = gen_patch (gen_ascii_word 0 20) in
      let* body = gen_patch (gen_ascii_word 1 40) in
      let+ version = gen_int32_count in
      { Posts_contract.title; slug; subtitle; body; version })
  in
  let prop =
    QCheck2.Test.make ~count:500 ~name:"Patch_field round-trip (500 cases)"
      gen_input (fun input ->
        let json =
          Contract_yojson.encode Posts_contract.update_post_input input
        in
        let kvs =
          match json with `Assoc kvs -> kvs | _ -> failwith "expected Assoc"
        in
        let check_key k p =
          match (p, List.assoc_opt k kvs) with
          | Patch.Keep, None -> true
          | Patch.Clear, Some `Null -> true
          | Patch.Set s, Some (`String s2) -> String.equal s s2
          | _ -> false
        in
        let wire_ok =
          check_key "title" input.title
          && check_key "slug" input.slug
          && check_key "subtitle" input.subtitle
          && check_key "body" input.body
        in
        let reparsed = Yojson.Safe.from_string (Yojson.Safe.to_string json) in
        match
          Contract_yojson.decode Posts_contract.update_post_input reparsed
        with
        | Ok decoded ->
            wire_ok
            && Patch.equal String.equal input.title decoded.title
            && Patch.equal String.equal input.slug decoded.slug
            && Patch.equal String.equal input.subtitle decoded.subtitle
            && Patch.equal String.equal input.body decoded.body
            && Ids.Int32_count.equal input.version decoded.version
        | Error _ -> false)
  in
  QCheck2.Test.check_exn prop

let test_qcheck_bigint_roundtrip () =
  let gen_i64 =
    QCheck2.Gen.oneof
      [
        QCheck2.Gen.int64;
        QCheck2.Gen.oneof_list
          [
            Int64.min_int;
            Int64.max_int;
            0L;
            1L;
            -1L;
            9_007_199_254_740_993L;
            -9_007_199_254_740_993L;
          ];
      ]
  in
  let prop =
    QCheck2.Test.make ~count:500 ~name:"Int64_bigint round-trip (500 cases)"
      gen_i64 (fun n ->
        let encoded = Contract_yojson.encode Contract.int64_bigint n in
        let via_tagged =
          match Contract_yojson.decode Contract.int64_bigint encoded with
          | Ok m -> Int64.equal n m
          | Error _ -> false
        in
        let via_string =
          match
            Contract_yojson.decode Contract.int64_bigint
              (`String (Int64.to_string n))
          with
          | Ok m -> Int64.equal n m
          | Error _ -> false
        in
        via_tagged && via_string)
  in
  QCheck2.Test.check_exn prop;
  (* Reject bare imprecise JSON integers and floats *)
  Alcotest.(check bool)
    "bigint rejects JSON int" true
    (Result.is_error (Contract_yojson.decode Contract.int64_bigint (`Int 42)));
  Alcotest.(check bool)
    "bigint rejects JSON float" true
    (Result.is_error
       (Contract_yojson.decode Contract.int64_bigint (`Float 42.5)))

let test_qcheck_post_dto_roundtrip () =
  let gen_status =
    QCheck2.Gen.oneof
      [
        QCheck2.Gen.return Posts_contract.Draft;
        QCheck2.Gen.map
          (fun ts -> Posts_contract.Published { published_at = ts })
          gen_rfc3339_utc;
      ]
  in
  let gen_post =
    QCheck2.Gen.(
      let* id_raw = gen_ascii_word 3 16 in
      let* team_raw = gen_ascii_word 3 12 in
      let* slug = gen_ascii_word 3 16 in
      let* title = gen_ascii_word 1 24 in
      let* subtitle = option (gen_ascii_word 1 24) in
      let* body = gen_ascii_word 0 40 in
      let* status = gen_status in
      let* version = gen_int32_count in
      let* revision_seq = int64 in
      let+ updated_at = gen_rfc3339_utc in
      {
        Posts_contract.id =
          Result.get_ok (Ids.Post_id.of_string ("pst_" ^ id_raw));
        team_slug = Result.get_ok (Ids.Team_slug.of_string ("t" ^ team_raw));
        slug;
        title;
        subtitle;
        body;
        status;
        version;
        revision_seq;
        updated_at;
      })
  in
  let prop =
    QCheck2.Test.make ~count:500
      ~name:"PostDto variant/id/bigint/rfc3339 round-trip (500 cases)" gen_post
      (fun post ->
        let json =
          Contract_yojson.encode Posts_contract.post_dto post
          |> Yojson.Safe.to_string |> Yojson.Safe.from_string
        in
        match Contract_yojson.decode Posts_contract.post_dto json with
        | Ok d ->
            Ids.Post_id.equal post.id d.id
            && Ids.Team_slug.equal post.team_slug d.team_slug
            && String.equal post.slug d.slug
            && String.equal post.title d.title
            && Option.equal String.equal post.subtitle d.subtitle
            && String.equal post.body d.body
            && (match (post.status, d.status) with
              | Draft, Draft -> true
              | Published a, Published b ->
                  String.equal a.published_at b.published_at
              | _ -> false)
            && Ids.Int32_count.equal post.version d.version
            && Int64.equal post.revision_seq d.revision_seq
            && String.equal post.updated_at d.updated_at
        | Error _ -> false)
  in
  QCheck2.Test.check_exn prop

let test_qcheck_iso_date_and_invalid_dates () =
  let prop =
    QCheck2.Test.make ~count:500 ~name:"Iso_date round-trip (500 cases)"
      gen_iso_date (fun d ->
        let encoded = Contract_yojson.encode Contract.iso_date d in
        match Contract_yojson.decode Contract.iso_date encoded with
        | Ok d2 -> String.equal d d2
        | Error _ -> false)
  in
  QCheck2.Test.check_exn prop;
  (* Reject impossible calendar dates and non-UTC timestamps *)
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        ("reject bad iso_date " ^ bad)
        true
        (Result.is_error
           (Contract_yojson.decode Contract.iso_date (`String bad))))
    [ "2026-02-30"; "2026-02-29"; "2026-13-01"; "2026-00-10"; "not-a-date" ];
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        ("reject bad rfc3339_utc " ^ bad)
        true
        (Result.is_error
           (Contract_yojson.decode Contract.rfc3339_utc (`String bad))))
    [
      "2026-12-05T10:00:00+02:00";
      "2026-02-30T10:00:00Z";
      "2026-12-05";
      "invalid";
    ]

let test_applicative_error_accumulation () =
  let bad_post =
    `Assoc
      [
        ("id", `String "bad/id with spaces");
        ("team_slug", `String "-bad-slug");
        ("slug", `String "ok");
        (* missing title *)
        ("body", `Int 123);
        ("status", `Assoc [ ("kind", `String "unknown_tag") ]);
        ("version", `String "not_an_int");
        ("revision_seq", `Int 999);
        ("updated_at", `String "2026-12-05T10:00:00+02:00");
      ]
  in
  match Contract_yojson.decode Posts_contract.post_dto bad_post with
  | Ok _ -> Alcotest.fail "Expected applicative decode errors"
  | Error errs ->
      Alcotest.(check bool)
        (Printf.sprintf "accumulated >= 7 field errors (got %d)"
           (List.length errs))
        true
        (List.length errs >= 7);
      let paths =
        List.map (fun (e : Contract_yojson.decode_error) -> e.path) errs
      in
      List.iter
        (fun expected_path ->
          Alcotest.(check bool)
            ("contains error path " ^ String.concat "." expected_path)
            true
            (List.mem expected_path paths))
        [
          [ "id" ];
          [ "team_slug" ];
          [ "title" ];
          [ "body" ];
          [ "status"; "kind" ];
          [ "version" ];
          [ "revision_seq" ];
          [ "updated_at" ];
        ]

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path

let mk_temp_dir prefix =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s_%d_%d" prefix (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1_000_000.0)))
  in
  Unix.mkdir dir 0o755;
  dir

let write_text path content =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out oc)
    (fun () -> output_string oc content)

let test_custom_fixture_verification () =
  let fixtures_dir = "../fixtures/contracts" in
  (match
     Contract_yojson.verify_custom_fixtures ~fixtures_dir Posts_contract.all
   with
  | Ok count -> Alcotest.(check int) "1 verified custom fixture" 1 count
  | Error errs ->
      Alcotest.fail
        ("Expected valid fixture, got errors: "
        ^ String.concat "; "
            (List.map
               (fun (e : Contract_yojson.fixture_error) -> e.reason)
               errs)));
  let tmp = mk_temp_dir "camavel_bad_fixtures" in
  Fun.protect
    ~finally:(fun () -> rm_rf tmp)
    (fun () ->
      (* 1. Missing fixture file -> Fixture_errors *)
      (match
         Contract_ts.generate
           ~output_dir:(Filename.concat tmp "out")
           ~fixtures_dir:tmp ~check:false ~contracts:Posts_contract.all
           ~routes:Starter_shared.Web_paths.all_meta ()
       with
      | Error (Contract_ts.Fixture_errors [ _ ]) -> ()
      | _ -> Alcotest.fail "Expected Fixture_errors for missing fixture");
      (* 2. Empty JSON array fixture -> Fixture_errors *)
      write_text (Filename.concat tmp "hex_color.json") "[]\n";
      (match
         Contract_yojson.verify_custom_fixtures ~fixtures_dir:tmp
           Posts_contract.all
       with
      | Error [ _ ] -> ()
      | _ -> Alcotest.fail "Expected error for empty fixture array");
      (* 3. Invalid value in fixture -> Fixture_errors *)
      write_text (Filename.concat tmp "hex_color.json") "[\"not-a-hex\"]\n";
      (match
         Contract_yojson.verify_custom_fixtures ~fixtures_dir:tmp
           Posts_contract.all
       with
      | Error [ _ ] -> ()
      | _ -> Alcotest.fail "Expected error for invalid fixture entry");
      (* 4. Non-round-tripping value (uppercase normalizes to lowercase) -> Fixture_errors *)
      write_text (Filename.concat tmp "hex_color.json") "[\"#AABBCC\"]\n";
      match
        Contract_yojson.verify_custom_fixtures ~fixtures_dir:tmp
          Posts_contract.all
      with
      | Error [ _ ] -> ()
      | _ -> Alcotest.fail "Expected round-trip mismatch error")

let test_contract_ts_codegen_and_drift () =
  let tmp = mk_temp_dir "camavel_ts_codegen" in
  let out_dir = Filename.concat tmp "generated" in
  let fixtures_dir = "../fixtures/contracts" in
  let routes =
    Starter_shared.Web_paths.all_meta @ Starter_shared.Api_paths.all_meta
  in
  Fun.protect
    ~finally:(fun () -> rm_rf tmp)
    (fun () ->
      (* Check before generation must NOT create output_dir and must report Drift *)
      (match
         Contract_ts.generate ~output_dir:out_dir ~fixtures_dir ~check:true
           ~contracts:Posts_contract.all ~routes ()
       with
      | Error (Contract_ts.Drift drifted) ->
          Alcotest.(check bool)
            "all 5 files drifted when absent" true
            (List.length drifted = 5);
          Alcotest.(check bool)
            "--check did not create dir" false (Sys.file_exists out_dir)
      | _ -> Alcotest.fail "Expected Drift before generate");
      (* Generate cleanly *)
      let manifest =
        match
          Contract_ts.generate ~output_dir:out_dir ~fixtures_dir ~check:false
            ~contracts:Posts_contract.all ~routes ()
        with
        | Ok m -> m
        | Error _ -> Alcotest.fail "Expected Contract_ts.generate Ok"
      in
      Alcotest.(check int) "schema_version = 1" 1 manifest.schema_version;
      Alcotest.(check int)
        "custom_fixtures_verified = 1" 1 manifest.custom_fixtures_verified;
      (* Check passes *)
      (match
         Contract_ts.generate ~output_dir:out_dir ~fixtures_dir ~check:true
           ~contracts:Posts_contract.all ~routes ()
       with
      | Ok m ->
          Alcotest.(check int) "check schema_version" 1 m.schema_version;
          Alcotest.(check int)
            "check verified fixtures" 1 m.custom_fixtures_verified
      | Error _ -> Alcotest.fail "Expected check Ok");
      (* Mutate 1 byte in routes.ts -> check returns Drift without touching disk *)
      let routes_path = Filename.concat out_dir "routes.ts" in
      let ic = open_in_bin routes_path in
      let orig = really_input_string ic (in_channel_length ic) in
      close_in ic;
      let mutated = orig ^ " " in
      write_text routes_path mutated;
      (match
         Contract_ts.generate ~output_dir:out_dir ~fixtures_dir ~check:true
           ~contracts:Posts_contract.all ~routes ()
       with
      | Error (Contract_ts.Drift drifted) ->
          Alcotest.(check (list string)) "drifted files" [ "routes.ts" ] drifted
      | _ -> Alcotest.fail "Expected Drift on 1-byte mutation");
      let ic2 = open_in_bin routes_path in
      let after = really_input_string ic2 (in_channel_length ic2) in
      close_in ic2;
      Alcotest.(check string)
        "--check left mutated file untouched on disk" mutated after;
      (* Dynamic brand discovery: add a custom InvoiceId brand not in starter *)
      let module Invoice_id = Camavel_shared.Id.Make (struct
        let brand = "InvoiceId"
      end) in
      let inv_contract =
        Contract.object_ ~name:"InvoiceDto"
          (Contract.Obj.make (fun id -> id)
          |> Contract.Obj.field "id"
               (Contract.id (module Invoice_id))
               (fun x -> x))
      in
      let out2 = Filename.concat tmp "dynamic" in
      let _ =
        Result.get_ok
          (Contract_ts.generate ~output_dir:out2 ~fixtures_dir ~check:false
             ~contracts:[ Contract.Any inv_contract ]
             ~routes:[] ())
      in
      let ic3 = open_in_bin (Filename.concat out2 "scalars.ts") in
      let scalars = really_input_string ic3 (in_channel_length ic3) in
      close_in ic3;
      Alcotest.(check bool)
        "dynamic brand emitted in scalars.ts" true
        (String.length scalars > 0
        &&
        let sub = "export type InvoiceId =" in
        let slen = String.length sub in
        let rec has i =
          if i + slen > String.length scalars then false
          else if String.sub scalars i slen = sub then true
          else has (i + 1)
        in
        has 0))

let () =
  Alcotest.run "contract_qcheck_test"
    [
      ( "contract_bigint",
        [
          Alcotest.test_case "uses_bigint nested detection" `Quick
            test_uses_bigint;
        ] );
      ( "qcheck2_roundtrips",
        [
          Alcotest.test_case "QCheck2 500-case Patch_field round-trip" `Quick
            test_qcheck_patch_field_roundtrip;
          Alcotest.test_case "QCheck2 500-case Int64_bigint round-trip" `Quick
            test_qcheck_bigint_roundtrip;
          Alcotest.test_case "QCheck2 500-case PostDto round-trip" `Quick
            test_qcheck_post_dto_roundtrip;
          Alcotest.test_case
            "QCheck2 500-case Iso_date & invalid calendar check" `Quick
            test_qcheck_iso_date_and_invalid_dates;
          Alcotest.test_case "applicative multi-field error accumulation" `Quick
            test_applicative_error_accumulation;
        ] );
      ( "custom_fixtures_and_ts",
        [
          Alcotest.test_case "Contract.custom checked fixture enforcement"
            `Quick test_custom_fixture_verification;
          Alcotest.test_case "Contract_ts codegen, drift check, dynamic brands"
            `Quick test_contract_ts_codegen_and_drift;
        ] );
    ]
