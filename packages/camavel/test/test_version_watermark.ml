let is_lower_hex_40 s =
  String.length s = 40
  && String.for_all
       (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
       s

let is_valid_version s =
  if String.equal s "dev" then true
  else
    let base =
      match String.index_opt s '-' with
      | Some idx -> String.sub s 0 idx
      | None -> s
    in
    match String.split_on_char '.' base with
    | [ maj; min; pat ] ->
        let is_digits p =
          String.length p > 0
          && String.for_all (fun c -> c >= '0' && c <= '9') p
        in
        is_digits maj && is_digits min && is_digits pat
    | _ -> false

let test_working_tree_defaults () =
  Alcotest.(check bool)
    "current is dev or valid SemVer" true
    (is_valid_version Camavel.Version.current);
  Alcotest.(check string)
    "current defaults to 0.1.0" "0.1.0" Camavel.Version.current;
  Alcotest.(check string)
    "release_tag matches v0.1.0" "v0.1.0" Camavel.Version.release_tag;
  (match Camavel.Version.vcs_commit_id with
  | None -> ()
  | Some sha ->
      Alcotest.(check bool)
        "substituted vcs_commit_id is 40 lowercase hex chars" true
        (is_lower_hex_40 sha));
  Alcotest.(check string)
    "ocaml_target pinned" "5.5.2" Camavel.Version.ocaml_target

let test_resolve_watermark_unsubstituted () =
  let version, commit =
    Camavel.Version.resolve_watermark
      ~raw_version_num:("%%" ^ "VERSION_NUM" ^ "%%")
      ~raw_commit_id:("%%" ^ "VCS_COMMIT_ID" ^ "%%")
      ~fallback_version:"0.1.0"
  in
  Alcotest.(check string) "fallback version used" "0.1.0" version;
  Alcotest.(check (option string)) "commit is None" None commit;
  let version_empty, commit_empty =
    Camavel.Version.resolve_watermark ~raw_version_num:"   " ~raw_commit_id:""
      ~fallback_version:"0.2.0"
  in
  Alcotest.(check string) "empty raw uses fallback" "0.2.0" version_empty;
  Alcotest.(check (option string)) "empty commit is None" None commit_empty

let test_resolve_watermark_substituted () =
  let sha = "0123456789abcdef0123456789abcdef01234567" in
  let version, commit =
    Camavel.Version.resolve_watermark ~raw_version_num:"0.1.0"
      ~raw_commit_id:sha ~fallback_version:"0.0.0"
  in
  Alcotest.(check string) "substituted version" "0.1.0" version;
  Alcotest.(check (option string)) "substituted commit" (Some sha) commit;
  let stripped_v, commit_trimmed =
    Camavel.Version.resolve_watermark ~raw_version_num:" v0.2.3 "
      ~raw_commit_id:(" " ^ sha ^ "\n")
      ~fallback_version:"0.1.0"
  in
  Alcotest.(check string) "strips leading v prefix" "0.2.3" stripped_v;
  Alcotest.(check (option string))
    "trims commit whitespace" (Some sha) commit_trimmed

let () =
  Alcotest.run "Camavel.Version"
    [
      ( "watermark",
        [
          Alcotest.test_case "working-tree defaults" `Quick
            test_working_tree_defaults;
          Alcotest.test_case "unsubstituted fallback" `Quick
            test_resolve_watermark_unsubstituted;
          Alcotest.test_case "substituted release values" `Quick
            test_resolve_watermark_substituted;
        ] );
    ]
