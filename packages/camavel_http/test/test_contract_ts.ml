(* MIT License. Unit tests for target-aware Camavel_http.Contract_ts generation. *)

module Contract = Camavel_shared.Contract
module Route = Camavel_shared.Route
module Contract_ts = Camavel_http.Contract_ts

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter
        (fun name -> rm_rf (Filename.concat path name))
        (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

let with_temp_dir fn =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel-contract-ts-%d-%d" (Unix.getpid ())
         (Random.int 1_000_000))
  in
  Unix.mkdir dir 0o700;
  Fun.protect
    ~finally:(fun () -> try rm_rf dir with _ -> ())
    (fun () -> fn dir)

let contains_sub ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec loop i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  nlen = 0 || loop 0

type sample_dto = { id : string; title : string; revision_seq : int64 }

let sample_contract : sample_dto Contract.t =
  Contract.object_ ~name:"SamplePost"
    (Contract.Obj.make (fun id title revision_seq ->
         { id; title; revision_seq })
    |> Contract.Obj.field "id" Contract.string (fun p -> p.id)
    |> Contract.Obj.field "title" Contract.string (fun p -> p.title)
    |> Contract.Obj.field "revision_seq" Contract.int64_bigint (fun p ->
        p.revision_seq))

let sample_contracts = [ Contract.Any sample_contract ]

let sample_routes : Route.Meta.t list =
  [
    {
      name = "posts.index";
      group = Route.Group.Web;
      meth = Route.Method.GET;
      access = "authenticated";
      pattern = "/posts";
      params = [];
    };
  ]

let test_target_roundtrip () =
  Alcotest.(check string) "vue" "vue" (Contract_ts.target_to_string Vue);
  Alcotest.(check string) "react" "react" (Contract_ts.target_to_string React);
  Alcotest.(check bool)
    "parse vue case-insensitive" true
    (Contract_ts.target_of_string "  VuE \n" = Ok Vue);
  Alcotest.(check bool)
    "parse react case-insensitive" true
    (Contract_ts.target_of_string " REACT " = Ok React);
  Alcotest.(check bool)
    "reject unknown target" true
    (Result.is_error (Contract_ts.target_of_string "svelte"))

let test_vue_default_and_explicit_parity () =
  with_temp_dir (fun root ->
      let dir_default = Filename.concat root "default" in
      let dir_vue = Filename.concat root "vue" in
      let fixtures_dir = Filename.concat root "fixtures" in
      Unix.mkdir fixtures_dir 0o700;
      let m_default =
        Result.get_ok
          (Contract_ts.generate ~output_dir:dir_default ~fixtures_dir
             ~check:false ~contracts:sample_contracts ~routes:sample_routes ())
      in
      let m_vue =
        Result.get_ok
          (Contract_ts.generate ~target:Vue ~output_dir:dir_vue ~fixtures_dir
             ~check:false ~contracts:sample_contracts ~routes:sample_routes ())
      in
      Alcotest.(check (list (pair string string)))
        "default manifest hashes match explicit Vue" m_default.files m_vue.files;
      List.iter
        (fun fname ->
          let a = read_file (Filename.concat dir_default fname) in
          let b = read_file (Filename.concat dir_vue fname) in
          Alcotest.(check string) ("byte identical " ^ fname) a b)
        [ "patch.ts"; "routes.ts"; "scalars.ts"; "types.ts"; "manifest.json" ];
      let patch_vue = read_file (Filename.concat dir_vue "patch.ts") in
      Alcotest.(check bool)
        "Vue patch.ts imports vue" true
        (contains_sub ~haystack:patch_vue ~needle:"from \"vue\"");
      Alcotest.(check bool)
        "Vue patch.ts imports @inertiajs/vue3" true
        (contains_sub ~haystack:patch_vue ~needle:"from \"@inertiajs/vue3\"");
      (* When running inside the monorepo, verify Vue patch.ts is byte-identical
         to the checked-in starter/resources/js/generated/patch.ts. *)
      let starter_candidates =
        [
          "starter/resources/js/generated/patch.ts";
          "../../../starter/resources/js/generated/patch.ts";
        ]
      in
      match List.find_opt Sys.file_exists starter_candidates with
      | None -> ()
      | Some checked_in_patch ->
          Alcotest.(check string)
            "Vue patch.ts preserves starter/resources/js/generated/patch.ts"
            (read_file checked_in_patch)
            patch_vue)

let test_react_target_framework_agnostic () =
  with_temp_dir (fun root ->
      let dir_vue = Filename.concat root "vue" in
      let dir_react = Filename.concat root "react" in
      let fixtures_dir = Filename.concat root "fixtures" in
      Unix.mkdir fixtures_dir 0o700;
      ignore
        (Result.get_ok
           (Contract_ts.generate ~target:Vue ~output_dir:dir_vue ~fixtures_dir
              ~check:false ~contracts:sample_contracts ~routes:sample_routes ()));
      let m_react =
        Result.get_ok
          (Contract_ts.generate ~target:React ~output_dir:dir_react
             ~fixtures_dir ~check:false ~contracts:sample_contracts
             ~routes:sample_routes ())
      in
      Alcotest.(check int)
        "four generated TS files" 4
        (List.length m_react.files);
      List.iter
        (fun fname ->
          Alcotest.(check string)
            ("shared file identical: " ^ fname)
            (read_file (Filename.concat dir_vue fname))
            (read_file (Filename.concat dir_react fname)))
        [ "routes.ts"; "scalars.ts"; "types.ts" ];
      let patch_react = read_file (Filename.concat dir_react "patch.ts") in
      Alcotest.(check bool)
        "React patch.ts does not import vue" false
        (contains_sub ~haystack:patch_react ~needle:"from \"vue\"");
      Alcotest.(check bool)
        "React patch.ts does not import @inertiajs/vue3" false
        (contains_sub ~haystack:patch_react ~needle:"@inertiajs/vue3");
      Alcotest.(check bool)
        "React patch.ts does not import react" false
        (contains_sub ~haystack:patch_react ~needle:"from \"react\"");
      Alcotest.(check bool)
        "React patch.ts exports Patch<T>" true
        (contains_sub ~haystack:patch_react ~needle:"export type Patch<T>");
      Alcotest.(check bool)
        "React patch.ts exports keep/clear/set" true
        (contains_sub ~haystack:patch_react ~needle:"export function keep<T>()"
        && contains_sub ~haystack:patch_react
             ~needle:"export function clear<T>()"
        && contains_sub ~haystack:patch_react
             ~needle:"export function set<T>(value: T)");
      Alcotest.(check bool)
        "React patch.ts exports buildPatchPayload" true
        (contains_sub ~haystack:patch_react
           ~needle:"export function buildPatchPayload<");
      (* Verify check mode passes with matching target and flags drift on mismatched target. *)
      Alcotest.(check bool)
        "React check passes on React dir" true
        (Result.is_ok
           (Contract_ts.generate ~target:React ~output_dir:dir_react
              ~fixtures_dir ~check:true ~contracts:sample_contracts
              ~routes:sample_routes ()));
      match
        Contract_ts.generate ~target:Vue ~output_dir:dir_react ~fixtures_dir
          ~check:true ~contracts:sample_contracts ~routes:sample_routes ()
      with
      | Error (Contract_ts.Drift drifted) ->
          Alcotest.(check bool)
            "patch.ts flagged as drifted when checking Vue against React dir"
            true
            (List.mem "patch.ts" drifted)
      | _ -> Alcotest.fail "Expected Drift error for mismatched target")

let () =
  Alcotest.run "test_contract_ts"
    [
      ( "contract_ts",
        [
          Alcotest.test_case "target string roundtrip" `Quick
            test_target_roundtrip;
          Alcotest.test_case "Vue default and explicit byte parity" `Quick
            test_vue_default_and_explicit_parity;
          Alcotest.test_case "React target emits framework-agnostic patch.ts"
            `Quick test_react_target_framework_agnostic;
        ] );
    ]
