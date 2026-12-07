(* MIT License. Melange golden Inertia v3 wire fixture conformance runner. *)

module Contract = Camavel_shared.Contract
module Patch = Camavel_shared.Patch
module Ids = Camavel_shared.Ids
module Cm = Camavel_inertia_melange.Contract_melange
module Page = Camavel_inertia_melange.Page

let assert_true msg cond = if not cond then failwith ("ASSERT FAILED: " ^ msg)

let read_file_sync : string -> string =
  [%mel.raw
    {| function(p) { return process.getBuiltinModule("node:fs").readFileSync(p, "utf8"); } |}]

let file_exists_sync : string -> bool =
  [%mel.raw
    {| function(p) { return process.getBuiltinModule("node:fs").existsSync(p); } |}]

let parse_json_raw : string -> Js.Json.t =
  [%mel.raw {| function(s) { return JSON.parse(s); } |}]

let stringify_sorted : Js.Json.t -> string =
  [%mel.raw
    {| function(val) {
         function norm(x) {
           if (typeof x === "bigint") return { "$bigint": x.toString() };
           if (x === null || typeof x !== "object") return x;
           if (Array.isArray(x)) return x.map(norm);
           var out = {};
           Object.keys(x).sort().forEach(function(k) { out[k] = norm(x[k]); });
           return out;
         }
         return JSON.stringify(norm(val));
       } |}]

let revive_bigints : Js.Json.t -> Js.Json.t =
  [%mel.raw
    {| function(val) {
         function walk(x) {
           if (x === null || typeof x !== "object") return x;
           if (Array.isArray(x)) return x.map(walk);
           if (typeof x["$bigint"] === "string" && Object.keys(x).length === 1) {
             return BigInt(x["$bigint"]);
           }
           var out = {};
           Object.keys(x).forEach(function(k) { out[k] = walk(x[k]); });
           return out;
         }
         return walk(val);
       } |}]

let get_prop : Js.Json.t -> string -> Js.Json.t =
  [%mel.raw {| function(o, k) { return o ? o[k] : undefined; } |}]

let to_string_exn : Js.Json.t -> string =
  [%mel.raw
    {| function(v) { if (typeof v !== "string") throw new Error("expected string"); return v; } |}]

let to_array_exn : Js.Json.t -> Js.Json.t array =
  [%mel.raw
    {| function(v) { if (!Array.isArray(v)) throw new Error("expected array"); return v; } |}]

let set_mock_page : Js.Json.t -> unit =
  [%mel.raw {| function(p) { globalThis.__camavelMock.page = p; } |}]

let resolve_fixture_path name =
  let candidates =
    [
      "../../camavel_inertia/test/fixtures/protocol_v3/" ^ name;
      "packages/camavel_inertia/test/fixtures/protocol_v3/" ^ name;
    ]
  in
  match List.find_opt file_exists_sync candidates with
  | Some p -> p
  | None -> failwith ("Unable to locate golden fixture: " ^ name)

let load_cases fname =
  let raw = read_file_sync (resolve_fixture_path fname) in
  let doc = parse_json_raw raw in
  to_array_exn (get_prop doc "cases")

let find_case cases id =
  let found = ref None in
  Array.iter
    (fun c ->
      if String.equal (to_string_exn (get_prop c "id")) id then found := Some c)
    cases;
  match !found with
  | Some c -> c
  | None -> failwith ("Missing golden fixture case: " ^ id)

type bigint_edit_props = { title : string; seq : int64 }

let bigint_edit_contract : bigint_edit_props Contract.t =
  Contract.object_ ~name:"BigintEditProps"
    (Contract.Obj.make (fun title seq -> { title; seq })
    |> Contract.Obj.field "title" Contract.string (fun p -> p.title)
    |> Contract.Obj.field "seq" Contract.int64_bigint (fun p -> p.seq))

type bigint_bounds_props = {
  neg_beyond_safe : int64;
  max_int64 : int64;
  min_int64 : int64;
}

let bigint_bounds_contract : bigint_bounds_props Contract.t =
  Contract.object_ ~name:"BigintBoundsProps"
    (Contract.Obj.make (fun neg_beyond_safe max_int64 min_int64 ->
         { neg_beyond_safe; max_int64; min_int64 })
    |> Contract.Obj.field "negBeyondSafe" Contract.int64_bigint (fun p ->
        p.neg_beyond_safe)
    |> Contract.Obj.field "maxInt64" Contract.int64_bigint (fun p ->
        p.max_int64)
    |> Contract.Obj.field "minInt64" Contract.int64_bigint (fun p ->
        p.min_int64))

module Seq_id = Ids.Make_int64_id (struct
  let brand = "SeqId"
  let allow_non_positive = false
end)

type seq_id_props = { event_id : Seq_id.t; max_event_id : Seq_id.t }

let seq_id_contract : seq_id_props Contract.t =
  Contract.object_ ~name:"SeqIdProps"
    (Contract.Obj.make (fun event_id max_event_id -> { event_id; max_event_id })
    |> Contract.Obj.field "eventId"
         (Contract.id (module Seq_id))
         (fun p -> p.event_id)
    |> Contract.Obj.field "maxEventId"
         (Contract.id (module Seq_id))
         (fun p -> p.max_event_id))

type post_patch_input = {
  title : string Patch.t;
  subtitle : string Patch.t;
  body : string Patch.t;
  seq : int64 Patch.t;
}

let post_patch_contract : post_patch_input Contract.t =
  Contract.object_ ~name:"PostPatchInput"
    (Contract.Obj.make (fun title subtitle body seq ->
         { title; subtitle; body; seq })
    |> Contract.Obj.patch_field "title" Contract.string (fun p -> p.title)
    |> Contract.Obj.patch_field "subtitle" Contract.string (fun p -> p.subtitle)
    |> Contract.Obj.patch_field "body" Contract.string (fun p -> p.body)
    |> Contract.Obj.patch_field "seq" Contract.int64_bigint (fun p -> p.seq))

type auth_shared = { user : string }

let auth_shared_contract : auth_shared Contract.t =
  Contract.object_ ~name:"AuthShared"
    (Contract.Obj.make (fun user -> { user })
    |> Contract.Obj.field "user" Contract.string (fun a -> a.user))

type sample_props = { title : string; count : int32 }

let sample_contract : sample_props Contract.t =
  Contract.object_ ~name:"SampleProps"
    (Contract.Obj.make (fun title count ->
         { title; count = Ids.Int32_count.to_int32 count })
    |> Contract.Obj.field "title" Contract.string (fun p -> p.title)
    |> Contract.Obj.field "count" Contract.int32_count (fun p ->
        Result.get_ok (Ids.Int32_count.of_int32 p.count)))

let check_patch_state case_id field expected_obj actual_patch to_s =
  let st = to_string_exn (get_prop expected_obj "state") in
  match (st, actual_patch) with
  | "Keep", Patch.Keep -> ()
  | "Clear", Patch.Clear -> ()
  | "Set", Patch.Set v ->
      let exp = to_string_exn (get_prop expected_obj "value") in
      assert_true
        (case_id ^ " " ^ field ^ " Set value")
        (String.equal exp (to_s v))
  | _ -> failwith (case_id ^ ": Patch state mismatch on " ^ field)

let verify_patch_subcase case_id sub =
  let wire = get_prop sub "wirePayload" in
  let expected_states = get_prop sub "expectedStates" in
  let expected_canonical = get_prop sub "expectedCanonicalWire" in
  (* Test both raw JSON {"$bigint": ...} and revived native JS BigInt *)
  List.iter
    (fun (mode, payload) ->
      match Cm.decode post_patch_contract payload with
      | Error err -> failwith (case_id ^ " (" ^ mode ^ ") decode error: " ^ err)
      | Ok decoded ->
          check_patch_state case_id "title"
            (get_prop expected_states "title")
            decoded.title Fun.id;
          check_patch_state case_id "subtitle"
            (get_prop expected_states "subtitle")
            decoded.subtitle Fun.id;
          check_patch_state case_id "body"
            (get_prop expected_states "body")
            decoded.body Fun.id;
          check_patch_state case_id "seq"
            (get_prop expected_states "seq")
            decoded.seq Int64.to_string;
          let reencoded = Cm.encode post_patch_contract decoded in
          assert_true
            (case_id ^ " (" ^ mode ^ ") canonical wire equality")
            (String.equal
               (stringify_sorted expected_canonical)
               (stringify_sorted reencoded)))
    [ ("wire", wire); ("revived_bigint", revive_bigints wire) ]

let test_suite_07_bigint_and_patch () =
  let cases = load_cases "07_bigint_wire_and_patch_roundtrip.json" in
  (* PV3-07A *)
  let c07a = find_case cases "PV3-07A" in
  let page07a = get_prop c07a "expectedPageJson" in
  let props07a = get_prop page07a "props" in
  List.iter
    (fun payload ->
      match Cm.decode bigint_edit_contract payload with
      | Ok v ->
          assert_true "PV3-07A title" (String.equal v.title "Post");
          assert_true "PV3-07A seq 2^53+1"
            (Int64.equal v.seq 9_007_199_254_740_993L)
      | Error e -> failwith ("PV3-07A decode failed: " ^ e))
    [ props07a; revive_bigints props07a ];

  (* PV3-07B *)
  let c07b = find_case cases "PV3-07B" in
  let props07b = get_prop (get_prop c07b "expectedPageJson") "props" in
  List.iter
    (fun payload ->
      match Cm.decode bigint_bounds_contract payload with
      | Ok v ->
          assert_true "PV3-07B negBeyondSafe"
            (Int64.equal v.neg_beyond_safe (-9_007_199_254_740_993L));
          assert_true "PV3-07B maxInt64" (Int64.equal v.max_int64 Int64.max_int);
          assert_true "PV3-07B minInt64" (Int64.equal v.min_int64 Int64.min_int)
      | Error e -> failwith ("PV3-07B decode failed: " ^ e))
    [ props07b; revive_bigints props07b ];

  (* PV3-07C *)
  let c07c = find_case cases "PV3-07C" in
  let props07c = get_prop (get_prop c07c "expectedPageJson") "props" in
  (match Cm.decode seq_id_contract props07c with
  | Ok v ->
      assert_true "PV3-07C eventId"
        (Int64.equal (Seq_id.to_int64 v.event_id) 9_007_199_254_740_993L);
      assert_true "PV3-07C maxEventId"
        (Int64.equal (Seq_id.to_int64 v.max_event_id) Int64.max_int)
  | Error e -> failwith ("PV3-07C decode failed: " ^ e));
  let invalids = to_array_exn (get_prop c07c "invalidIds") in
  Array.iter
    (fun raw ->
      let s = to_string_exn raw in
      assert_true ("PV3-07C reject " ^ s) (Result.is_error (Seq_id.of_string s)))
    invalids;

  (* PV3-07D *)
  let c07d = find_case cases "PV3-07D" in
  verify_patch_subcase "PV3-07D" c07d;

  (* PV3-07E *)
  let c07e = find_case cases "PV3-07E" in
  let subs = to_array_exn (get_prop c07e "subcases") in
  Array.iter
    (fun sub ->
      let lbl = to_string_exn (get_prop sub "label") in
      verify_patch_subcase ("PV3-07E/" ^ lbl) sub)
    subs

let opt_str_eq = Option.equal String.equal

let test_suite_02_and_06_page_consumption () =
  let cases02 = load_cases "02_xhr_inertia_json_and_shared_flash.json" in
  let c02b = find_case cases02 "PV3-02B" in
  set_mock_page (get_prop c02b "expectedPageJson");
  let page02b = Camavel_inertia_melange.use_page_exn sample_contract in
  assert_true "PV3-02B flash success"
    (opt_str_eq (Page.flash_string page02b "success") (Some "Post published."));
  assert_true "PV3-02B flash info"
    (opt_str_eq
       (Page.flash_string page02b "info")
       (Some "Subscribers notified."));
  (match Page.decode_shared page02b ~key:"auth" auth_shared_contract with
  | Ok (Some a) ->
      assert_true "PV3-02B shared auth user"
        (String.equal a.user "ada@example.com")
  | _ -> failwith "PV3-02B decode_shared auth failed");

  let cases06 = load_cases "06_scoped_error_bags_and_validation.json" in
  let c06a = find_case cases06 "PV3-06A" in
  set_mock_page (get_prop c06a "expectedPageJson");
  let page06a = Camavel_inertia_melange.use_page_exn sample_contract in
  assert_true "PV3-06A default title error"
    (opt_str_eq (Page.field_error page06a "title") (Some "Title is required."));
  assert_true "PV3-06A default slug error"
    (opt_str_eq
       (Page.field_error page06a "slug")
       (Some "Slug is already taken."));

  let c06b = find_case cases06 "PV3-06B" in
  set_mock_page (get_prop c06b "expectedPageJson");
  let page06b = Camavel_inertia_melange.use_page_exn sample_contract in
  assert_true "PV3-06B named attachmentUpload error"
    (opt_str_eq
       (Page.field_error ~bag:"attachmentUpload" page06b "file")
       (Some "Unsupported file type."));

  let c06c = find_case cases06 "PV3-06C" in
  set_mock_page (get_prop c06c "expectedPageJson");
  let page06c = Camavel_inertia_melange.use_page_exn sample_contract in
  assert_true "PV3-06C multi-bag postEdit error"
    (opt_str_eq
       (Page.field_error ~bag:"postEdit" page06c "version")
       (Some "Stale revision."))

let get_last_reload : unit -> Js.Json.t =
  [%mel.raw
    {| function() {
         var rs = globalThis.__camavelMock.reloads;
         return rs[rs.length - 1];
       } |}]

let element_prop : React.element -> string -> Js.Json.t =
  [%mel.raw
    {| function(el, k) { return el && el.props ? el.props[k] : undefined; } |}]

let test_suite_09_to_12_v3_extensions () =
  (* PV3-10A: deferredProps accessors *)
  let cases10 = load_cases "10_deferred_merged_scroll_props.json" in
  let c10a = find_case cases10 "PV3-10A" in
  set_mock_page (get_prop c10a "expectedPageJson");
  let raw10a = Camavel_inertia_melange.use_page_raw () in
  let deferred = Page.deferred_props_raw raw10a in
  let str_list_eq = List.equal String.equal in
  let opt_str_list_eq = Option.equal str_list_eq in
  assert_true "PV3-10A deferred default group"
    (opt_str_list_eq
       (List.assoc_opt "default" deferred)
       (Some [ "recentComments" ]));
  assert_true "PV3-10A deferred analytics group"
    (opt_str_list_eq
       (List.assoc_opt "analytics" deferred)
       (Some [ "metrics"; "revenue" ]));

  (* PV3-10C: mergeProps and deepMergeProps *)
  let c10c = find_case cases10 "PV3-10C" in
  let subs10c = to_array_exn (get_prop c10c "subcases") in
  set_mock_page (get_prop subs10c.(0) "expectedPageJson");
  let raw10c = Camavel_inertia_melange.use_page_raw () in
  assert_true "PV3-10C mergeProps"
    (str_list_eq (Page.merge_props_raw raw10c) [ "feed" ]);
  assert_true "PV3-10C deepMergeProps"
    (str_list_eq (Page.deep_merge_props_raw raw10c) [ "filters" ]);

  (* PV3-10D: scrollProps *)
  let c10d = find_case cases10 "PV3-10D" in
  let subs10d = to_array_exn (get_prop c10d "subcases") in
  set_mock_page (get_prop subs10d.(0) "expectedPageJson");
  let raw10d = Camavel_inertia_melange.use_page_raw () in
  assert_true "PV3-10D scrollProps present"
    (Option.is_some (Page.scroll_props_raw raw10d));

  (* PV3-11A, PV3-11C, PV3-11D: encryptHistory and clearHistory *)
  let cases11 = load_cases "11_history_encryption_flags.json" in
  let c11a = find_case cases11 "PV3-11A" in
  set_mock_page (get_prop c11a "expectedPageJson");
  let raw11a = Camavel_inertia_melange.use_page_raw () in
  assert_true "PV3-11A encryptHistory=true" (Page.encrypt_history_raw raw11a);
  assert_true "PV3-11A clearHistory=false" (not (Page.clear_history_raw raw11a));

  let c11c = find_case cases11 "PV3-11C" in
  set_mock_page (get_prop c11c "expectedPageJson");
  let raw11c = Camavel_inertia_melange.use_page_raw () in
  assert_true "PV3-11C encryptHistory=true" (Page.encrypt_history_raw raw11c);
  assert_true "PV3-11C clearHistory=true" (Page.clear_history_raw raw11c);

  let c11d = find_case cases11 "PV3-11D" in
  set_mock_page (get_prop c11d "expectedSecondPageJson");
  let raw11d2 = Camavel_inertia_melange.use_page_raw () in
  assert_true "PV3-11D second render clearHistory popped"
    (not (Page.clear_history_raw raw11d2));

  (* Router.reload encodes reset, only, preserveScroll *)
  Camavel_inertia_melange.Router.reload ~only:[ "feed" ] ~reset:[ "feed" ]
    ~preserve_scroll:true ();
  let reload_opts = get_last_reload () in
  assert_true "Router.reload reset encoded"
    (String.equal
       (stringify_sorted (get_prop reload_opts "reset"))
       "[\"feed\"]");

  (* Deferred component encodes single string vs multi-key array *)
  let el_single =
    Camavel_inertia_melange.Deferred.make
      (Camavel_inertia_melange.Deferred.makeProps ~data:[ "metrics" ]
         ~fallback:(React.string "Loading...")
         ~children:(React.string "Ready") ())
  in
  assert_true "Deferred single data string"
    (String.equal (to_string_exn (element_prop el_single "data")) "metrics");
  let el_multi =
    Camavel_inertia_melange.Deferred.make
      (Camavel_inertia_melange.Deferred.makeProps ~data:[ "metrics"; "revenue" ]
         ~fallback:(React.string "Loading...")
         ~children:(React.string "Ready") ())
  in
  assert_true "Deferred multi data array"
    (String.equal
       (stringify_sorted (element_prop el_multi "data"))
       "[\"metrics\",\"revenue\"]")

let () =
  test_suite_07_bigint_and_patch ();
  test_suite_02_and_06_page_consumption ();
  test_suite_09_to_12_v3_extensions ();
  Js.log "test_protocol_v3_melange: all golden protocol v3 assertions passed."
