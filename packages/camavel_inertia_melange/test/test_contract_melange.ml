(* MIT License. Node-executed Melange unit and property tests for
   Camavel_inertia_melange (Contract_melange, Patch.t, Int64, Page, Router, Form, App). *)

module Contract = Camavel_shared.Contract
module Patch = Camavel_shared.Patch
module Ids = Camavel_shared.Ids
module Route = Camavel_shared.Route
module Cm = Camavel_inertia_melange.Contract_melange
module Page = Camavel_inertia_melange.Page
module Router = Camavel_inertia_melange.Router
module Form = Camavel_inertia_melange.Form
module App = Camavel_inertia_melange.App
module Dom_attrs = Camavel_inertia_melange.Dom_attrs

let assert_true msg cond = if not cond then failwith ("ASSERT FAILED: " ^ msg)

let has_own : Js.Json.t -> string -> bool =
  [%mel.raw
    {| function(o, k) { return o !== null && typeof o === "object" && Object.prototype.hasOwnProperty.call(o, k); } |}]

let make_js_bigint : string -> Js.Json.t =
  [%mel.raw {| function(s) { return BigInt(s); } |}]

let js_undefined : unit -> Js.Json.t =
  [%mel.raw {| function() { return undefined; } |}]

let parse_json_raw : string -> Js.Json.t =
  [%mel.raw {| function(s) { return JSON.parse(s); } |}]

let set_mock_page : Js.Json.t -> unit =
  [%mel.raw {| function(p) { globalThis.__camavelMock.page = p; } |}]

let reset_mock_hooks : unit -> unit =
  [%mel.raw
    {| function() { globalThis.__camavelMock.hookCursor = 0; globalThis.__camavelMock.hooks = []; globalThis.__camavelMock.visits = []; } |}]

let rewind_hook_cursor : unit -> unit =
  [%mel.raw {| function() { globalThis.__camavelMock.hookCursor = 0; } |}]

let visit_count : unit -> int =
  [%mel.raw {| function() { return globalThis.__camavelMock.visits.length; } |}]

let last_visit_url : unit -> string =
  [%mel.raw
    {| function() {
         var vs = globalThis.__camavelMock.visits;
         return vs[vs.length - 1].url;
       } |}]

let last_visit_method : unit -> string =
  [%mel.raw
    {| function() {
         var vs = globalThis.__camavelMock.visits;
         return vs[vs.length - 1].options.method;
       } |}]

let last_visit_error_bag : unit -> string =
  [%mel.raw
    {| function() {
         var vs = globalThis.__camavelMock.visits;
         return vs[vs.length - 1].options.errorBag || "";
       } |}]

let last_visit_data : unit -> Js.Json.t =
  [%mel.raw
    {| function() {
         var vs = globalThis.__camavelMock.visits;
         return vs[vs.length - 1].options.data;
       } |}]

let trigger_last_visit_start : unit -> unit =
  [%mel.raw
    {| function() {
         var vs = globalThis.__camavelMock.visits;
         var opts = vs[vs.length - 1].options;
         if (opts.onStart) opts.onStart();
       } |}]

let trigger_last_visit_error : Js.Json.t -> unit =
  [%mel.raw
    {| function(errs) {
         var vs = globalThis.__camavelMock.visits;
         var opts = vs[vs.length - 1].options;
         if (opts.onError) opts.onError(errs);
         if (opts.onFinish) opts.onFinish();
       } |}]

let trigger_last_visit_success : unit -> unit =
  [%mel.raw
    {| function() {
         var vs = globalThis.__camavelMock.visits;
         var opts = vs[vs.length - 1].options;
         if (opts.onSuccess) opts.onSuccess(globalThis.__camavelMock.page);
         if (opts.onFinish) opts.onFinish();
       } |}]

let element_testid : React.element -> string =
  [%mel.raw
    {| function(el) {
         return (el && el.props && typeof el.props["data-testid"] === "string")
           ? el.props["data-testid"] : "";
       } |}]

let element_text : React.element -> string =
  [%mel.raw
    {| function(el) {
         if (!el) return "";
         if (typeof el === "string") return el;
         if (el.props && typeof el.props.children === "string") return el.props.children;
         if (el.props && Array.isArray(el.props.children)) return el.props.children.join("");
         return "";
       } |}]

(* Branded 64-bit Int64 ID *)
module Seq_id = Ids.Make_int64_id (struct
  let brand = "SeqId"
  let allow_non_positive = false
end)

(* Custom codec *)
module Tag_code = struct
  type t = string

  let of_wire = function
    | Contract.Wire.String s when String.length s >= 2 && s.[0] = '#' -> Ok s
    | _ -> Error "Expected tag code starting with '#'"

  let to_wire s = Contract.Wire.String s
  let equal = String.equal
end

let tag_code_codec =
  Contract.custom ~name:"TagCode" ~ts_declaration:"type TagCode = string;"
    ~fixture:"tag_code.json" ~to_wire:Tag_code.to_wire ~of_wire:Tag_code.of_wire
    ~equal:Tag_code.equal

type status_dto = Draft | Published of { published_at : string }

let status_codec : status_dto Contract.t =
  Contract.variant ~name:"StatusDto" ~discriminator:"kind"
    [
      Contract.case ~tag:"draft" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Draft)
        ~project:(function Draft -> Some () | Published _ -> None);
      Contract.case ~tag:"published"
        ~fields:
          (Contract.Obj.make (fun published_at -> published_at)
          |> Contract.Obj.field "published_at" Contract.rfc3339_utc Fun.id)
        ~inject:(fun published_at -> Published { published_at })
        ~project:(function
          | Draft -> None | Published { published_at } -> Some published_at);
    ]

type record_dto = {
  id : Ids.Post_id.t;
  seq_id : Seq_id.t;
  title : string;
  active : bool;
  count : Ids.Int32_count.t;
  revision : int64;
  created_date : string;
  updated_at : string;
  subtitle : string option;
  tags : Tag_code.t list;
  status : status_dto;
}

let record_codec : record_dto Contract.t =
  Contract.object_ ~name:"RecordDto"
    (Contract.Obj.make
       (fun
         id
         seq_id
         title
         active
         count
         revision
         created_date
         updated_at
         subtitle
         tags
         status
       ->
         {
           id;
           seq_id;
           title;
           active;
           count;
           revision;
           created_date;
           updated_at;
           subtitle;
           tags;
           status;
         })
    |> Contract.Obj.field "id"
         (Contract.id (module Ids.Post_id))
         (fun r -> r.id)
    |> Contract.Obj.field "seq_id"
         (Contract.id (module Seq_id))
         (fun r -> r.seq_id)
    |> Contract.Obj.field "title" Contract.string (fun r -> r.title)
    |> Contract.Obj.field "active" Contract.bool (fun r -> r.active)
    |> Contract.Obj.field "count" Contract.int32_count (fun r -> r.count)
    |> Contract.Obj.field "revision" Contract.int64_bigint (fun r -> r.revision)
    |> Contract.Obj.field "created_date" Contract.iso_date (fun r ->
        r.created_date)
    |> Contract.Obj.field "updated_at" Contract.rfc3339_utc (fun r ->
        r.updated_at)
    |> Contract.Obj.field "subtitle" (Contract.option Contract.string) (fun r ->
        r.subtitle)
    |> Contract.Obj.field "tags" (Contract.list tag_code_codec) (fun r ->
        r.tags)
    |> Contract.Obj.field "status" status_codec (fun r -> r.status))

type patch_dto = {
  title : string Patch.t;
  subtitle : string Patch.t;
  body : string Patch.t;
  version : Ids.Int32_count.t;
}

let patch_codec : patch_dto Contract.t =
  Contract.object_ ~name:"PatchDto"
    (Contract.Obj.make (fun title subtitle body version ->
         { title; subtitle; body; version })
    |> Contract.Obj.patch_field "title" Contract.string (fun p -> p.title)
    |> Contract.Obj.patch_field "subtitle" Contract.string (fun p -> p.subtitle)
    |> Contract.Obj.patch_field "body" Contract.string (fun p -> p.body)
    |> Contract.Obj.field "version" Contract.int32_count (fun p -> p.version))

let test_int64_edge_cases () =
  let edges =
    [
      Int64.min_int;
      Int64.max_int;
      0L;
      1L;
      -1L;
      9007199254740991L;
      9007199254740992L;
      9007199254740993L;
      -9007199254740993L;
    ]
  in
  List.iter
    (fun n ->
      let encoded = Cm.encode Contract.int64_bigint n in
      assert_true "encoded has $bigint" (has_own encoded "$bigint");
      let d1 = Result.get_ok (Cm.decode Contract.int64_bigint encoded) in
      assert_true "wire $bigint round-trip" (Int64.equal n d1);
      let native_bi = make_js_bigint (Int64.to_string n) in
      let d2 = Result.get_ok (Cm.decode Contract.int64_bigint native_bi) in
      assert_true "native JS BigInt decode" (Int64.equal n d2);
      let str_val = Js.Json.string (Int64.to_string n) in
      let d3 = Result.get_ok (Cm.decode Contract.int64_bigint str_val) in
      assert_true "decimal string decode" (Int64.equal n d3))
    edges;
  (* Reject bare IEEE-754 numbers and malformed strings *)
  assert_true "reject bare JS number 42"
    (Result.is_error (Cm.decode Contract.int64_bigint (Js.Json.number 42.0)));
  assert_true "reject bare JS number 9007199254740993"
    (Result.is_error
       (Cm.decode Contract.int64_bigint (Js.Json.number 9007199254740993.0)));
  assert_true "reject overflow JS BigInt"
    (Result.is_error
       (Cm.decode Contract.int64_bigint (make_js_bigint "9223372036854775808")));
  assert_true "reject leading-zero string"
    (Result.is_error (Cm.decode Contract.int64_bigint (Js.Json.string "007")));
  (* Branded Int64 IDs *)
  let seq = Result.get_ok (Seq_id.of_int64 9007199254740993L) in
  let seq_codec = Contract.id (module Seq_id) in
  let seq_json = Cm.encode seq_codec seq in
  assert_true "Seq_id encodes as decimal string"
    (Option.equal String.equal
       (Js.Json.decodeString seq_json)
       (Some "9007199254740993"));
  let seq_back = Result.get_ok (Cm.decode seq_codec seq_json) in
  assert_true "Seq_id round-trip" (Seq_id.equal seq seq_back);
  assert_true "Seq_id rejects bare number"
    (Result.is_error (Cm.decode seq_codec (Js.Json.number 123.0)))

let test_dates_and_int32 () =
  assert_true "leap day 2024-02-29 valid"
    (Result.is_ok (Cm.decode Contract.iso_date (Js.Json.string "2024-02-29")));
  assert_true "non-leap 2025-02-29 invalid"
    (Result.is_error
       (Cm.decode Contract.iso_date (Js.Json.string "2025-02-29")));
  assert_true "2000-02-29 valid"
    (Result.is_ok (Cm.decode Contract.iso_date (Js.Json.string "2000-02-29")));
  assert_true "1900-02-29 invalid"
    (Result.is_error
       (Cm.decode Contract.iso_date (Js.Json.string "1900-02-29")));
  assert_true "RFC3339 Z valid"
    (Result.is_ok
       (Cm.decode Contract.rfc3339_utc
          (Js.Json.string "2026-12-06T12:30:45.123Z")));
  assert_true "RFC3339 non-Z rejected"
    (Result.is_error
       (Cm.decode Contract.rfc3339_utc
          (Js.Json.string "2026-12-06T12:30:45+00:00")));
  assert_true "Int32 rejects float"
    (Result.is_error (Cm.decode Contract.int32_count (Js.Json.number 1.5)));
  assert_true "Int32 rejects overflow"
    (Result.is_error
       (Cm.decode Contract.int32_count (Js.Json.number 2147483648.0)));
  let max32 = Result.get_ok (Ids.Int32_count.of_int32 Int32.max_int) in
  let min32 = Result.get_ok (Ids.Int32_count.of_int32 Int32.min_int) in
  assert_true "Int32 max round-trip"
    (Ids.Int32_count.equal max32
       (Result.get_ok
          (Cm.decode Contract.int32_count
             (Cm.encode Contract.int32_count max32))));
  assert_true "Int32 min round-trip"
    (Ids.Int32_count.equal min32
       (Result.get_ok
          (Cm.decode Contract.int32_count
             (Cm.encode Contract.int32_count min32))))

let test_patch_semantics_and_error_accumulation () =
  let v1 = Result.get_ok (Ids.Int32_count.of_int 1) in
  let input : patch_dto =
    {
      title = Patch.Keep;
      subtitle = Patch.Clear;
      body = Patch.Set "Updated body";
      version = v1;
    }
  in
  let encoded = Cm.encode patch_codec input in
  assert_true "Keep omits key (hasOwnProperty = false)"
    (not (has_own encoded "title"));
  assert_true "Clear includes key (hasOwnProperty = true)"
    (has_own encoded "subtitle");
  assert_true "Set includes key" (has_own encoded "body");
  let dict = Option.get (Js.Json.decodeObject encoded) in
  assert_true "Clear emits null"
    (match Js.Json.classify (Option.get (Js.Dict.get dict "subtitle")) with
    | Js.Json.JSONNull -> true
    | _ -> false);
  assert_true "Set emits encoded string"
    (Option.equal String.equal
       (Js.Json.decodeString (Option.get (Js.Dict.get dict "body")))
       (Some "Updated body"));
  let decoded = Result.get_ok (Cm.decode patch_codec encoded) in
  assert_true "decoded title is Keep"
    (Patch.equal String.equal decoded.title Patch.Keep);
  assert_true "decoded subtitle is Clear"
    (Patch.equal String.equal decoded.subtitle Patch.Clear);
  assert_true "decoded body is Set"
    (Patch.equal String.equal decoded.body (Patch.Set "Updated body"));
  assert_true "decoded version matches"
    (Ids.Int32_count.equal decoded.version v1);
  (* Undefined key decodes to Keep *)
  let undef_dict = Js.Dict.empty () in
  Js.Dict.set undef_dict "title" (js_undefined ());
  Js.Dict.set undef_dict "subtitle" Js.Json.null;
  Js.Dict.set undef_dict "version" (Js.Json.number 2.0);
  let decoded2 =
    Result.get_ok (Cm.decode patch_codec (Js.Json.object_ undef_dict))
  in
  assert_true "undefined title decodes to Keep"
    (Patch.equal String.equal decoded2.title Patch.Keep);
  assert_true "null subtitle decodes to Clear"
    (Patch.equal String.equal decoded2.subtitle Patch.Clear);
  assert_true "absent body decodes to Keep"
    (Patch.equal String.equal decoded2.body Patch.Keep);
  (* Multi-field applicative error accumulation *)
  let bad_json =
    parse_json_raw {|{"title": 123, "body": false, "version": "not-an-int"}|}
  in
  match Cm.decode_detailed patch_codec bad_json with
  | Ok _ -> failwith "Expected multi-field decode failure"
  | Error errs ->
      assert_true
        ("accumulated 3 errors, got " ^ string_of_int (List.length errs))
        (List.length errs = 3);
      let paths = List.map (fun (e : Cm.decode_error) -> e.path) errs in
      let has_path p = List.exists (List.equal String.equal p) paths in
      assert_true "includes title path" (has_path [ "title" ]);
      assert_true "includes body path" (has_path [ "body" ]);
      assert_true "includes version path" (has_path [ "version" ])

let test_500_randomized_vectors () =
  let state = ref 0x5EED1234L in
  let next_i64 () =
    (* Deterministic SplitMix64 PRNG so runs are reproducible across Node builds *)
    state := Int64.add !state 0x9E3779B97F4A7C15L;
    let z = !state in
    let z =
      Int64.mul
        (Int64.logxor z (Int64.shift_right_logical z 30))
        0xBF58476D1CE4E5B9L
    in
    let z =
      Int64.mul
        (Int64.logxor z (Int64.shift_right_logical z 27))
        0x94D049BB133111EBL
    in
    Int64.logxor z (Int64.shift_right_logical z 31)
  in
  let next_int bound =
    let raw = Int64.to_int (Int64.logand (next_i64 ()) 0x3FFFFFFFL) in
    raw mod bound
  in
  for i = 0 to 499 do
    let rev =
      match i mod 5 with
      | 0 -> Int64.add 9007199254740993L (Int64.of_int i)
      | 1 -> Int64.sub (-9007199254740993L) (Int64.of_int i)
      | _ -> next_i64 ()
    in
    let seq_num =
      let raw = Int64.logand (next_i64 ()) 0x7FFFFFFFFFFFFFFFL in
      if Int64.equal raw 0L then 1L else raw
    in
    let count_i32 = Int32.of_int (next_int 1_000_000 - 500_000) in
    let year = 2000 + next_int 30 in
    let month = 1 + next_int 12 in
    let day = 1 + next_int 28 in
    let iso_date = Printf.sprintf "%04d-%02d-%02d" year month day in
    let rfc_ts =
      Printf.sprintf "%sT%02d:%02d:%02dZ" iso_date (next_int 24) (next_int 60)
        (next_int 60)
    in
    let rec_in : record_dto =
      {
        id = Result.get_ok (Ids.Post_id.of_string (Printf.sprintf "pst_%d" i));
        seq_id = Result.get_ok (Seq_id.of_int64 seq_num);
        title = Printf.sprintf "Post #%d </script>" i;
        active = i mod 2 = 0;
        count = Result.get_ok (Ids.Int32_count.of_int32 count_i32);
        revision = rev;
        created_date = iso_date;
        updated_at = rfc_ts;
        subtitle =
          (if i mod 3 = 0 then None else Some (Printf.sprintf "Sub %d" i));
        tags =
          (if i mod 4 = 0 then [] else [ Printf.sprintf "#t%d" i; "#ocaml" ]);
        status =
          (if i mod 2 = 0 then Draft else Published { published_at = rfc_ts });
      }
    in
    let encoded = Cm.encode record_codec rec_in in
    let reparsed = parse_json_raw (Js.Json.stringify encoded) in
    let decoded = Result.get_ok (Cm.decode record_codec reparsed) in
    assert_true "id eq" (Ids.Post_id.equal rec_in.id decoded.id);
    assert_true "seq_id eq" (Seq_id.equal rec_in.seq_id decoded.seq_id);
    assert_true "title eq" (String.equal rec_in.title decoded.title);
    assert_true "active eq" (Bool.equal rec_in.active decoded.active);
    assert_true "count eq" (Ids.Int32_count.equal rec_in.count decoded.count);
    assert_true "revision eq" (Int64.equal rec_in.revision decoded.revision);
    assert_true "iso_date eq"
      (String.equal rec_in.created_date decoded.created_date);
    assert_true "rfc3339 eq" (String.equal rec_in.updated_at decoded.updated_at);
    assert_true "subtitle eq"
      (Option.equal String.equal rec_in.subtitle decoded.subtitle);
    assert_true "tags eq" (List.equal String.equal rec_in.tags decoded.tags);
    let status_eq a b =
      match (a, b) with
      | Draft, Draft -> true
      | Published x, Published y -> String.equal x.published_at y.published_at
      | _ -> false
    in
    assert_true "status eq" (status_eq rec_in.status decoded.status)
  done

let test_page_app_and_form_bindings () =
  reset_mock_hooks ();
  let shared_auth_codec =
    Contract.object_ ~name:"SharedAuth"
      (Contract.Obj.make (fun email -> email)
      |> Contract.Obj.field "email" Contract.string Fun.id)
  in
  let simple_props_codec =
    Contract.object_ ~name:"SimpleProps"
      (Contract.Obj.make (fun title rev -> (title, rev))
      |> Contract.Obj.field "title" Contract.string fst
      |> Contract.Obj.field "rev" Contract.int64_bigint snd)
  in
  (* Valid page with native revived JS BigInt, flash, shared auth, and named error bag *)
  let valid_props_dict = Js.Dict.empty () in
  Js.Dict.set valid_props_dict "title" (Js.Json.string "Hello Melange");
  Js.Dict.set valid_props_dict "rev" (make_js_bigint "9007199254740993");
  Js.Dict.set valid_props_dict "auth"
    (parse_json_raw {|{"email": "ada@example.com"}|});
  Js.Dict.set valid_props_dict "errors"
    (parse_json_raw
       {|{"postEdit": {"title": "Title is too short"}, "default": {"slug": "Bad slug"}}|});
  let valid_page = Js.Dict.empty () in
  Js.Dict.set valid_page "component" (Js.Json.string "Posts/Edit");
  Js.Dict.set valid_page "url" (Js.Json.string "/posts/1/edit");
  Js.Dict.set valid_page "version" (Js.Json.string "sha256:v1");
  Js.Dict.set valid_page "props" (Js.Json.object_ valid_props_dict);
  Js.Dict.set valid_page "flash" (parse_json_raw {|{"success": "Post saved."}|});
  set_mock_page (Js.Json.object_ valid_page);

  let page =
    Result.get_ok (Camavel_inertia_melange.use_page simple_props_codec)
  in
  let title, rev = page.props in
  assert_true "use_page decoded title" (String.equal title "Hello Melange");
  assert_true "use_page decoded revived BigInt"
    (Int64.equal rev 9007199254740993L);
  assert_true "flash_string reads success"
    (Option.equal String.equal
       (Page.flash_string page "success")
       (Some "Post saved."));
  assert_true "flash_string missing key is None"
    (Option.is_none (Page.flash_string page "missing"));
  assert_true "named error bag postEdit"
    (Option.equal String.equal
       (Page.field_error ~bag:"postEdit" page "title")
       (Some "Title is too short"));
  assert_true "default error bag does not leak postEdit"
    (Option.is_none (Page.field_error page "title"));
  assert_true "default error bag reads slug"
    (Option.equal String.equal (Page.field_error page "slug") (Some "Bad slug"));
  let auth_email =
    Result.get_ok (Page.decode_shared page ~key:"auth" shared_auth_codec)
  in
  assert_true "decode_shared auth"
    (Option.equal String.equal auth_email (Some "ada@example.com"));

  (* App.page renders valid component and renders inertia-contract-error alert on invalid payload *)
  let entry =
    App.page ~name:"Posts/Edit" ~contract:simple_props_codec
      (fun ~props:(t, _) ~page:_ ->
        Dom_attrs.with_testid "valid-page"
          (ReactDOM.createDOMElementVariadic "div" [| React.string t |]))
  in
  let comp = App.component_of_entry entry in
  let ok_el = comp (Js.Json.object_ (Js.Dict.empty ())) in
  assert_true "App.page valid render testid"
    (String.equal (element_testid ok_el) "valid-page");

  let bad_page =
    parse_json_raw
      {|{"component":"Posts/Edit","url":"/posts/1/edit","version":"v1","props":{"title":999,"rev":123}}|}
  in
  set_mock_page bad_page;
  assert_true "use_page returns Error on invalid payload"
    (Result.is_error (Camavel_inertia_melange.use_page simple_props_codec));
  let err_el = comp (Js.Json.object_ (Js.Dict.empty ())) in
  assert_true "App.page invalid render emits inertia-contract-error"
    (String.equal (element_testid err_el) "inertia-contract-error");
  assert_true "App.page invalid render contains contract error message"
    (String.length (element_text err_el) > 0);
  (* Test Router.get and Link.route_href *)
  let sample_route =
    Route.make ~name:"posts.index" ~group:Route.Group.Web ~meth:Route.Method.GET
      ~access:Route.Auth.Authenticated (Route.Path.s "posts")
  in
  let href = Camavel_inertia_melange.Link.route_href sample_route () in
  assert_true "Link.route_href formats /posts" (String.equal href "/posts");
  Router.get ~preserve_scroll:true ~only:[ "posts" ] href;
  assert_true "Router.get recorded visit"
    (String.equal (last_visit_url ()) "/posts");
  assert_true "Router.get method is get"
    (String.equal (last_visit_method ()) "get");

  (* use_form state transitions: set_data, is_dirty, patch with Keep/Clear/Set, onError, clear_errors, onSuccess, reset *)
  reset_mock_hooks ();
  let v1 = Result.get_ok (Ids.Int32_count.of_int 1) in
  let initial : patch_dto =
    {
      title = Patch.Keep;
      subtitle = Patch.Keep;
      body = Patch.Keep;
      version = v1;
    }
  in
  let render_form () =
    rewind_hook_cursor ();
    Camavel_inertia_melange.use_form ~error_bag:"postEdit" ~contract:patch_codec
      ~initial ()
  in
  let f0 = render_form () in
  assert_true "initial not dirty" (not f0.is_dirty);
  assert_true "initial not processing" (not f0.processing);
  assert_true "initial no errors" (not f0.has_errors);
  assert_true "draft_string Keep"
    (String.equal (Form.draft_string ~current:"Orig" f0.data.title) "Orig");
  assert_true "draft_optional_string Keep None"
    (String.equal
       (Form.draft_optional_string ~current:None f0.data.subtitle)
       "");
  f0.set_data (fun d ->
      { d with subtitle = Patch.Clear; body = Patch.Set "New body" });
  let f1 = render_form () in
  assert_true "form becomes dirty after set_data" f1.is_dirty;
  assert_true "draft_optional_string Clear"
    (String.equal
       (Form.draft_optional_string ~current:(Some "Old") f1.data.subtitle)
       "");
  assert_true "draft_string Set"
    (String.equal (Form.draft_string ~current:"Orig" f1.data.body) "New body");
  f1.patch ~preserve_scroll:true ~preserve_state:true "/posts/1";
  assert_true "router.visit recorded 1 visit" (visit_count () = 1);
  assert_true "visit url" (String.equal (last_visit_url ()) "/posts/1");
  assert_true "visit method lowercase patch"
    (String.equal (last_visit_method ()) "patch");
  assert_true "visit errorBag postEdit"
    (String.equal (last_visit_error_bag ()) "postEdit");
  let sent = last_visit_data () in
  assert_true "sent patch omits Keep title" (not (has_own sent "title"));
  assert_true "sent patch includes Clear subtitle" (has_own sent "subtitle");
  assert_true "sent patch includes Set body" (has_own sent "body");

  trigger_last_visit_start ();
  let f2 = render_form () in
  assert_true "processing true onStart" f2.processing;

  trigger_last_visit_error (parse_json_raw {|{"body": "Body is too short"}|});
  let f3 = render_form () in
  assert_true "processing false after error+finish" (not f3.processing);
  assert_true "has_errors true" f3.has_errors;
  assert_true "field_error body"
    (Option.equal String.equal (f3.field_error "body")
       (Some "Body is too short"));

  f3.clear_errors ~fields:[ "body" ] ();
  let f4 = render_form () in
  assert_true "clear_errors removes body error" (not f4.has_errors);

  f4.patch "/posts/1";
  trigger_last_visit_start ();
  trigger_last_visit_success ();
  let f5 = render_form () in
  assert_true "recently_successful true onSuccess" f5.recently_successful;
  assert_true "processing false after success" (not f5.processing);

  f5.reset ();
  let f6 = render_form () in
  assert_true "reset restores clean state" (not f6.is_dirty);
  assert_true "reset clears recently_successful" (not f6.recently_successful)

let () =
  test_int64_edge_cases ();
  test_dates_and_int32 ();
  test_patch_semantics_and_error_accumulation ();
  test_500_randomized_vectors ();
  test_page_app_and_form_bindings ();
  Js.log "camavel_inertia_melange tests: PASS (all assertions + 500 vectors)"
