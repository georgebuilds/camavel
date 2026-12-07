(* MIT License. Executable server test runner for golden Inertia v3 wire fixtures. *)

module Inertia = Camavel_inertia
module Http = Camavel_http
module Contract = Camavel_shared.Contract
module Patch = Camavel_shared.Patch
module Ids = Camavel_shared.Ids
module Route = Camavel_shared.Route
module J = Yojson.Safe
module U = Yojson.Safe.Util

let resolve_fixtures_dir () =
  let candidates =
    [
      "fixtures/protocol_v3";
      "packages/camavel_inertia/test/fixtures/protocol_v3";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some dir -> dir
  | None ->
      Alcotest.fail
        "Could not locate fixtures/protocol_v3 directory from current working \
         directory"

let read_file_all path = In_channel.with_open_bin path In_channel.input_all

let contains_substring ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec scan i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else scan (i + 1)
  in
  nlen = 0 || scan 0

let count_substring ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  if nlen = 0 then 0
  else
    let rec scan i acc =
      if i + nlen > hlen then acc
      else if String.sub haystack i nlen = needle then scan (i + nlen) (acc + 1)
      else scan (i + 1) acc
    in
    scan 0 0

let extract_script_page_json ~app_id html =
  let marker =
    Printf.sprintf "<script type=\"application/json\" data-page=\"%s\">" app_id
  in
  let mlen = String.length marker in
  let hlen = String.length html in
  let rec find i =
    if i + mlen > hlen then None
    else if String.sub html i mlen = marker then Some (i + mlen)
    else find (i + 1)
  in
  match find 0 with
  | None -> None
  | Some start ->
      let closing = "</script>" in
      let clen = String.length closing in
      let rec find_end j =
        if j + clen > hlen then None
        else if String.sub html j clen = closing then
          Some (String.sub html start (j - start))
        else find_end (j + 1)
      in
      find_end start

let rec json_equal (a : J.t) (b : J.t) : bool =
  match (a, b) with
  | `Null, `Null -> true
  | `Bool x, `Bool y -> x = y
  | `Int x, `Int y -> x = y
  | `Intlit x, `Intlit y -> String.equal x y
  | `Float x, `Float y -> Float.equal x y
  | `String x, `String y -> String.equal x y
  | `List xs, `List ys ->
      List.length xs = List.length ys && List.for_all2 json_equal xs ys
  | `Assoc xs, `Assoc ys ->
      let sort_pairs ps =
        List.sort (fun (k1, _) (k2, _) -> String.compare k1 k2) ps
      in
      let sx = sort_pairs xs and sy = sort_pairs ys in
      List.length sx = List.length sy
      && List.for_all2
           (fun (k1, v1) (k2, v2) -> String.equal k1 k2 && json_equal v1 v2)
           sx sy
  | _ -> false

let check_json msg ~expected ~actual =
  if not (json_equal expected actual) then
    Alcotest.failf "%s\nExpected: %s\nActual:   %s" msg
      (J.pretty_to_string expected)
      (J.pretty_to_string actual)

let method_of_string = function
  | "GET" -> Route.Method.GET
  | "POST" -> Route.Method.POST
  | "PUT" -> Route.Method.PUT
  | "PATCH" -> Route.Method.PATCH
  | "DELETE" -> Route.Method.DELETE
  | "QUERY" -> Route.Method.QUERY
  | "HEAD" -> Route.Method.HEAD
  | "OPTIONS" -> Route.Method.OPTIONS
  | other -> Alcotest.failf "Unsupported HTTP method in fixture: %s" other

let string_assoc_of_json json =
  U.to_assoc json |> List.map (fun (k, v) -> (k, U.to_string v))

let make_request_of_json req_json =
  let meth = U.member "method" req_json |> U.to_string |> method_of_string in
  let target = U.member "target" req_json |> U.to_string in
  let headers =
    match U.member "headers" req_json with
    | `Null -> []
    | h -> string_assoc_of_json h
  in
  let body =
    match U.member "body" req_json with
    | `Null -> None
    | `String s -> Some s
    | json -> Some (J.to_string json)
  in
  Http.Request.make_test ~headers ?body meth target

let make_session_with_seed stdenv seed_opt =
  let store = Http.Session.Store.in_memory () in
  let session = store.load_or_create ~clock:stdenv#clock ~cookie_value:None in
  (match seed_opt with
  | None | Some `Null -> ()
  | Some seed -> (
      (match U.member "flash" seed with
      | `Assoc pairs ->
          List.iter
            (fun (k, v) -> Http.Session.put_flash session ~key:k v)
            pairs
      | _ -> ());
      match U.member "errors" seed with
      | `Assoc bags ->
          List.iter
            (fun (bag, bag_val) ->
              let pairs =
                U.to_assoc bag_val
                |> List.map (fun (field, msgs_json) ->
                    (field, U.to_list msgs_json |> List.map U.to_string))
              in
              let fe = Http.Field_errors.of_assoc pairs in
              Http.Session.put_errors session ~bag fe)
            bags
      | _ -> ()));
  session

let make_config_of_json cfg_json =
  let app_id =
    match U.member "appId" cfg_json with `String s -> s | _ -> "app"
  in
  let asset_version = U.member "assetVersion" cfg_json |> U.to_string in
  let entry_js =
    match U.member "entryJs" cfg_json with
    | `String s -> s
    | _ -> "/build/assets/app.js"
  in
  let entry_css =
    match U.member "entryCss" cfg_json with
    | `List xs -> List.map U.to_string xs
    | _ -> []
  in
  let dev_vite_origin =
    match U.member "devViteOrigin" cfg_json with
    | `String s -> Some s
    | _ -> None
  in
  let react_refresh =
    match U.member "reactRefresh" cfg_json with `Bool b -> b | _ -> false
  in
  let encrypt_history =
    match U.member "encryptHistory" cfg_json with `Bool b -> b | _ -> false
  in
  let shared_pairs =
    match U.member "sharedProps" cfg_json with `Assoc ps -> ps | _ -> []
  in
  let assets : Inertia.Vite.resolved_assets =
    { asset_version; entry_js; entry_css; dev_vite_origin }
  in
  Inertia.Config.make ~app_id ~react_refresh ~encrypt_history
    ~asset_version:(fun () -> asset_version)
    ~shared_props:(fun _req _session -> shared_pairs)
    assets

let check_response_meta case_id expected_resp resp =
  let expected_status = U.member "status" expected_resp |> U.to_int in
  Alcotest.(check int)
    (case_id ^ ": status") expected_status
    (Http.Response.status resp);
  (match U.member "headers" expected_resp with
  | `Assoc hdrs ->
      List.iter
        (fun (k, v) ->
          Alcotest.(check (option string))
            (Printf.sprintf "%s: header %s" case_id k)
            (Some (U.to_string v))
            (Http.Response.header resp k))
        hdrs
  | _ -> ());
  (match U.member "absentHeaders" expected_resp with
  | `List xs ->
      List.iter
        (fun h ->
          let name = U.to_string h in
          Alcotest.(check (option string))
            (Printf.sprintf "%s: absent header %s" case_id name)
            None
            (Http.Response.header resp name))
        xs
  | _ -> ());
  match U.member "body" expected_resp with
  | `String expected_body ->
      Alcotest.(check string)
        (case_id ^ ": body") expected_body
        (Http.Response.body_string resp)
  | _ -> ()

let check_absent_keys case_id keys json =
  let pairs = U.to_assoc json in
  List.iter
    (fun k ->
      Alcotest.(check bool)
        (Printf.sprintf "%s: absent top-level key %s" case_id k)
        false (List.mem_assoc k pairs))
    keys

(* Contract schemas shared across the protocol v3 fixture cases *)

type sample_props = { title : string; count : int32 }

let sample_contract : sample_props Contract.t =
  Contract.object_ ~name:"SampleProps"
    (Contract.Obj.make (fun title count ->
         { title; count = Ids.Int32_count.to_int32 count })
    |> Contract.Obj.field "title" Contract.string (fun p -> p.title)
    |> Contract.Obj.field "count" Contract.int32_count (fun p ->
        Result.get_ok (Ids.Int32_count.of_int32 p.count)))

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

let render_by_fixture ~config ~session ~req ~title ~shared ~lazy_props
    ?(props = []) ?encrypt_history ?clear_history ~component ~contract_fixture
    ~props_input () =
  match contract_fixture with
  | "sample_props" ->
      let spec = Inertia.Page.make ~component ~props:sample_contract in
      let value : sample_props =
        {
          title = U.member "title" props_input |> U.to_string;
          count = Int32.of_int (U.member "count" props_input |> U.to_int);
        }
      in
      Inertia.render ~config ~session ~req ~title ~shared ~lazy_props ~props
        ?encrypt_history ?clear_history spec value
  | "bigint_edit_props" ->
      let spec = Inertia.Page.make ~component ~props:bigint_edit_contract in
      let value : bigint_edit_props =
        {
          title = U.member "title" props_input |> U.to_string;
          seq = Int64.of_string (U.member "seq" props_input |> U.to_string);
        }
      in
      Inertia.render ~config ~session ~req ~title ~shared ~lazy_props ~props
        ?encrypt_history ?clear_history spec value
  | "bigint_bounds_props" ->
      let spec = Inertia.Page.make ~component ~props:bigint_bounds_contract in
      let value : bigint_bounds_props =
        {
          neg_beyond_safe =
            Int64.of_string (U.member "negBeyondSafe" props_input |> U.to_string);
          max_int64 =
            Int64.of_string (U.member "maxInt64" props_input |> U.to_string);
          min_int64 =
            Int64.of_string (U.member "minInt64" props_input |> U.to_string);
        }
      in
      Inertia.render ~config ~session ~req ~title ~shared ~lazy_props ~props
        ?encrypt_history ?clear_history spec value
  | "seq_id_props" ->
      let spec = Inertia.Page.make ~component ~props:seq_id_contract in
      let event_id =
        U.member "eventId" props_input
        |> U.to_string |> Seq_id.of_string |> Result.get_ok
      in
      let max_event_id =
        U.member "maxEventId" props_input
        |> U.to_string |> Seq_id.of_string |> Result.get_ok
      in
      Inertia.render ~config ~session ~req ~title ~shared ~lazy_props ~props
        ?encrypt_history ?clear_history spec { event_id; max_event_id }
  | other -> Alcotest.failf "Unknown contractFixture: %s" other

let build_lazy_with_counters case_json =
  match U.member "lazyProps" case_json with
  | `Assoc pairs ->
      let counters = List.map (fun (k, _) -> (k, ref 0)) pairs in
      let lazy_props =
        List.map
          (fun (k, v) ->
            let c = List.assoc k counters in
            ( k,
              fun () ->
                incr c;
                v ))
          pairs
      in
      (lazy_props, counters)
  | _ -> ([], [])

let check_lazy_counters case_id case_json counters =
  match U.member "expectedLazyCalls" case_json with
  | `Assoc expected ->
      List.iter
        (fun (k, exp_v) ->
          let actual =
            match List.assoc_opt k counters with
            | Some r -> !r
            | None -> Alcotest.failf "%s: missing lazy counter for %s" case_id k
          in
          Alcotest.(check int)
            (Printf.sprintf "%s: lazy call count for %s" case_id k)
            (U.to_int exp_v) actual)
        expected
  | _ -> ()

let verify_render_body case_id case_json resp =
  let body = Http.Response.body_string resp in
  match U.member "expectedHtml" case_json with
  | `Assoc _ as html_exp ->
      let app_id = U.member "appId" html_exp |> U.to_string in
      (match U.member "mustContain" html_exp with
      | `List xs ->
          List.iter
            (fun s ->
              let needle = U.to_string s in
              Alcotest.(check bool)
                (Printf.sprintf "%s: HTML must contain %S" case_id needle)
                true
                (contains_substring ~haystack:body ~needle))
            xs
      | _ -> ());
      (match U.member "mustNotContain" html_exp with
      | `List xs ->
          List.iter
            (fun s ->
              let needle = U.to_string s in
              Alcotest.(check bool)
                (Printf.sprintf "%s: HTML must omit %S" case_id needle)
                false
                (contains_substring ~haystack:body ~needle))
            xs
      | _ -> ());
      (match U.member "exactDataPageScriptCount" html_exp with
      | `Int expected_cnt ->
          let marker =
            Printf.sprintf "<script type=\"application/json\" data-page=\"%s\">"
              app_id
          in
          Alcotest.(check int)
            (case_id ^ ": exact data-page script count")
            expected_cnt
            (count_substring ~haystack:body ~needle:marker)
      | _ -> ());
      let raw_script =
        match extract_script_page_json ~app_id body with
        | Some s -> s
        | None ->
            Alcotest.failf
              "%s: missing <script type=\"application/json\" data-page=%S>"
              case_id app_id
      in
      if
        match U.member "checkSafeScriptJson" html_exp with
        | `Bool b -> b
        | _ -> true
      then
        Alcotest.(check bool)
          (case_id ^ ": Camavel_html.is_safe_script_json")
          true
          (Camavel_html.is_safe_script_json raw_script);
      let actual_page = J.from_string raw_script in
      let expected_page = U.member "expectedPageJson" case_json in
      check_json
        (case_id ^ ": HTML script page JSON")
        ~expected:expected_page ~actual:actual_page
  | _ -> (
      let actual_page = J.from_string body in
      let expected_page = U.member "expectedPageJson" case_json in
      check_json
        (case_id ^ ": XHR page JSON")
        ~expected:expected_page ~actual:actual_page;
      match U.member "absentPageKeys" case_json with
      | `List xs ->
          check_absent_keys case_id (List.map U.to_string xs) actual_page
      | _ -> ())

let check_patch_state case_id field_name expected_json patch_val value_to_string
    =
  let expected_state = U.member "state" expected_json |> U.to_string in
  match (expected_state, patch_val) with
  | "Keep", Patch.Keep -> ()
  | "Clear", Patch.Clear -> ()
  | "Set", Patch.Set v ->
      let expected_v = U.member "value" expected_json |> U.to_string in
      Alcotest.(check string)
        (Printf.sprintf "%s: Patch.Set %s" case_id field_name)
        expected_v (value_to_string v)
  | _ ->
      Alcotest.failf "%s: Patch state mismatch on field %s (expected %s)"
        case_id field_name expected_state

let run_patch_subcase case_id sub_json =
  let wire = U.member "wirePayload" sub_json in
  let decoded =
    match Http.Contract_yojson.decode post_patch_contract wire with
    | Ok v -> v
    | Error errs ->
        let msg =
          errs
          |> List.map (fun (e : Http.Contract_yojson.decode_error) ->
              String.concat "." e.path ^ ": " ^ e.message)
          |> String.concat "; "
        in
        Alcotest.failf "%s: Contract_yojson.decode failed: %s" case_id msg
  in
  let exp_states = U.member "expectedStates" sub_json in
  check_patch_state case_id "title"
    (U.member "title" exp_states)
    decoded.title Fun.id;
  check_patch_state case_id "subtitle"
    (U.member "subtitle" exp_states)
    decoded.subtitle Fun.id;
  check_patch_state case_id "body"
    (U.member "body" exp_states)
    decoded.body Fun.id;
  check_patch_state case_id "seq"
    (U.member "seq" exp_states)
    decoded.seq Int64.to_string;
  let reencoded = Http.Contract_yojson.encode post_patch_contract decoded in
  let expected_canonical = U.member "expectedCanonicalWire" sub_json in
  check_json
    (case_id ^ ": canonical wire roundtrip")
    ~expected:expected_canonical ~actual:reencoded

let execute_case stdenv case_json =
  let case_id = U.member "id" case_json |> U.to_string in
  let op = U.member "operation" case_json |> U.to_string in
  match op with
  | "render" ->
      let config = make_config_of_json (U.member "serverConfig" case_json) in
      let session =
        make_session_with_seed stdenv (Some (U.member "sessionSeed" case_json))
      in
      let req = make_request_of_json (U.member "request" case_json) in
      let title = U.member "title" case_json |> U.to_string in
      let component = U.member "component" case_json |> U.to_string in
      let contract_fixture =
        U.member "contractFixture" case_json |> U.to_string
      in
      let props_input = U.member "propsInput" case_json in
      let shared =
        match U.member "extraShared" case_json with `Assoc ps -> ps | _ -> []
      in
      let lazy_props, counters = build_lazy_with_counters case_json in
      let encrypt_history =
        match U.member "encryptHistoryOverride" case_json with
        | `Bool b -> Some b
        | _ -> None
      in
      let clear_history =
        match U.member "clearHistoryOverride" case_json with
        | `Bool b -> Some b
        | _ -> None
      in
      let resp =
        render_by_fixture ~config ~session ~req ~title ~shared ~lazy_props
          ?encrypt_history ?clear_history ~component ~contract_fixture
          ~props_input ()
      in
      check_response_meta case_id (U.member "expectedResponse" case_json) resp;
      verify_render_body case_id case_json resp;
      check_lazy_counters case_id case_json counters
  | "render_twice" -> (
      let config = make_config_of_json (U.member "serverConfig" case_json) in
      let session =
        make_session_with_seed stdenv (Some (U.member "sessionSeed" case_json))
      in
      let req = make_request_of_json (U.member "request" case_json) in
      let title = U.member "title" case_json |> U.to_string in
      let component = U.member "component" case_json |> U.to_string in
      let contract_fixture =
        U.member "contractFixture" case_json |> U.to_string
      in
      let props_input = U.member "propsInput" case_json in
      let resp1 =
        render_by_fixture ~config ~session ~req ~title ~shared:[] ~lazy_props:[]
          ~component ~contract_fixture ~props_input ()
      in
      check_response_meta (case_id ^ "#1")
        (U.member "expectedResponse" case_json)
        resp1;
      verify_render_body (case_id ^ "#1") case_json resp1;
      let resp2 =
        render_by_fixture ~config ~session ~req ~title ~shared:[] ~lazy_props:[]
          ~component ~contract_fixture ~props_input ()
      in
      check_response_meta (case_id ^ "#2")
        (U.member "expectedResponse" case_json)
        resp2;
      let actual2 = J.from_string (Http.Response.body_string resp2) in
      check_json
        (case_id ^ "#2: second render page JSON")
        ~expected:(U.member "expectedSecondPageJson" case_json)
        ~actual:actual2;
      match U.member "absentSecondPageKeys" case_json with
      | `List xs ->
          check_absent_keys (case_id ^ "#2") (List.map U.to_string xs) actual2
      | _ -> ())
  | "check_version" -> (
      let config = make_config_of_json (U.member "serverConfig" case_json) in
      let req = make_request_of_json (U.member "request" case_json) in
      match
        (U.member "expectedResponse" case_json, Inertia.check_version config req)
      with
      | `Null, None -> ()
      | `Null, Some resp ->
          Alcotest.failf "%s: expected None from check_version, got status %d"
            case_id
            (Http.Response.status resp)
      | (`Assoc _ as exp), Some resp -> check_response_meta case_id exp resp
      | `Assoc _, None ->
          Alcotest.failf "%s: expected Some 409 from check_version, got None"
            case_id
      | _ -> Alcotest.failf "%s: invalid expectedResponse" case_id)
  | "check_version_cases" ->
      let config = make_config_of_json (U.member "serverConfig" case_json) in
      let subcases = U.member "subcases" case_json |> U.to_list in
      List.iter
        (fun sub ->
          let label = U.member "label" sub |> U.to_string in
          let req = make_request_of_json (U.member "request" sub) in
          match
            (U.member "expectedResponse" sub, Inertia.check_version config req)
          with
          | `Null, None -> ()
          | (`Assoc _ as exp), Some resp ->
              check_response_meta (case_id ^ "/" ^ label) exp resp
          | _ ->
              Alcotest.failf "%s/%s: unexpected check_version result" case_id
                label)
        subcases
  | "location" ->
      let req = make_request_of_json (U.member "request" case_json) in
      let target = U.member "locationTarget" case_json |> U.to_string in
      let resp = Inertia.location ~req target in
      check_response_meta case_id (U.member "expectedResponse" case_json) resp
  | "redirect_matrix" ->
      let target_loc = U.member "locationTarget" case_json |> U.to_string in
      let subcases = U.member "subcases" case_json |> U.to_list in
      List.iter
        (fun sub ->
          let meth = U.member "method" sub |> U.to_string |> method_of_string in
          let target = U.member "target" sub |> U.to_string in
          let expected_status = U.member "expectedStatus" sub |> U.to_int in
          let expected_loc = U.member "expectedLocation" sub |> U.to_string in
          let req = Http.Request.make_test meth target in
          let resp = Inertia.redirect ~req ~location:target_loc in
          Alcotest.(check int)
            (Printf.sprintf "%s (%s): status" case_id
               (Route.Method.to_string meth))
            expected_status
            (Http.Response.status resp);
          Alcotest.(check (option string))
            (Printf.sprintf "%s (%s): Location" case_id
               (Route.Method.to_string meth))
            (Some expected_loc)
            (Http.Response.header resp "Location");
          Alcotest.(check string)
            (Printf.sprintf "%s (%s): empty body" case_id
               (Route.Method.to_string meth))
            ""
            (Http.Response.body_string resp))
        subcases;
      if
        match U.member "verifyRedirectTo" case_json with
        | `Bool b -> b
        | _ -> false
      then (
        let posts_route =
          Route.make ~name:"posts.index" ~group:Route.Group.Web
            ~meth:Route.Method.GET ~access:Route.Auth.Public
            (Route.Path.s "posts")
        in
        let r_get =
          Inertia.redirect_to
            ~req:(Http.Request.make_test GET "/old")
            posts_route ()
        in
        Alcotest.(check int)
          (case_id ^ ": redirect_to GET 302")
          302
          (Http.Response.status r_get);
        Alcotest.(check (option string))
          (case_id ^ ": redirect_to Location")
          (Some "/posts")
          (Http.Response.header r_get "Location");
        let r_patch =
          Inertia.redirect_to
            ~req:(Http.Request.make_test PATCH "/posts/1")
            posts_route ()
        in
        Alcotest.(check int)
          (case_id ^ ": redirect_to PATCH 303")
          303
          (Http.Response.status r_patch))
  | "redirect_with_errors_cases" ->
      let fallback = U.member "fallback" case_json |> U.to_string in
      let errs =
        U.member "errors" case_json
        |> U.to_assoc
        |> List.map (fun (k, v) -> (k, U.to_list v |> List.map U.to_string))
      in
      let subcases = U.member "subcases" case_json |> U.to_list in
      List.iter
        (fun sub ->
          let session = make_session_with_seed stdenv None in
          let label = U.member "label" sub |> U.to_string in
          let expect_hdr_reject =
            match U.member "expectedHeaderRejection" sub with
            | `Bool b -> b
            | _ -> false
          in
          if expect_hdr_reject then
            let rejected =
              try
                ignore (make_request_of_json (U.member "request" sub));
                false
              with Invalid_argument _ -> true
            in
            Alcotest.(check bool)
              (Printf.sprintf "%s/%s: header control char rejected" case_id
                 label)
              true rejected
          else
            let req = make_request_of_json (U.member "request" sub) in
            let expected_status = U.member "expectedStatus" sub |> U.to_int in
            let expected_loc = U.member "expectedLocation" sub |> U.to_string in
            let resp =
              Inertia.redirect_with_errors ~session ~req ~fallback errs
            in
            Alcotest.(check int)
              (Printf.sprintf "%s/%s: status" case_id label)
              expected_status
              (Http.Response.status resp);
            Alcotest.(check (option string))
              (Printf.sprintf "%s/%s: Location" case_id label)
              (Some expected_loc)
              (Http.Response.header resp "Location"))
        subcases
  | "redirect_with_errors_then_render" ->
      let config = make_config_of_json (U.member "serverConfig" case_json) in
      let session = make_session_with_seed stdenv None in
      let submit_req =
        make_request_of_json (U.member "submitRequest" case_json)
      in
      let fallback = U.member "fallback" case_json |> U.to_string in
      let errs =
        U.member "errors" case_json
        |> U.to_assoc
        |> List.map (fun (k, v) -> (k, U.to_list v |> List.map U.to_string))
      in
      let red =
        Inertia.redirect_with_errors ~session ~req:submit_req ~fallback errs
      in
      let exp_red = U.member "expectedRedirect" case_json in
      Alcotest.(check int)
        (case_id ^ ": redirect status")
        (U.member "status" exp_red |> U.to_int)
        (Http.Response.status red);
      Alcotest.(check (option string))
        (case_id ^ ": redirect Location")
        (Some (U.member "location" exp_red |> U.to_string))
        (Http.Response.header red "Location");
      let follow_req =
        make_request_of_json (U.member "followUpRequest" case_json)
      in
      let title = U.member "title" case_json |> U.to_string in
      let component = U.member "component" case_json |> U.to_string in
      let contract_fixture =
        U.member "contractFixture" case_json |> U.to_string
      in
      let props_input = U.member "propsInput" case_json in
      let resp1 =
        render_by_fixture ~config ~session ~req:follow_req ~title ~shared:[]
          ~lazy_props:[] ~component ~contract_fixture ~props_input ()
      in
      let page1 = J.from_string (Http.Response.body_string resp1) in
      check_json
        (case_id ^ ": follow-up page JSON")
        ~expected:(U.member "expectedPageJson" case_json)
        ~actual:page1;
      let resp2 =
        render_by_fixture ~config ~session ~req:follow_req ~title ~shared:[]
          ~lazy_props:[] ~component ~contract_fixture ~props_input ()
      in
      let page2 = J.from_string (Http.Response.body_string resp2) in
      check_json
        (case_id ^ ": errors popped on next render")
        ~expected:(U.member "expectedAfterPopErrors" case_json)
        ~actual:(U.member "props" page2 |> U.member "errors")
  | "render_multi_bag" ->
      let config = make_config_of_json (U.member "serverConfig" case_json) in
      let session =
        make_session_with_seed stdenv (Some (U.member "sessionSeed" case_json))
      in
      let req = make_request_of_json (U.member "request" case_json) in
      let title = U.member "title" case_json |> U.to_string in
      let component = U.member "component" case_json |> U.to_string in
      let contract_fixture =
        U.member "contractFixture" case_json |> U.to_string
      in
      let props_input = U.member "propsInput" case_json in
      let resp1 =
        render_by_fixture ~config ~session ~req ~title ~shared:[] ~lazy_props:[]
          ~component ~contract_fixture ~props_input ()
      in
      check_response_meta case_id (U.member "expectedResponse" case_json) resp1;
      verify_render_body case_id case_json resp1;
      let resp2 =
        render_by_fixture ~config ~session ~req ~title ~shared:[] ~lazy_props:[]
          ~component ~contract_fixture ~props_input ()
      in
      let page2 = J.from_string (Http.Response.body_string resp2) in
      check_json
        (case_id ^ ": multi-bag popped on next render")
        ~expected:(U.member "expectedAfterPopErrors" case_json)
        ~actual:(U.member "props" page2 |> U.member "errors")
  | "render_and_codec_bigint" ->
      let config = make_config_of_json (U.member "serverConfig" case_json) in
      let session =
        make_session_with_seed stdenv (Some (U.member "sessionSeed" case_json))
      in
      let req = make_request_of_json (U.member "request" case_json) in
      let title = U.member "title" case_json |> U.to_string in
      let component = U.member "component" case_json |> U.to_string in
      let contract_fixture =
        U.member "contractFixture" case_json |> U.to_string
      in
      let props_input = U.member "propsInput" case_json in
      let resp =
        render_by_fixture ~config ~session ~req ~title ~shared:[] ~lazy_props:[]
          ~component ~contract_fixture ~props_input ()
      in
      check_response_meta case_id (U.member "expectedResponse" case_json) resp;
      verify_render_body case_id case_json resp;
      let wire_props =
        J.from_string (Http.Response.body_string resp) |> U.member "props"
      in
      (match Http.Contract_yojson.decode bigint_bounds_contract wire_props with
      | Ok decoded ->
          Alcotest.(check int64)
            (case_id ^ ": negBeyondSafe")
            (-9_007_199_254_740_993L) decoded.neg_beyond_safe;
          Alcotest.(check int64)
            (case_id ^ ": maxInt64") Int64.max_int decoded.max_int64;
          Alcotest.(check int64)
            (case_id ^ ": minInt64") Int64.min_int decoded.min_int64
      | Error _ ->
          Alcotest.failf "%s: failed to decode bigint_bounds_contract" case_id);
      (* Also verify non-bigint contract omits bigIntegers and preserveBigIntegers *)
      let plain_resp =
        render_by_fixture ~config ~session ~req ~title:"Plain" ~shared:[]
          ~lazy_props:[] ~component:"Plain/Show"
          ~contract_fixture:"sample_props"
          ~props_input:
            (`Assoc [ ("title", `String "Plain"); ("count", `Int 1) ])
          ()
      in
      let plain_json = J.from_string (Http.Response.body_string plain_resp) in
      check_absent_keys (case_id ^ ": non-bigint")
        [ "bigIntegers"; "preserveBigIntegers" ]
        plain_json
  | "int64_id_roundtrip" ->
      let config = make_config_of_json (U.member "serverConfig" case_json) in
      let session =
        make_session_with_seed stdenv (Some (U.member "sessionSeed" case_json))
      in
      let req = make_request_of_json (U.member "request" case_json) in
      let title = U.member "title" case_json |> U.to_string in
      let component = U.member "component" case_json |> U.to_string in
      let contract_fixture =
        U.member "contractFixture" case_json |> U.to_string
      in
      let props_input = U.member "propsInput" case_json in
      let resp =
        render_by_fixture ~config ~session ~req ~title ~shared:[] ~lazy_props:[]
          ~component ~contract_fixture ~props_input ()
      in
      check_response_meta case_id (U.member "expectedResponse" case_json) resp;
      verify_render_body case_id case_json resp;
      let wire_props =
        J.from_string (Http.Response.body_string resp) |> U.member "props"
      in
      (match Http.Contract_yojson.decode seq_id_contract wire_props with
      | Ok decoded ->
          Alcotest.(check int64)
            (case_id ^ ": eventId int64")
            9_007_199_254_740_993L
            (Seq_id.to_int64 decoded.event_id);
          Alcotest.(check int64)
            (case_id ^ ": maxEventId int64")
            Int64.max_int
            (Seq_id.to_int64 decoded.max_event_id)
      | Error _ -> Alcotest.failf "%s: failed to decode seq_id_contract" case_id);
      let invalids =
        U.member "invalidIds" case_json |> U.to_list |> List.map U.to_string
      in
      List.iter
        (fun raw ->
          Alcotest.(check bool)
            (Printf.sprintf "%s: reject invalid int64 id %S" case_id raw)
            true
            (Result.is_error (Seq_id.of_string raw)))
        invalids
  | "patch_roundtrip" -> run_patch_subcase case_id case_json
  | "patch_roundtrip_batch" ->
      let subcases = U.member "subcases" case_json |> U.to_list in
      List.iter
        (fun sub ->
          let label = U.member "label" sub |> U.to_string in
          run_patch_subcase (case_id ^ "/" ^ label) sub)
        subcases
  | "render_non_inertia_variants" ->
      let config = make_config_of_json (U.member "serverConfig" case_json) in
      let title = U.member "title" case_json |> U.to_string in
      let component = U.member "component" case_json |> U.to_string in
      let contract_fixture =
        U.member "contractFixture" case_json |> U.to_string
      in
      let props_input = U.member "propsInput" case_json in
      let expected_status = U.member "expectedStatus" case_json |> U.to_int in
      let expected_ct =
        U.member "expectedContentType" case_json |> U.to_string
      in
      let expected_vary = U.member "expectedVary" case_json |> U.to_string in
      let values =
        U.member "headerValues" case_json |> U.to_list |> List.map U.to_string
      in
      List.iter
        (fun hv ->
          let session = make_session_with_seed stdenv None in
          let req =
            Http.Request.make_test ~headers:[ ("X-Inertia", hv) ] GET "/posts"
          in
          Alcotest.(check bool)
            (Printf.sprintf "%s (X-Inertia=%S): is_inertia_request false"
               case_id hv)
            false
            (Inertia.is_inertia_request req);
          let resp =
            render_by_fixture ~config ~session ~req ~title ~shared:[]
              ~lazy_props:[] ~component ~contract_fixture ~props_input ()
          in
          Alcotest.(check int)
            (Printf.sprintf "%s (X-Inertia=%S): status" case_id hv)
            expected_status
            (Http.Response.status resp);
          Alcotest.(check (option string))
            (Printf.sprintf "%s (X-Inertia=%S): Content-Type" case_id hv)
            (Some expected_ct)
            (Http.Response.header resp "Content-Type");
          Alcotest.(check (option string))
            (Printf.sprintf "%s (X-Inertia=%S): Vary" case_id hv)
            (Some expected_vary)
            (Http.Response.header resp "Vary");
          Alcotest.(check (option string))
            (Printf.sprintf "%s (X-Inertia=%S): X-Inertia absent" case_id hv)
            None
            (Http.Response.header resp "X-Inertia");
          let body = Http.Response.body_string resp in
          Alcotest.(check bool)
            (Printf.sprintf "%s (X-Inertia=%S): HTML root rendered" case_id hv)
            true
            (contains_substring ~haystack:body ~needle:"<div id=\"app\"></div>"))
        values
  | "precognition_validate" ->
      let req = make_request_of_json (U.member "request" case_json) in
      let side_effects = ref 0 in
      let body_str =
        match Http.Request.read_body ~max_bytes:65_536 req with
        | Ok s -> s
        | Error _ -> Alcotest.failf "%s: read_body failed" case_id
      in
      let payload = J.from_string body_str in
      let errs = ref Http.Field_errors.empty in
      let title_s =
        match U.member "title" payload with
        | `String s -> String.trim s
        | _ -> ""
      in
      if title_s = "" then
        errs := Http.Field_errors.add "title" "Title is required." !errs;
      let slug_s =
        match U.member "slug" payload with
        | `String s -> String.trim s
        | _ -> ""
      in
      let valid_slug s =
        String.length s > 0
        && String.for_all
             (fun c ->
               (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-')
             s
      in
      if not (valid_slug slug_s) then
        errs :=
          Http.Field_errors.add "slug" "Slug must be lowercase ASCII." !errs;
      let body_s =
        match U.member "body" payload with
        | `String s -> String.trim s
        | _ -> ""
      in
      if body_s = "" then
        errs := Http.Field_errors.add "body" "Body is required." !errs;
      let res =
        if Http.Field_errors.is_empty !errs then Ok () else Error !errs
      in
      let resp =
        if Inertia.Precognition.is_precognition_request req then
          Inertia.Precognition.respond ~req res
        else (
          incr side_effects;
          Http.Response.empty Http.Status.created)
      in
      check_response_meta case_id (U.member "expectedResponse" case_json) resp;
      (match U.member "expectedJsonBody" case_json with
      | `Assoc _ as exp_body ->
          check_json
            (case_id ^ ": 422 JSON body")
            ~expected:exp_body
            ~actual:(J.from_string (Http.Response.body_string resp))
      | _ -> ());
      Alcotest.(check int)
        (case_id ^ ": sideEffectCalls")
        (U.member "expectedSideEffectCalls" case_json |> U.to_int)
        !side_effects
  | "precognition_submit_and_authz" ->
      let subcases = U.member "subcases" case_json |> U.to_list in
      List.iter
        (fun sub ->
          let label = U.member "label" sub |> U.to_string in
          let authorized = U.member "authorized" sub |> U.to_bool in
          let req = make_request_of_json (U.member "request" sub) in
          let side_effects = ref 0 in
          let resp =
            if not authorized then
              let r403 =
                Http.Response.json Http.Status.forbidden
                  (`Assoc [ ("error", `String "forbidden") ])
              in
              if Inertia.Precognition.is_precognition_request req then
                Inertia.Precognition.mark_response r403
              else r403
            else if Inertia.Precognition.is_precognition_request req then
              Inertia.Precognition.respond ~req (Ok ())
            else (
              incr side_effects;
              Http.Response.empty Http.Status.created)
          in
          check_response_meta
            (case_id ^ "/" ^ label)
            (U.member "expectedResponse" sub)
            resp;
          Alcotest.(check int)
            (case_id ^ "/" ^ label ^ ": sideEffectCalls")
            (U.member "expectedSideEffectCalls" sub |> U.to_int)
            !side_effects)
        subcases
  | "render_props" | "render_props_batch" ->
      let build_v3_props sub_json =
        let counters = ref [] in
        let items =
          match U.member "v3Props" sub_json with `List xs -> xs | _ -> []
        in
        let built =
          List.map
            (fun item ->
              let key = U.member "key" item |> U.to_string in
              let kind = U.member "kind" item |> U.to_string in
              let value = U.member "value" item in
              let c = ref 0 in
              counters := (key, c) :: !counters;
              let match_on =
                match U.member "matchOn" item with
                | `List xs -> List.map U.to_string xs
                | _ -> []
              in
              let strategy =
                match U.member "strategy" item with
                | `String "prepend" -> Inertia.Prop.Prepend
                | _ -> Inertia.Prop.Append
              in
              let defer_group =
                match U.member "deferGroup" item with
                | `String g -> Some g
                | _ -> None
              in
              let prop =
                match kind with
                | "always" -> Inertia.Prop.always value
                | "optional" ->
                    Inertia.Prop.optional (fun () ->
                        incr c;
                        value)
                | "defer" ->
                    let group =
                      match U.member "group" item with
                      | `String g -> Some g
                      | _ -> None
                    in
                    Inertia.Prop.defer ?group (fun () ->
                        incr c;
                        value)
                | "merge" ->
                    Inertia.Prop.merge ~strategy ~match_on ?defer_group
                      (fun () ->
                        incr c;
                        value)
                | "merge_bigint_contract" ->
                    let v : bigint_edit_props =
                      {
                        title = U.member "title" value |> U.to_string;
                        seq =
                          Int64.of_string (U.member "seq" value |> U.to_string);
                      }
                    in
                    Inertia.Prop.merge_contract ~strategy ~match_on ?defer_group
                      bigint_edit_contract (fun () ->
                        incr c;
                        v)
                | "deep_merge" ->
                    Inertia.Prop.deep_merge ~match_on ?defer_group (fun () ->
                        incr c;
                        value)
                | "scroll" ->
                    let parse_scroll_page = function
                      | `Null -> None
                      | `Int n -> Some (Inertia.Prop.Int n)
                      | `String s -> Some (Inertia.Prop.Cursor s)
                      | _ -> None
                    in
                    let page_name = U.member "pageName" item |> U.to_string in
                    let previous_page =
                      parse_scroll_page (U.member "previousPage" item)
                    in
                    let next_page =
                      parse_scroll_page (U.member "nextPage" item)
                    in
                    let current_page =
                      parse_scroll_page (U.member "currentPage" item)
                    in
                    Inertia.Prop.scroll ~match_on ?defer_group
                      ~meta:(fun ~reset ->
                        {
                          Inertia.Prop.page_name;
                          previous_page;
                          next_page;
                          current_page;
                          reset;
                        })
                      (fun () ->
                        incr c;
                        value)
                | other ->
                    Alcotest.failf "%s: unknown v3Prop kind %s" case_id other
              in
              (key, prop))
            items
        in
        (built, !counters)
      in
      let run_one sub_id sub_json =
        let config = make_config_of_json (U.member "serverConfig" sub_json) in
        let session = make_session_with_seed stdenv None in
        let req = make_request_of_json (U.member "request" sub_json) in
        let title = U.member "title" sub_json |> U.to_string in
        let component = U.member "component" sub_json |> U.to_string in
        let contract_fixture =
          U.member "contractFixture" sub_json |> U.to_string
        in
        let props_input = U.member "propsInput" sub_json in
        let props, counters = build_v3_props sub_json in
        let resp =
          render_by_fixture ~config ~session ~req ~title ~shared:[]
            ~lazy_props:[] ~props ~component ~contract_fixture ~props_input ()
        in
        check_response_meta sub_id (U.member "expectedResponse" sub_json) resp;
        verify_render_body sub_id sub_json resp;
        match U.member "expectedPropCalls" sub_json with
        | `Assoc expected ->
            List.iter
              (fun (k, exp_v) ->
                let actual = !(List.assoc k counters) in
                Alcotest.(check int)
                  (Printf.sprintf "%s: prop call count for %s" sub_id k)
                  (U.to_int exp_v) actual)
              expected
        | _ -> ()
      in
      if String.equal op "render_props" then run_one case_id case_json
      else
        List.iter
          (fun sub ->
            let label = U.member "label" sub |> U.to_string in
            run_one (case_id ^ "/" ^ label) sub)
          (U.member "subcases" case_json |> U.to_list)
  | "render_history_both" ->
      let config = make_config_of_json (U.member "serverConfig" case_json) in
      let title = U.member "title" case_json |> U.to_string in
      let component = U.member "component" case_json |> U.to_string in
      let contract_fixture =
        U.member "contractFixture" case_json |> U.to_string
      in
      let props_input = U.member "propsInput" case_json in
      let target =
        U.member "request" case_json |> U.member "target" |> U.to_string
      in
      let expected_page = U.member "expectedPageJson" case_json in
      let absent =
        match U.member "absentPageKeys" case_json with
        | `List xs -> List.map U.to_string xs
        | _ -> []
      in
      (* HTML initial boot *)
      let s_html = make_session_with_seed stdenv None in
      let r_html =
        render_by_fixture ~config ~session:s_html
          ~req:(Http.Request.make_test GET target)
          ~title ~shared:[] ~lazy_props:[] ~component ~contract_fixture
          ~props_input ()
      in
      let raw_script =
        match
          extract_script_page_json ~app_id:config.app_id
            (Http.Response.body_string r_html)
        with
        | Some s -> s
        | None -> Alcotest.failf "%s: missing script JSON" case_id
      in
      let html_page = J.from_string raw_script in
      check_json (case_id ^ " (HTML)") ~expected:expected_page ~actual:html_page;
      check_absent_keys (case_id ^ " (HTML)") absent html_page;
      (* XHR JSON visit *)
      let s_xhr = make_session_with_seed stdenv None in
      let r_xhr =
        render_by_fixture ~config ~session:s_xhr
          ~req:
            (Http.Request.make_test
               ~headers:[ ("X-Inertia", "true") ]
               GET target)
          ~title ~shared:[] ~lazy_props:[] ~component ~contract_fixture
          ~props_input ()
      in
      let xhr_page = J.from_string (Http.Response.body_string r_xhr) in
      check_json (case_id ^ " (XHR)") ~expected:expected_page ~actual:xhr_page;
      check_absent_keys (case_id ^ " (XHR)") absent xhr_page
  | "render_history_overrides" ->
      List.iter
        (fun sub ->
          let label = U.member "label" sub |> U.to_string in
          let config = make_config_of_json (U.member "serverConfig" sub) in
          let session = make_session_with_seed stdenv None in
          let req = make_request_of_json (U.member "request" sub) in
          let title = U.member "title" sub |> U.to_string in
          let component = U.member "component" sub |> U.to_string in
          let contract_fixture =
            U.member "contractFixture" sub |> U.to_string
          in
          let props_input = U.member "propsInput" sub in
          let encrypt_history =
            match U.member "encryptHistoryOverride" sub with
            | `Bool b -> Some b
            | _ -> None
          in
          let resp =
            render_by_fixture ~config ~session ~req ~title ~shared:[]
              ~lazy_props:[] ?encrypt_history ~component ~contract_fixture
              ~props_input ()
          in
          verify_render_body (case_id ^ "/" ^ label) sub resp)
        (U.member "subcases" case_json |> U.to_list)
  | "logout_clear_history" -> (
      let config = make_config_of_json (U.member "serverConfig" case_json) in
      let session = make_session_with_seed stdenv None in
      let mw =
        Inertia.clear_history_on_logout ~session_of_req:(fun _ -> Some session)
      in
      let logout_handler =
        mw (fun req ->
            Http.Session.invalidate session;
            Inertia.redirect ~req ~location:"/login")
      in
      let r_logout = logout_handler (Http.Request.make_test POST "/logout") in
      Alcotest.(check int)
        (case_id ^ ": logout 302") 302
        (Http.Response.status r_logout);
      let req = make_request_of_json (U.member "request" case_json) in
      let title = U.member "title" case_json |> U.to_string in
      let component = U.member "component" case_json |> U.to_string in
      let contract_fixture =
        U.member "contractFixture" case_json |> U.to_string
      in
      let props_input = U.member "propsInput" case_json in
      let resp1 =
        render_by_fixture ~config ~session ~req ~title ~shared:[] ~lazy_props:[]
          ~component ~contract_fixture ~props_input ()
      in
      verify_render_body (case_id ^ "#1") case_json resp1;
      let resp2 =
        render_by_fixture ~config ~session ~req ~title ~shared:[] ~lazy_props:[]
          ~component ~contract_fixture ~props_input ()
      in
      let actual2 = J.from_string (Http.Response.body_string resp2) in
      check_json (case_id ^ "#2")
        ~expected:(U.member "expectedSecondPageJson" case_json)
        ~actual:actual2;
      match U.member "absentSecondPageKeys" case_json with
      | `List xs ->
          check_absent_keys (case_id ^ "#2") (List.map U.to_string xs) actual2
      | _ -> ())
  | "render_ssr" ->
      let ssr_calls = ref 0 in
      let base_cfg = make_config_of_json (U.member "serverConfig" case_json) in
      let ssr_mode = U.member "ssrMode" case_json |> U.to_string in
      let config =
        match ssr_mode with
        | "disabled" -> base_cfg
        | "ok" ->
            let ssr_resp = U.member "ssrResponse" case_json in
            let status = U.member "status" ssr_resp |> U.to_int in
            let payload =
              `Assoc
                [
                  ("head", U.member "head" ssr_resp);
                  ("body", U.member "body" ssr_resp);
                ]
              |> J.to_string
            in
            let ssr_cfg =
              Inertia.Ssr.make_with_dispatcher ~clock:stdenv#clock
                (fun _page_json ->
                  incr ssr_calls;
                  Ok (status, payload))
            in
            { base_cfg with ssr = Some ssr_cfg }
        | other -> Alcotest.failf "%s: unknown ssrMode %s" case_id other
      in
      let session = make_session_with_seed stdenv None in
      let req = make_request_of_json (U.member "request" case_json) in
      let title = U.member "title" case_json |> U.to_string in
      let component = U.member "component" case_json |> U.to_string in
      let contract_fixture =
        U.member "contractFixture" case_json |> U.to_string
      in
      let props_input = U.member "propsInput" case_json in
      let resp =
        render_by_fixture ~config ~session ~req ~title ~shared:[] ~lazy_props:[]
          ~component ~contract_fixture ~props_input ()
      in
      check_response_meta case_id (U.member "expectedResponse" case_json) resp;
      verify_render_body case_id case_json resp;
      Alcotest.(check int)
        (case_id ^ ": ssrCalls")
        (U.member "expectedSsrCalls" case_json |> U.to_int)
        !ssr_calls
  | "render_ssr_fallbacks" ->
      let base_cfg = make_config_of_json (U.member "serverConfig" case_json) in
      let req = make_request_of_json (U.member "request" case_json) in
      let title = U.member "title" case_json |> U.to_string in
      let component = U.member "component" case_json |> U.to_string in
      let contract_fixture =
        U.member "contractFixture" case_json |> U.to_string
      in
      let props_input = U.member "propsInput" case_json in
      let expected_page = U.member "expectedPageJson" case_json in
      let clock = stdenv#clock in
      List.iter
        (fun sub ->
          let label = U.member "label" sub |> U.to_string in
          let mode = U.member "mode" sub |> U.to_string in
          let exp_prefix = U.member "expectedReasonPrefix" sub |> U.to_string in
          let recorded = ref [] in
          let ssr_cfg =
            Inertia.Ssr.make_with_dispatcher ~clock ~timeout_ms:30
              ~failure_threshold:1 ~cooldown_ms:5_000
              ~on_fallback:(fun ev -> recorded := ev :: !recorded)
              (fun _ ->
                match mode with
                | "timeout" ->
                    Eio.Time.sleep clock 0.08;
                    Ok
                      ( 200,
                        "{\"head\":[],\"body\":\"<div \
                         id=\\\"app\\\">slow</div>\"}" )
                | "http_500" -> Ok (500, "err")
                | "malformed_body" ->
                    Ok (200, "{\"head\":[],\"body\":\"<section>bad</section>\"}")
                | "circuit_open" -> Ok (500, "trip")
                | other -> Alcotest.failf "%s: unknown mode %s" case_id other)
          in
          let config = { base_cfg with ssr = Some ssr_cfg } in
          let session = make_session_with_seed stdenv None in
          if String.equal mode "circuit_open" then
            ignore
              (render_by_fixture ~config ~session ~req ~title ~shared:[]
                 ~lazy_props:[] ~component ~contract_fixture ~props_input ());
          recorded := [];
          let resp =
            render_by_fixture ~config ~session ~req ~title ~shared:[]
              ~lazy_props:[] ~component ~contract_fixture ~props_input ()
          in
          Alcotest.(check int)
            (case_id ^ "/" ^ label ^ ": 200 OK fallback")
            200
            (Http.Response.status resp);
          let body = Http.Response.body_string resp in
          Alcotest.(check bool)
            (case_id ^ "/" ^ label ^ ": client-only div")
            true
            (contains_substring ~haystack:body ~needle:"<div id=\"app\"></div>");
          let raw_script =
            match extract_script_page_json ~app_id:config.app_id body with
            | Some s -> s
            | None -> Alcotest.failf "%s/%s: missing script JSON" case_id label
          in
          check_json
            (case_id ^ "/" ^ label)
            ~expected:expected_page ~actual:(J.from_string raw_script);
          match !recorded with
          | ev :: _ ->
              let reason_s = Inertia.Ssr.reason_to_string ev.reason in
              Alcotest.(check bool)
                (Printf.sprintf "%s/%s: reason %S starts with %S" case_id label
                   reason_s exp_prefix)
                true
                (String.starts_with ~prefix:exp_prefix reason_s)
          | [] -> Alcotest.failf "%s/%s: expected fallback event" case_id label)
        (U.member "subcases" case_json |> U.to_list)
  | other -> Alcotest.failf "%s: unsupported fixture operation %s" case_id other

let test_manifest_and_sha256_integrity () =
  let dir = resolve_fixtures_dir () in
  let manifest_path = Filename.concat dir "manifest.json" in
  let manifest = J.from_string (read_file_all manifest_path) in
  Alcotest.(check int)
    "manifest schemaVersion" 1
    (U.member "schemaVersion" manifest |> U.to_int);
  Alcotest.(check string)
    "manifest suite name" "camavel-inertia-protocol-v3"
    (U.member "suite" manifest |> U.to_string);
  let manifest_files = U.member "files" manifest |> U.to_list in
  let disk_files =
    Sys.readdir dir |> Array.to_list
    |> List.filter (fun name ->
        Filename.check_suffix name ".json"
        && not (String.equal name "manifest.json"))
    |> List.sort String.compare
  in
  let listed_files =
    manifest_files
    |> List.map (fun e -> U.member "file" e |> U.to_string)
    |> List.sort String.compare
  in
  Alcotest.(check (list string))
    "every suite JSON file on disk is listed in manifest.json" disk_files
    listed_files;
  let seen_ids = Hashtbl.create 64 in
  List.iter
    (fun entry ->
      let fname = U.member "file" entry |> U.to_string in
      let expected_sha = U.member "sha256" entry |> U.to_string in
      let expected_case_ids =
        U.member "caseIds" entry |> U.to_list |> List.map U.to_string
      in
      let raw = read_file_all (Filename.concat dir fname) in
      let actual_sha = Digestif.SHA256.(digest_string raw |> to_hex) in
      Alcotest.(check string)
        (Printf.sprintf "SHA-256 digest matches for %s" fname)
        expected_sha actual_sha;
      let suite_json = J.from_string raw in
      Alcotest.(check int)
        (Printf.sprintf "%s schemaVersion" fname)
        1
        (U.member "schemaVersion" suite_json |> U.to_int);
      let actual_case_ids =
        U.member "cases" suite_json
        |> U.to_list
        |> List.map (fun c -> U.member "id" c |> U.to_string)
      in
      Alcotest.(check (list string))
        (Printf.sprintf "%s caseIds parity" fname)
        expected_case_ids actual_case_ids;
      List.iter
        (fun cid ->
          if Hashtbl.mem seen_ids cid then
            Alcotest.failf "Duplicate PV3 case ID across suites: %s" cid;
          Hashtbl.add seen_ids cid ())
        actual_case_ids)
    manifest_files;
  let total_cases = Hashtbl.length seen_ids in
  Alcotest.(check bool)
    (Printf.sprintf "at least 24 unique PV3-* cases (found %d)" total_cases)
    true (total_cases >= 24)

let run_suite_file fname () =
  Eio_main.run @@ fun stdenv ->
  let dir = resolve_fixtures_dir () in
  let raw = read_file_all (Filename.concat dir fname) in
  let suite_json = J.from_string raw in
  let cases = U.member "cases" suite_json |> U.to_list in
  List.iter (execute_case stdenv) cases

let () =
  let dir = resolve_fixtures_dir () in
  let manifest =
    J.from_string (read_file_all (Filename.concat dir "manifest.json"))
  in
  let suite_tests =
    U.member "files" manifest |> U.to_list
    |> List.map (fun entry ->
        let fname = U.member "file" entry |> U.to_string in
        Alcotest.test_case fname `Quick (run_suite_file fname))
  in
  Alcotest.run "test_protocol_v3_fixtures"
    [
      ( "manifest",
        [
          Alcotest.test_case
            "manifest schemaVersion, file inventory, and SHA-256" `Quick
            test_manifest_and_sha256_integrity;
        ] );
      ("protocol_v3_suites", suite_tests);
    ]
