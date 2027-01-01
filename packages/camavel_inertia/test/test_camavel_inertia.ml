module Inertia = Camavel_inertia
module Http = Camavel_http
module Contract = Camavel_shared.Contract
module Route = Camavel_shared.Route

let contains_substring ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec scan i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else scan (i + 1)
  in
  nlen = 0 || scan 0

let extract_script_page_json html =
  let marker = "<script type=\"application/json\" data-page=\"app\">" in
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

type sample_props = { title : string; count : int32 }

let sample_contract : sample_props Contract.t =
  Contract.object_ ~name:"SampleProps"
    (Contract.Obj.make (fun title count ->
         { title; count = Camavel_shared.Ids.Int32_count.to_int32 count })
    |> Contract.Obj.field "title" Contract.string (fun p -> p.title)
    |> Contract.Obj.field "count" Contract.int32_count (fun p ->
        Result.get_ok (Camavel_shared.Ids.Int32_count.of_int32 p.count)))

type bigint_props = { title : string; seq : int64 }

let bigint_contract : bigint_props Contract.t =
  Contract.object_ ~name:"BigintProps"
    (Contract.Obj.make (fun title seq -> { title; seq })
    |> Contract.Obj.field "title" Contract.string (fun p -> p.title)
    |> Contract.Obj.field "seq" Contract.int64_bigint (fun p -> p.seq))

let make_session stdenv =
  let store = Http.Session.Store.in_memory () in
  store.load_or_create ~clock:stdenv#clock ~cookie_value:None

let test_initial_html_boot_and_xhr_visit () =
  Eio_main.run @@ fun stdenv ->
  let session = make_session stdenv in
  let assets =
    Inertia.Vite.test_stub ~asset_version:"v1-assets"
      ~entry_js:"/build/assets/app-abc.js"
      ~entry_css:[ "/build/assets/app-abc.css" ]
      ()
  in
  let config =
    Inertia.Config.make
      ~asset_version:(fun () -> assets.asset_version)
      ~shared_props:(fun _req _s -> [ ("auth", `Assoc [ ("user", `Null) ]) ])
      assets
  in
  let spec =
    Inertia.Page.make ~component:"Posts/Index" ~props:sample_contract
  in
  let hostile_title = "Hi </script><!--\xe2\x80\xa8test\xe2\x80\xa9" in
  let req_html = Http.Request.make_test GET "/posts?page=1" in
  let resp_html =
    Inertia.render ~config ~session ~req:req_html ~title:"Posts" spec
      { title = hostile_title; count = 2l }
  in
  Alcotest.(check int) "initial html 200" 200 (Http.Response.status resp_html);
  Alcotest.(check (option string))
    "html Vary X-Inertia" (Some "X-Inertia")
    (Http.Response.header resp_html "Vary");
  Alcotest.(check (option string))
    "html omits X-Inertia header" None
    (Http.Response.header resp_html "X-Inertia");
  let body = Http.Response.body_string resp_html in
  Alcotest.(check bool)
    "starts with DOCTYPE" true
    (String.starts_with ~prefix:"<!DOCTYPE html>" body);
  Alcotest.(check bool)
    "mount div has no legacy data-page" true
    (contains_substring ~haystack:body ~needle:"<div id=\"app\"></div>");
  Alcotest.(check bool)
    "css link included" true
    (contains_substring ~haystack:body
       ~needle:"<link rel=\"stylesheet\" href=\"/build/assets/app-abc.css\">");
  Alcotest.(check bool)
    "module script included" true
    (contains_substring ~haystack:body
       ~needle:
         "<script type=\"module\" defer \
          src=\"/build/assets/app-abc.js\"></script>");
  let raw_script =
    match extract_script_page_json body with
    | Some s -> s
    | None ->
        Alcotest.fail
          "Missing <script type=\"application/json\" data-page=\"app\">"
  in
  Alcotest.(check bool)
    "script json is safe" true
    (Camavel_html.is_safe_script_json raw_script);
  let parsed = Yojson.Safe.from_string raw_script in
  let open Yojson.Safe.Util in
  Alcotest.(check string)
    "component" "Posts/Index"
    (member "component" parsed |> to_string);
  Alcotest.(check string)
    "url preserved" "/posts?page=1"
    (member "url" parsed |> to_string);
  Alcotest.(check string)
    "version" "v1-assets"
    (member "version" parsed |> to_string);
  Alcotest.(check string)
    "hostile title round-tripped" hostile_title
    (member "props" parsed |> member "title" |> to_string);
  Alcotest.(check bool)
    "non-bigint omits bigIntegers" true
    (member "bigIntegers" parsed = `Null);

  (* XHR Inertia visit *)
  let req_xhr =
    Http.Request.make_test ~headers:[ ("X-Inertia", "true") ] GET "/posts"
  in
  let resp_xhr =
    Inertia.render ~config ~session ~req:req_xhr ~title:"Posts" spec
      { title = "Clean"; count = 3l }
  in
  Alcotest.(check int) "xhr 200" 200 (Http.Response.status resp_xhr);
  Alcotest.(check (option string))
    "xhr X-Inertia: true" (Some "true")
    (Http.Response.header resp_xhr "X-Inertia");
  Alcotest.(check (option string))
    "xhr Vary: X-Inertia" (Some "X-Inertia")
    (Http.Response.header resp_xhr "Vary");
  let xhr_json = Yojson.Safe.from_string (Http.Response.body_string resp_xhr) in
  Alcotest.(check string)
    "xhr component" "Posts/Index"
    (member "component" xhr_json |> to_string);
  Alcotest.(check int)
    "xhr count" 3
    (member "props" xhr_json |> member "count" |> to_int)

let test_flash_shared_303_and_409 () =
  Eio_main.run @@ fun stdenv ->
  let session = make_session stdenv in
  let ver = ref "v1" in
  let assets = Inertia.Vite.test_stub ~asset_version:"v1" () in
  let config =
    Inertia.Config.make
      ~asset_version:(fun () -> !ver)
      ~shared_props:(fun _req _s ->
        [ ("auth", `Assoc [ ("user", `String "ada@example.com") ]) ])
      assets
  in
  let spec = Inertia.Page.make ~component:"Posts/Edit" ~props:sample_contract in
  Http.Session.put_flash_message session ~level:`Success "Post saved.";
  let req =
    Http.Request.make_test
      ~headers:[ ("X-Inertia", "true") ]
      GET "/posts/1/edit"
  in
  let resp =
    Inertia.render ~config ~session ~req ~title:"Edit"
      ~shared:[ ("appName", `String "Camavel") ]
      spec
      { title = "Hello"; count = 1l }
  in
  let json = Yojson.Safe.from_string (Http.Response.body_string resp) in
  let open Yojson.Safe.Util in
  Alcotest.(check string)
    "top-level flash" "Post saved."
    (member "flash" json |> member "success" |> to_string);
  Alcotest.(check bool)
    "flash absent from props" true
    (member "props" json |> member "flash" = `Null);
  Alcotest.(check (list string))
    "sharedProps lists shared keys and errors"
    [ "auth"; "appName"; "errors" ]
    (member "sharedProps" json |> to_list |> List.map to_string);
  (* Second render pops empty flash and omits "flash" key *)
  let resp2 =
    Inertia.render ~config ~session ~req ~title:"Edit" spec
      { title = "Hello"; count = 1l }
  in
  let json2 = Yojson.Safe.from_string (Http.Response.body_string resp2) in
  Alcotest.(check bool) "empty flash omitted" true (member "flash" json2 = `Null);
  (* 303 coercion on PUT/PATCH/DELETE/QUERY vs 302 on GET/POST *)
  List.iter
    (fun (meth, expected) ->
      let r = Http.Request.make_test meth "/posts/1" in
      let red = Inertia.redirect ~req:r ~location:"/posts" in
      Alcotest.(check int)
        (Printf.sprintf "redirect %s -> %d"
           (Route.Method.to_string meth)
           expected)
        expected (Http.Response.status red))
    [
      (Route.Method.GET, 302);
      (Route.Method.POST, 302);
      (Route.Method.PUT, 303);
      (Route.Method.PATCH, 303);
      (Route.Method.DELETE, 303);
      (Route.Method.QUERY, 303);
    ];
  (* 409 check_version mismatch on Inertia GET *)
  ver := "v2";
  let req_stale =
    Http.Request.make_test
      ~headers:[ ("X-Inertia", "true"); ("X-Inertia-Version", "v1") ]
      GET "/posts?tab=all"
  in
  (match Inertia.check_version config req_stale with
  | Some r409 ->
      Alcotest.(check int) "409 status" 409 (Http.Response.status r409);
      Alcotest.(check (option string))
        "X-Inertia-Location" (Some "/posts?tab=all")
        (Http.Response.header r409 "X-Inertia-Location");
      Alcotest.(check (option string))
        "409 Vary" (Some "X-Inertia")
        (Http.Response.header r409 "Vary")
  | None -> Alcotest.fail "Expected 409 Conflict on version mismatch");
  let req_match =
    Http.Request.make_test
      ~headers:[ ("X-Inertia", "true"); ("X-Inertia-Version", "v2") ]
      GET "/posts"
  in
  Alcotest.(check bool)
    "matching version returns None" true
    (Option.is_none (Inertia.check_version config req_match));
  (* External location helper *)
  let ext_xhr = Inertia.location ~req:req_match "https://example.com" in
  Alcotest.(check int) "location xhr 409" 409 (Http.Response.status ext_xhr);
  Alcotest.(check (option string))
    "location xhr header" (Some "https://example.com")
    (Http.Response.header ext_xhr "X-Inertia-Location");
  let ext_browser =
    Inertia.location
      ~req:(Http.Request.make_test GET "/go")
      "https://example.com"
  in
  Alcotest.(check int)
    "location browser 302" 302
    (Http.Response.status ext_browser)

let test_partial_reloads_error_bags_referer_and_bigint () =
  Eio_main.run @@ fun stdenv ->
  let session = make_session stdenv in
  let assets = Inertia.Vite.test_stub ~asset_version:"v1" () in
  let config =
    Inertia.Config.make
      ~asset_version:(fun () -> "v1")
      ~shared_props:(fun _req _s -> [ ("auth", `String "ok") ])
      assets
  in
  let spec = Inertia.Page.make ~component:"Posts/Edit" ~props:bigint_contract in
  let lazy_calls = ref 0 in
  let lazy_props =
    [
      ( "auditLog",
        fun () ->
          incr lazy_calls;
          `List [ `String "entry-1" ] );
    ]
  in
  (* Normal render does NOT evaluate lazy_props *)
  let req_full =
    Http.Request.make_test
      ~headers:[ ("X-Inertia", "true") ]
      GET "/posts/1/edit"
  in
  let r_full =
    Inertia.render ~config ~session ~req:req_full ~title:"Edit" ~lazy_props spec
      { title = "Post"; seq = 9_007_199_254_740_993L }
  in
  Alcotest.(check int) "lazy not evaluated on full render" 0 !lazy_calls;
  let j_full = Yojson.Safe.from_string (Http.Response.body_string r_full) in
  let open Yojson.Safe.Util in
  Alcotest.(check bool)
    "bigIntegers true" true
    (member "bigIntegers" j_full |> to_bool);
  Alcotest.(check bool)
    "preserveBigIntegers true" true
    (member "preserveBigIntegers" j_full |> to_bool);
  Alcotest.(check string)
    "bigint wire format" "9007199254740993"
    (member "props" j_full |> member "seq" |> member "$bigint" |> to_string);
  Alcotest.(check bool)
    "lazy omitted on full render" true
    (member "props" j_full |> member "auditLog" = `Null);

  (* Partial reload for matching component *)
  let req_partial =
    Http.Request.make_test
      ~headers:
        [
          ("X-Inertia", "true");
          ("X-Inertia-Partial-Component", "Posts/Edit");
          ("X-Inertia-Partial-Data", "title,seq");
          ("X-Inertia-Partial-Except", "seq");
          ("X-Inertia-Reset", "auditLog");
        ]
      GET "/posts/1/edit"
  in
  let r_partial =
    Inertia.render ~config ~session ~req:req_partial ~title:"Edit" ~lazy_props
      spec
      { title = "Post"; seq = 9_007_199_254_740_993L }
  in
  Alcotest.(check int) "lazy evaluated once on partial reset" 1 !lazy_calls;
  let props_p =
    Yojson.Safe.from_string (Http.Response.body_string r_partial)
    |> member "props" |> to_assoc
  in
  let keys_p = List.map fst props_p in
  Alcotest.(check bool) "partial keeps errors" true (List.mem "errors" keys_p);
  Alcotest.(check bool) "partial keeps title" true (List.mem "title" keys_p);
  Alcotest.(check bool)
    "partial keeps reset auditLog" true
    (List.mem "auditLog" keys_p);
  Alcotest.(check bool)
    "partial excludes seq via Except" false (List.mem "seq" keys_p);
  Alcotest.(check bool)
    "partial excludes unrequested auth" false (List.mem "auth" keys_p);

  (* Partial reload for DIFFERENT component ignores partial headers *)
  let req_other_comp =
    Http.Request.make_test
      ~headers:
        [
          ("X-Inertia", "true");
          ("X-Inertia-Partial-Component", "Posts/Index");
          ("X-Inertia-Partial-Data", "title");
        ]
      GET "/posts/1/edit"
  in
  let r_other =
    Inertia.render ~config ~session ~req:req_other_comp ~title:"Edit"
      ~lazy_props spec
      { title = "Post"; seq = 9_007_199_254_740_993L }
  in
  let props_o =
    Yojson.Safe.from_string (Http.Response.body_string r_other)
    |> member "props" |> to_assoc |> List.map fst
  in
  Alcotest.(check bool)
    "different component keeps auth" true (List.mem "auth" props_o);
  Alcotest.(check int) "lazy still 1" 1 !lazy_calls;

  (* X-Inertia-Error-Bag + safe same-origin Referer defense *)
  let req_evil_ref =
    Http.Request.make_test
      ~headers:
        [
          ("Host", "127.0.0.1:8000");
          ("Referer", "https://evil.example/phish");
          ("X-Inertia-Error-Bag", "postEdit");
        ]
      PATCH "/posts/1"
  in
  let red_evil =
    Inertia.redirect_with_errors ~session ~req:req_evil_ref
      ~fallback:"/posts/1/edit"
      [ ("title", [ "Title is required."; "Too short." ]) ]
  in
  Alcotest.(check int)
    "PATCH error redirect 303" 303
    (Http.Response.status red_evil);
  Alcotest.(check (option string))
    "cross-origin Referer rejected -> fallback" (Some "/posts/1/edit")
    (Http.Response.header red_evil "Location");
  let r_after_err =
    Inertia.render ~config ~session ~req:req_full ~title:"Edit" spec
      { title = "Post"; seq = 9_007_199_254_740_993L }
  in
  let j_err = Yojson.Safe.from_string (Http.Response.body_string r_after_err) in
  Alcotest.(check string)
    "named error bag scoped" "Title is required."
    (member "props" j_err |> member "errors" |> member "postEdit"
   |> member "title" |> to_string);

  (* Same-origin Referer accepted with query string; scheme-relative rejected *)
  let req_same_ref =
    Http.Request.make_test
      ~headers:
        [
          ("Host", "127.0.0.1:8000");
          ("Referer", "http://127.0.0.1:8000/posts/1/edit?tab=meta");
        ]
      POST "/posts"
  in
  let red_same =
    Inertia.redirect_with_errors ~session ~req:req_same_ref ~fallback:"/posts"
      [ ("slug", [ "Slug taken." ]) ]
  in
  Alcotest.(check int)
    "POST error redirect 302" 302
    (Http.Response.status red_same);
  Alcotest.(check (option string))
    "same-origin Referer preserved" (Some "/posts/1/edit?tab=meta")
    (Http.Response.header red_same "Location");
  let req_proto_rel =
    Http.Request.make_test
      ~headers:[ ("Host", "127.0.0.1:8000"); ("Referer", "//evil.example/x") ]
      PATCH "/posts/1"
  in
  let red_proto =
    Inertia.redirect_with_errors ~session ~req:req_proto_rel ~fallback:"/posts"
      [ ("slug", [ "Bad" ]) ]
  in
  Alcotest.(check (option string))
    "scheme-relative Referer rejected" (Some "/posts")
    (Http.Response.header red_proto "Location")

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path

let test_vite_manifest_and_dev_mode () =
  (* Dev mode *)
  (match
     Inertia.Vite.resolve ~public_dir:"/nonexistent"
       ~dev_vite_origin:(Some "http://127.0.0.1:18350/") ()
   with
  | Ok res ->
      Alcotest.(check string)
        "dev asset_version" "dev:http://127.0.0.1:18350" res.asset_version;
      Alcotest.(check string) "dev entry_js" "resources/js/app.ts" res.entry_js;
      Alcotest.(check (list string)) "dev entry_css empty" [] res.entry_css;
      Alcotest.(check (option string))
        "dev origin normalized" (Some "http://127.0.0.1:18350")
        res.dev_vite_origin;
      let html =
        Inertia.Root_view.render
          {
            app_id = "app";
            escaped_page_json = "{}";
            title = "Dev";
            entry_js = res.entry_js;
            entry_css = res.entry_css;
            dev_vite_origin = res.dev_vite_origin;
            react_refresh = false;
            lang = "en";
            body_class = "cm-body";
            head = [];
            ssr = None;
          }
      in
      Alcotest.(check bool)
        "dev @vite/client injected" true
        (contains_substring ~haystack:html
           ~needle:"http://127.0.0.1:18350/@vite/client"
        && contains_substring ~haystack:html
             ~needle:"http://127.0.0.1:18350/resources/js/app.ts");
      Alcotest.(check bool)
        "react_refresh=false omits @react-refresh" false
        (contains_substring ~haystack:html ~needle:"/@react-refresh");
      let html_react =
        Inertia.Root_view.render
          {
            app_id = "app";
            escaped_page_json = "{}";
            title = "Dev React";
            entry_js = "resources/js/app.js";
            entry_css = [];
            dev_vite_origin = res.dev_vite_origin;
            react_refresh = true;
            lang = "en";
            body_class = "cm-body";
            head = [];
            ssr = None;
          }
      in
      let find_idx ~haystack ~needle =
        let hlen = String.length haystack and nlen = String.length needle in
        let rec scan i =
          if i + nlen > hlen then None
          else if String.sub haystack i nlen = needle then Some i
          else scan (i + 1)
        in
        scan 0
      in
      let idx_refresh =
        find_idx ~haystack:html_react
          ~needle:"http://127.0.0.1:18350/@react-refresh"
      in
      let idx_vite =
        find_idx ~haystack:html_react
          ~needle:"http://127.0.0.1:18350/@vite/client"
      in
      Alcotest.(check bool)
        "react_refresh=true injects preamble before @vite/client" true
        (match (idx_refresh, idx_vite) with
        | Some a, Some b -> a < b
        | _ -> false);
      Alcotest.(check bool)
        "react_refresh preamble sets global flag" true
        (contains_substring ~haystack:html_react
           ~needle:"window.__vite_plugin_react_preamble_installed__ = true;");
      Alcotest.(check bool)
        "React Refresh accepts named and default runtime exports" true
        (contains_substring ~haystack:html_react
           ~needle:
             "(RefreshRuntime.default ?? \
              RefreshRuntime).injectIntoGlobalHook(window);");
      let prod_no_refresh =
        Inertia.Root_view.render
          {
            app_id = "app";
            escaped_page_json = "{}";
            title = "Prod";
            entry_js = "/build/assets/app.js";
            entry_css = [ "/build/assets/app.css" ];
            dev_vite_origin = None;
            react_refresh = false;
            lang = "en";
            body_class = "cm-body";
            head = [];
            ssr = None;
          }
      in
      let prod_with_refresh =
        Inertia.Root_view.render
          {
            app_id = "app";
            escaped_page_json = "{}";
            title = "Prod";
            entry_js = "/build/assets/app.js";
            entry_css = [ "/build/assets/app.css" ];
            dev_vite_origin = None;
            react_refresh = true;
            lang = "en";
            body_class = "cm-body";
            head = [];
            ssr = None;
          }
      in
      Alcotest.(check string)
        "production HTML byte parity regardless of react_refresh"
        prod_no_refresh prod_with_refresh
  | Error err -> Alcotest.fail (Inertia.Vite.error_to_string err));
  (* Invalid dev origin fails closed *)
  (match
     Inertia.Vite.resolve ~public_dir:"/nonexistent"
       ~dev_vite_origin:(Some "javascript:alert(1)") ()
   with
  | Error (Inertia.Vite.Invalid_dev_origin _) -> ()
  | _ -> Alcotest.fail "Expected Invalid_dev_origin");
  (* Production manifest with transitive imports & deduplicated CSS *)
  let tmp =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_vite_test_%d_%d" (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1_000_000.0)))
  in
  Unix.mkdir tmp 0o755;
  Fun.protect
    ~finally:(fun () -> rm_rf tmp)
    (fun () ->
      (* Missing manifest fails closed *)
      (match Inertia.Vite.resolve ~public_dir:tmp ~dev_vite_origin:None () with
      | Error (Inertia.Vite.Manifest_missing _) -> ()
      | _ -> Alcotest.fail "Expected Manifest_missing");
      let build_dir = Filename.concat tmp "build" in
      let vite_dir = Filename.concat build_dir ".vite" in
      Unix.mkdir build_dir 0o755;
      Unix.mkdir vite_dir 0o755;
      let manifest_path = Filename.concat vite_dir "manifest.json" in
      (* Malformed JSON fails closed *)
      Out_channel.with_open_bin manifest_path (fun oc ->
          output_string oc "{not-json");
      (match Inertia.Vite.resolve ~public_dir:tmp ~dev_vite_origin:None () with
      | Error (Inertia.Vite.Manifest_malformed _) -> ()
      | _ -> Alcotest.fail "Expected Manifest_malformed");
      (* Valid manifest with transitive imports *)
      let manifest_json =
        {|{
  "resources/js/app.ts": {
    "file": "assets/app-123.js",
    "css": ["assets/app-123.css"],
    "imports": ["_shared-chunk.js"]
  },
  "_shared-chunk.js": {
    "file": "assets/shared-456.js",
    "css": ["assets/shared-456.css", "assets/app-123.css"],
    "imports": ["resources/js/app.ts"]
  }
}|}
      in
      Out_channel.with_open_bin manifest_path (fun oc ->
          output_string oc manifest_json);
      match Inertia.Vite.resolve ~public_dir:tmp ~dev_vite_origin:None () with
      | Ok res ->
          Alcotest.(check bool)
            "sha256 version prefix" true
            (String.starts_with ~prefix:"sha256:" res.asset_version);
          Alcotest.(check string)
            "entry_js prefixed with /build/" "/build/assets/app-123.js"
            res.entry_js;
          Alcotest.(check (list string))
            "transitive deduplicated css"
            [ "/build/assets/app-123.css"; "/build/assets/shared-456.css" ]
            res.entry_css;
          Alcotest.(check (option string))
            "prod dev_vite_origin None" None res.dev_vite_origin
      | Error err -> Alcotest.fail (Inertia.Vite.error_to_string err))

let test_authority_https_and_non_inertia_partial () =
  Eio_main.run @@ fun stdenv ->
  let session = make_session stdenv in
  let assets = Inertia.Vite.test_stub ~asset_version:"v1" () in
  let config =
    Inertia.Config.make
      ~asset_version:(fun () -> "v1")
      ~shared_props:(fun _req _s -> [ ("auth", `String "ok") ])
      assets
  in
  (* 1. Host: example.com:443 matches Referer: https://example.com/posts *)
  let req_https_443 =
    Http.Request.make_test
      ~headers:
        [
          ("Host", "example.com:443");
          ("Referer", "https://example.com/posts?page=2");
        ]
      POST "/posts"
  in
  let r_https =
    Inertia.redirect_with_errors ~session ~req:req_https_443 ~fallback:"/home"
      [ ("title", [ "required" ]) ]
  in
  Alcotest.(check (option string))
    "Host :443 matches https Referer" (Some "/posts?page=2")
    (Http.Response.header r_https "Location");

  (* 2. Missing Host does NOT fall back to untrusted Origin header *)
  let req_no_host_evil_origin =
    Http.Request.make_test
      ~headers:
        [
          ("Origin", "https://evil.example");
          ("Referer", "https://evil.example/phish");
        ]
      POST "/posts"
  in
  let r_evil =
    Inertia.redirect_with_errors ~session ~req:req_no_host_evil_origin
      ~fallback:"/safe"
      [ ("title", [ "required" ]) ]
  in
  Alcotest.(check (option string))
    "Origin fallback dropped when Host absent" (Some "/safe")
    (Http.Response.header r_evil "Location");

  (* 3. Initial HTML document boot ignores X-Inertia-Partial-Data without X-Inertia: true *)
  let spec = Inertia.Page.make ~component:"Posts/Edit" ~props:bigint_contract in
  let req_html_boot =
    Http.Request.make_test
      ~headers:
        [
          ("X-Inertia-Partial-Component", "Posts/Edit");
          ("X-Inertia-Partial-Data", "title");
        ]
      GET "/posts/1/edit"
  in
  let r_html =
    Inertia.render ~config ~session ~req:req_html_boot ~title:"Edit" spec
      { title = "Post"; seq = 42L }
  in
  let html = Http.Response.body_string r_html in
  Alcotest.(check bool)
    "initial HTML boot keeps all props despite partial headers" true
    (String.contains html '4'
    && String.length html > 50
    &&
    let needle = "\"seq\"" in
    let hlen = String.length html and nlen = String.length needle in
    let rec find i =
      if i + nlen > hlen then false
      else if String.sub html i nlen = needle then true
      else find (i + 1)
    in
    find 0)

let test_ssr_transport_and_sanitizer () =
  (* Valid loopback & Unix socket transports *)
  (match Inertia.Ssr.parse_transport "http://127.0.0.1:13714/render" with
  | Ok
      (Inertia.Ssr.Http_loopback
         { host = "127.0.0.1"; port = 13714; path = "/render" }) ->
      ()
  | _ -> Alcotest.fail "Expected valid 127.0.0.1 transport");
  (match Inertia.Ssr.parse_transport "http://localhost:13714" with
  | Ok
      (Inertia.Ssr.Http_loopback
         { host = "localhost"; port = 13714; path = "/render" }) ->
      ()
  | _ ->
      Alcotest.fail "Expected valid localhost transport defaulting to /render");
  (match Inertia.Ssr.parse_transport "http://[::1]:13714/render" with
  | Ok (Inertia.Ssr.Http_loopback { port = 13714; path = "/render"; _ }) -> ()
  | _ -> Alcotest.fail "Expected valid IPv6 ::1 transport");
  (match Inertia.Ssr.parse_transport "unix:///tmp/camavel-ssr.sock" with
  | Ok
      (Inertia.Ssr.Unix_socket
         { socket_path = "/tmp/camavel-ssr.sock"; path = "/render" }) ->
      ()
  | _ -> Alcotest.fail "Expected valid Unix socket transport");
  (* Rejected transports *)
  Alcotest.(check bool)
    "rejects https://" true
    (Result.is_error
       (Inertia.Ssr.parse_transport "https://127.0.0.1:13714/render"));
  Alcotest.(check bool)
    "rejects remote host by default" true
    (Result.is_error
       (Inertia.Ssr.parse_transport "http://example.com:13714/render"));
  Alcotest.(check bool)
    "allows remote host when allow_remote=true" true
    (Result.is_ok
       (Inertia.Ssr.parse_transport ~allow_remote:true
          "http://example.com:13714/render"));
  Alcotest.(check bool)
    "rejects relative unix path" true
    (Result.is_error (Inertia.Ssr.parse_transport "unix://relative.sock"));

  (* Sanitizer strips single matching data-page script and validates root div *)
  let ssr_raw =
    "<script data-page=\"app\" \
     type=\"application/json\">{\"component\":\"Posts/Index\"}</script><div \
     data-server-rendered=\"true\" id=\"app\"><h1>Hi</h1></div>"
  in
  (match Inertia.Ssr.sanitize_ssr_body ~app_id:"app" ssr_raw with
  | Ok cleaned ->
      Alcotest.(check string)
        "stripped data-page script cleanly"
        "<div data-server-rendered=\"true\" id=\"app\"><h1>Hi</h1></div>"
        cleaned
  | Error msg -> Alcotest.fail ("Expected clean SSR body, got: " ^ msg));
  (* Rejects duplicate data-page scripts, wrong id, and non-div root *)
  let dup_raw =
    "<script data-page=\"app\" type=\"application/json\">{}</script><script \
     data-page=\"app\" type=\"application/json\">{}</script><div \
     id=\"app\">Hi</div>"
  in
  Alcotest.(check bool)
    "rejects duplicate data-page script" true
    (Result.is_error (Inertia.Ssr.sanitize_ssr_body ~app_id:"app" dup_raw));
  Alcotest.(check bool)
    "rejects wrong id" true
    (Result.is_error
       (Inertia.Ssr.sanitize_ssr_body ~app_id:"app" "<div id=\"other\">Hi</div>"));
  Alcotest.(check bool)
    "rejects non-div root" true
    (Result.is_error
       (Inertia.Ssr.sanitize_ssr_body ~app_id:"app"
          "<section id=\"app\">Hi</section>"))

let test_ssr_cancelled_probe_releases_slot () =
  Eio_main.run @@ fun stdenv ->
  let clock = stdenv#clock in
  let mode = ref `Fail in
  let entered, entered_resolver = Eio.Promise.create () in
  let cfg =
    Inertia.Ssr.make_with_dispatcher ~clock ~failure_threshold:1 ~cooldown_ms:1
      (fun _ ->
        match !mode with
        | `Fail -> Ok (503, "")
        | `Block ->
            Eio.Promise.resolve entered_resolver ();
            Eio.Fiber.await_cancel ()
        | `Recover ->
            Ok (200, "{\"head\":[],\"body\":\"<div id=\\\"app\\\"></div>\"}"))
  in
  let render () =
    Inertia.Ssr.render cfg ~app_id:"app" ~component:"Home" ~url:"/" `Null
  in
  ignore (render ());
  Eio.Time.sleep clock 0.01;
  mode := `Block;
  Eio.Fiber.first
    (fun () -> ignore (render ()))
    (fun () -> Eio.Promise.await entered);
  mode := `Recover;
  match render () with
  | Inertia.Ssr.Rendered _ -> ()
  | _ -> Alcotest.fail "Expected another probe after cancellation"

let test_ssr_timeout_cap_and_circuit_breaker () =
  Eio_main.run @@ fun stdenv ->
  let clock = stdenv#clock in
  let session = make_session stdenv in
  let assets = Inertia.Vite.test_stub ~asset_version:"v1" () in
  let spec = Inertia.Page.make ~component:"Posts/Show" ~props:bigint_contract in
  let fallbacks = ref [] in
  let calls = ref 0 in
  let mode = ref `Timeout in
  let ssr_cfg =
    Inertia.Ssr.make_with_dispatcher ~clock ~timeout_ms:40
      ~max_response_bytes:2048 ~failure_threshold:3 ~cooldown_ms:120
      ~exclude_prefixes:[ "/admin" ]
      ~on_fallback:(fun ev -> fallbacks := ev :: !fallbacks)
      (fun _page_json ->
        incr calls;
        match !mode with
        | `Timeout ->
            Eio.Time.sleep clock 0.15;
            Ok (200, "{\"head\":[],\"body\":\"<div id=\\\"app\\\">slow</div>\"}")
        | `Too_large -> Ok (200, String.make 4096 'x')
        | `Http_500 -> Ok (500, "internal error")
        | `Ok ->
            Ok
              ( 200,
                "{\"head\":[\"<title>SSR Title</title>\"],\"body\":\"<script \
                 data-page=\\\"app\\\" \
                 type=\\\"application/json\\\">{\\\"x\\\":1}</script><div \
                 data-server-rendered=\\\"true\\\" \
                 id=\\\"app\\\"><h1>Recovered</h1></div>\"}" ))
  in
  let config =
    Inertia.Config.make
      ~asset_version:(fun () -> "v1")
      ~ssr:(Some ssr_cfg) assets
  in
  (* 0. Excluded prefix skips SSR without touching circuit breaker *)
  let req_admin = Http.Request.make_test GET "/admin/dashboard" in
  let r_admin =
    Inertia.render ~config ~session ~req:req_admin ~title:"Admin" spec
      { title = "Admin"; seq = 1L }
  in
  Alcotest.(check int) "excluded prefix 200" 200 (Http.Response.status r_admin);
  Alcotest.(check int) "excluded prefix 0 calls" 0 !calls;
  Alcotest.(check bool)
    "circuit stays Closed" true
    (Inertia.Ssr.circuit_state ssr_cfg = Inertia.Ssr.Closed);

  (* 1..3. Three consecutive failures open the circuit breaker *)
  let req_home = Http.Request.make_test GET "/posts/1" in
  let r1 =
    Inertia.render ~config ~session ~req:req_home ~title:"Fallback" spec
      { title = "Hello </script><img src=x>"; seq = 1L }
  in
  Alcotest.(check int) "timeout fallback 200" 200 (Http.Response.status r1);
  Alcotest.(check bool)
    "client-only div on fallback" true
    (contains_substring
       ~haystack:(Http.Response.body_string r1)
       ~needle:"<div id=\"app\"></div>");
  mode := `Too_large;
  let r2 =
    Inertia.render ~config ~session ~req:req_home ~title:"Fallback" spec
      { title = "Two"; seq = 2L }
  in
  Alcotest.(check int) "too_large fallback 200" 200 (Http.Response.status r2);
  mode := `Http_500;
  let r3 =
    Inertia.render ~config ~session ~req:req_home ~title:"Fallback" spec
      { title = "Three"; seq = 3L }
  in
  Alcotest.(check int) "http 500 fallback 200" 200 (Http.Response.status r3);
  Alcotest.(check int) "3 calls before open" 3 !calls;
  Alcotest.(check bool)
    "circuit is now Open" true
    (Inertia.Ssr.circuit_state ssr_cfg = Inertia.Ssr.Open);

  (* 4. Open circuit fast-falls back with 0 calls and 0ms duration *)
  let r4 =
    Inertia.render ~config ~session ~req:req_home ~title:"Fallback" spec
      { title = "Four"; seq = 4L }
  in
  Alcotest.(check int) "open circuit fallback 200" 200 (Http.Response.status r4);
  Alcotest.(check int) "open circuit makes 0 calls" 3 !calls;
  (match !fallbacks with
  | ev :: _ ->
      Alcotest.(check string)
        "reason is circuit_open" "circuit_open"
        (Inertia.Ssr.reason_to_string ev.reason);
      Alcotest.(check bool) "duration_ms = 0.0" true (ev.duration_ms = 0.0)
  | [] -> Alcotest.fail "Expected fallback event");

  (* 5. After cooldown, circuit enters Half_open and recovers to Closed on 200 OK *)
  Eio.Time.sleep clock 0.14;
  Alcotest.(check bool)
    "circuit is Half_open after cooldown" true
    (Inertia.Ssr.circuit_state ssr_cfg = Inertia.Ssr.Half_open);
  mode := `Ok;
  let r5 =
    Inertia.render ~config ~session ~req:req_home ~title:"Fallback" spec
      { title = "Recovered </script> safe"; seq = 5L }
  in
  Alcotest.(check int) "recovered SSR 200" 200 (Http.Response.status r5);
  Alcotest.(check int) "probe called dispatcher" 4 !calls;
  Alcotest.(check bool)
    "circuit recovered to Closed" true
    (Inertia.Ssr.circuit_state ssr_cfg = Inertia.Ssr.Closed);
  let body5 = Http.Response.body_string r5 in
  Alcotest.(check bool)
    "SSR head title injected" true
    (contains_substring ~haystack:body5 ~needle:"<title>SSR Title</title>");
  Alcotest.(check bool)
    "fallback title deduplicated" false
    (contains_substring ~haystack:body5 ~needle:"<title>Fallback</title>");
  Alcotest.(check bool)
    "SSR body injected" true
    (contains_substring ~haystack:body5
       ~needle:
         "<div data-server-rendered=\"true\" \
          id=\"app\"><h1>Recovered</h1></div>");
  Alcotest.(check bool)
    "hostile </script> escaped in page JSON" false
    (contains_substring ~haystack:body5 ~needle:"Recovered </script>")

let test_ssr_live_tcp_and_unix_roundtrips () =
  Eio_main.run @@ fun stdenv ->
  let net = stdenv#net in
  let clock = stdenv#clock in
  let serve_once ~sw sock ~chunked =
    Eio.Fiber.fork ~sw (fun () ->
        let rec accept_loop () =
          Eio.Net.accept_fork ~sw sock
            ~on_error:(fun _ -> ())
            (fun flow _addr ->
              let reader = Eio.Buf_read.of_flow ~max_size:65_536 flow in
              let req_line = Eio.Buf_read.line reader in
              let content_len = ref 0 in
              let rec read_hdrs () =
                let line = Eio.Buf_read.line reader in
                if line <> "" then (
                  (match String.index_opt line ':' with
                  | Some idx ->
                      let k =
                        String.lowercase_ascii
                          (String.trim (String.sub line 0 idx))
                      in
                      let v =
                        String.trim
                          (String.sub line (idx + 1)
                             (String.length line - idx - 1))
                      in
                      if String.equal k "content-length" then
                        content_len :=
                          Option.value ~default:0 (int_of_string_opt v)
                  | None -> ());
                  read_hdrs ())
              in
              read_hdrs ();
              let _body =
                if !content_len > 0 then Eio.Buf_read.take !content_len reader
                else ""
              in
              let resp_json =
                if String.starts_with ~prefix:"GET /health" req_line then
                  "{\"status\":\"OK\"}"
                else
                  "{\"head\":[\"<meta name=\\\"ssr\\\" \
                   content=\\\"live\\\">\"],\"body\":\"<script \
                   data-page=\\\"app\\\" \
                   type=\\\"application/json\\\">{\\\"stripped\\\":true}</script><div \
                   data-server-rendered=\\\"true\\\" id=\\\"app\\\"><p>Live \
                   SSR</p></div>\"}"
              in
              let raw_http =
                if chunked then
                  Printf.sprintf
                    "HTTP/1.1 200 OK\r\n\
                     Content-Type: application/json\r\n\
                     Transfer-Encoding: chunked\r\n\
                     Connection: close\r\n\
                     \r\n\
                     %x\r\n\
                     %s\r\n\
                     0\r\n\
                     \r\n"
                    (String.length resp_json) resp_json
                else
                  Printf.sprintf
                    "HTTP/1.1 200 OK\r\n\
                     Content-Type: application/json\r\n\
                     Content-Length: %d\r\n\
                     Connection: close\r\n\
                     \r\n\
                     %s"
                    (String.length resp_json) resp_json
              in
              Eio.Flow.copy_string raw_http flow);
          accept_loop ()
        in
        try accept_loop () with Eio.Cancel.Cancelled _ -> ())
  in
  (* 1. Live loopback TCP (chunked encoding, matching Node http.createServer) *)
  ( Eio.Switch.run @@ fun sw ->
    let sock =
      Eio.Net.listen net ~sw ~backlog:8 ~reuse_addr:true
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    in
    let port =
      match Eio.Net.listening_addr sock with
      | `Tcp (_, p) -> p
      | _ -> Alcotest.fail "Expected TCP addr"
    in
    serve_once ~sw sock ~chunked:true;
    let transport =
      Result.get_ok
        (Inertia.Ssr.parse_transport
           (Printf.sprintf "http://127.0.0.1:%d/render" port))
    in
    let ssr_cfg = Inertia.Ssr.make ~net ~clock ~transport ~timeout_ms:500 () in
    Alcotest.(check bool)
      "TCP health_check OK" true
      (Result.is_ok (Inertia.Ssr.health_check ssr_cfg));
    (match
       Inertia.Ssr.render ssr_cfg ~app_id:"app" ~component:"Home" ~url:"/"
         (`Assoc [ ("component", `String "Home") ])
     with
    | Inertia.Ssr.Rendered payload ->
        Alcotest.(check string)
          "TCP SSR body"
          "<div data-server-rendered=\"true\" id=\"app\"><p>Live SSR</p></div>"
          payload.body_html
    | _ -> Alcotest.fail "Expected Rendered from TCP sidecar");
    Eio.Switch.fail sw Exit )
  |> fun () ->
  ();
  (* 2. Live Unix domain socket (Content-Length encoding) *)
  let sock_path =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel-ssr-test-%d.sock" (Unix.getpid ()))
  in
  if Sys.file_exists sock_path then Sys.remove sock_path;
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists sock_path then Sys.remove sock_path)
    (fun () ->
      try
        Eio.Switch.run @@ fun sw ->
        let sock =
          Eio.Net.listen net ~sw ~backlog:8 ~reuse_addr:true (`Unix sock_path)
        in
        serve_once ~sw sock ~chunked:false;
        let transport =
          Result.get_ok (Inertia.Ssr.parse_transport ("unix://" ^ sock_path))
        in
        let ssr_cfg =
          Inertia.Ssr.make ~net ~clock ~transport ~timeout_ms:500 ()
        in
        Alcotest.(check bool)
          "Unix health_check OK" true
          (Result.is_ok (Inertia.Ssr.health_check ssr_cfg));
        (match
           Inertia.Ssr.render ssr_cfg ~app_id:"app" ~component:"Home" ~url:"/"
             (`Assoc [ ("component", `String "Home") ])
         with
        | Inertia.Ssr.Rendered payload ->
            Alcotest.(check string)
              "Unix SSR body"
              "<div data-server-rendered=\"true\" id=\"app\"><p>Live \
               SSR</p></div>"
              payload.body_html
        | _ -> Alcotest.fail "Expected Rendered from Unix socket sidecar");
        Eio.Switch.fail sw Exit
      with Exit -> ())

let test_ssr_live_tcp_and_unix_wrapped () =
  try test_ssr_live_tcp_and_unix_roundtrips () with Exit -> ()

let find_substring_index ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec scan i =
    if i + nlen > hlen then None
    else if String.sub haystack i nlen = needle then Some i
    else scan (i + 1)
  in
  scan 0

let test_head_lang_body_class_defaults_and_overrides () =
  Eio_main.run @@ fun stdenv ->
  let session = make_session stdenv in
  let assets =
    Inertia.Vite.test_stub ~asset_version:"v1-head"
      ~entry_js:"/build/assets/app.js"
      ~entry_css:[ "/build/assets/app.css" ]
      ()
  in
  let config =
    Inertia.Config.make ~asset_version:(fun () -> assets.asset_version) assets
  in
  let spec = Inertia.Page.make ~component:"Games/Show" ~props:sample_contract in
  let req = Http.Request.make_test GET "/games/scroller" in
  (* 1. Defaults remain lang="en", body_class="cm-body", head=[] *)
  let resp_default =
    Inertia.render ~config ~session ~req ~title:"Scroller" spec
      { title = "Scroller"; count = 1l }
  in
  let html_default = Http.Response.body_string resp_default in
  Alcotest.(check bool)
    "default lang is en" true
    (contains_substring ~haystack:html_default ~needle:"<html lang=\"en\">");
  Alcotest.(check bool)
    "default body_class is cm-body" true
    (contains_substring ~haystack:html_default
       ~needle:"<body class=\"cm-body\">");
  Alcotest.(check bool)
    "default head puts css directly after title" true
    (contains_substring ~haystack:html_default
       ~needle:
         "<title>Scroller</title><link rel=\"stylesheet\" \
          href=\"/build/assets/app.css\">");
  (* 2. Per-request lang, body_class, and head nodes (OG, Twitter, canonical, JSON-LD) *)
  let module H = Camavel_html in
  let ld_json =
    `Assoc
      [
        ("@context", `String "https://schema.org");
        ("@type", `String "WebSite");
        ("name", `String "Hash Browns");
      ]
  in
  let custom_head =
    [
      H.meta
        [ H.attr "property" "og:title"; H.content "Play Scroller Showdown" ];
      H.meta [ H.name "twitter:card"; H.content "summary_large_image" ];
      H.link
        [
          H.rel "canonical"; H.attr "href" "https://example.test/games/scroller";
        ];
      H.script
        [ H.type_ "application/ld+json" ]
        [ H.raw_trusted (Inertia.escape_json_for_script ld_json) ];
    ]
  in
  let resp_custom =
    Inertia.render ~config ~session ~req ~title:"Scroller" ~lang:"fr"
      ~body_class:"cm-body theme-dark" ~head:custom_head spec
      { title = "Scroller"; count = 2l }
  in
  let html_custom = Http.Response.body_string resp_custom in
  Alcotest.(check bool)
    "custom lang applied" true
    (contains_substring ~haystack:html_custom ~needle:"<html lang=\"fr\">");
  Alcotest.(check bool)
    "custom body_class applied" true
    (contains_substring ~haystack:html_custom
       ~needle:"<body class=\"cm-body theme-dark\">");
  Alcotest.(check bool)
    "og:title rendered in head" true
    (contains_substring ~haystack:html_custom
       ~needle:"<meta property=\"og:title\" content=\"Play Scroller Showdown\">");
  Alcotest.(check bool)
    "twitter:card rendered in head" true
    (contains_substring ~haystack:html_custom
       ~needle:"<meta name=\"twitter:card\" content=\"summary_large_image\">");
  Alcotest.(check bool)
    "canonical link rendered in head" true
    (contains_substring ~haystack:html_custom
       ~needle:
         "<link rel=\"canonical\" href=\"https://example.test/games/scroller\">");
  Alcotest.(check bool)
    "JSON-LD script rendered in head" true
    (contains_substring ~haystack:html_custom
       ~needle:
         "<script \
          type=\"application/ld+json\">{\"@context\":\"https://schema.org\",\"@type\":\"WebSite\",\"name\":\"Hash \
          Browns\"}</script>");
  let idx_title =
    find_substring_index ~haystack:html_custom ~needle:"<title>Scroller</title>"
  in
  let idx_og =
    find_substring_index ~haystack:html_custom ~needle:"property=\"og:title\""
  in
  let idx_css =
    find_substring_index ~haystack:html_custom
      ~needle:"<link rel=\"stylesheet\" href=\"/build/assets/app.css\">"
  in
  let idx_head_close =
    find_substring_index ~haystack:html_custom ~needle:"</head>"
  in
  Alcotest.(check bool)
    "head nodes appear after title and before asset tags inside head" true
    (match (idx_title, idx_og, idx_css, idx_head_close) with
    | Some t, Some o, Some c, Some h -> t < o && o < c && c < h
    | _ -> false)

let test_default_head_and_default_lang_resolvers () =
  Eio_main.run @@ fun stdenv ->
  let session = make_session stdenv in
  Http.Session.put session ~key:"locale" "es";
  let assets =
    Inertia.Vite.test_stub ~asset_version:"v1-resolvers"
      ~entry_js:"/build/assets/app.js"
      ~entry_css:[ "/build/assets/app.css" ]
      ()
  in
  let lang_calls = ref 0 in
  let head_calls = ref 0 in
  let module H = Camavel_html in
  let config =
    Inertia.Config.make
      ~asset_version:(fun () -> assets.asset_version)
      ~default_lang:(fun req sess ->
        incr lang_calls;
        match Http.Session.get sess ~key:"locale" with
        | Some l -> l
        | None -> (
            match Http.Request.header req "Accept-Language" with
            | Some h -> h
            | None -> "en"))
      ~default_head:(fun req ->
        incr head_calls;
        [
          H.link [ H.rel "icon"; H.attr "href" "/favicon.ico" ];
          H.link
            [
              H.rel "canonical";
              H.attr "href" ("https://example.test" ^ Http.Request.path req);
            ];
        ])
      assets
  in
  let spec = Inertia.Page.make ~component:"Home" ~props:sample_contract in
  let req = Http.Request.make_test GET "/catalog" in
  let per_request_head =
    [ H.meta [ H.attr "property" "og:type"; H.content "website" ] ]
  in
  (* 1. default_lang reads session and default_head precedes per-request head *)
  let resp =
    Inertia.render ~config ~session ~req ~title:"Catalog" ~head:per_request_head
      spec
      { title = "Catalog"; count = 3l }
  in
  let html = Http.Response.body_string resp in
  Alcotest.(check int) "default_lang invoked once" 1 !lang_calls;
  Alcotest.(check int) "default_head invoked once" 1 !head_calls;
  Alcotest.(check bool)
    "resolved session lang es" true
    (contains_substring ~haystack:html ~needle:"<html lang=\"es\">");
  let idx_favicon =
    find_substring_index ~haystack:html
      ~needle:"<link rel=\"icon\" href=\"/favicon.ico\">"
  in
  let idx_canonical =
    find_substring_index ~haystack:html
      ~needle:"<link rel=\"canonical\" href=\"https://example.test/catalog\">"
  in
  let idx_og =
    find_substring_index ~haystack:html
      ~needle:"<meta property=\"og:type\" content=\"website\">"
  in
  Alcotest.(check bool)
    "default_head nodes precede per-request head nodes" true
    (match (idx_favicon, idx_canonical, idx_og) with
    | Some f, Some c, Some o -> f < c && c < o
    | _ -> false);
  (* 2. Explicit per-request ~lang overrides default_lang without invoking it *)
  let resp_override =
    Inertia.render ~config ~session ~req ~title:"Catalog" ~lang:"ja" spec
      { title = "Catalog"; count = 4l }
  in
  let html_override = Http.Response.body_string resp_override in
  Alcotest.(check int)
    "default_lang not called when explicit ~lang passed" 1 !lang_calls;
  Alcotest.(check int) "default_head still called for HTML render" 2 !head_calls;
  Alcotest.(check bool)
    "explicit lang overrides default_lang" true
    (contains_substring ~haystack:html_override ~needle:"<html lang=\"ja\">");
  (* 3. Root_view.props.head composes cleanly with SSR head nodes *)
  let ssr_html =
    Inertia.Root_view.render
      {
        app_id = "app";
        escaped_page_json = "{}";
        title = "Fallback";
        entry_js = "/build/assets/app.js";
        entry_css = [ "/build/assets/app.css" ];
        dev_vite_origin = None;
        react_refresh = false;
        lang = "de";
        body_class = "cm-body ssr-page";
        head =
          [ H.meta [ H.attr "property" "og:site_name"; H.content "Camavel" ] ];
        ssr =
          Some
            {
              head =
                [
                  "<title>SSR Title</title>";
                  "<meta name=\"ssr-meta\" content=\"1\">";
                ];
              body_html =
                "<div data-server-rendered=\"true\" id=\"app\"><p>Hi</p></div>";
            };
      }
  in
  Alcotest.(check bool)
    "SSR title omits fallback title" false
    (contains_substring ~haystack:ssr_html ~needle:"<title>Fallback</title>");
  Alcotest.(check bool)
    "SSR preserves server head and ssr head" true
    (contains_substring ~haystack:ssr_html
       ~needle:"<meta property=\"og:site_name\" content=\"Camavel\">"
    && contains_substring ~haystack:ssr_html ~needle:"<title>SSR Title</title>"
    && contains_substring ~haystack:ssr_html
         ~needle:"<meta name=\"ssr-meta\" content=\"1\">"
    && contains_substring ~haystack:ssr_html ~needle:"<html lang=\"de\">"
    && contains_substring ~haystack:ssr_html
         ~needle:"<body class=\"cm-body ssr-page\">")

let test_head_lang_body_class_escaping_and_xhr_isolation () =
  Eio_main.run @@ fun stdenv ->
  let session = make_session stdenv in
  let assets =
    Inertia.Vite.test_stub ~asset_version:"v1-escape"
      ~entry_js:"/build/assets/app.js"
      ~entry_css:[ "/build/assets/app.css" ]
      ()
  in
  let default_head_calls = ref 0 in
  let default_lang_calls = ref 0 in
  let module H = Camavel_html in
  let config =
    Inertia.Config.make
      ~asset_version:(fun () -> assets.asset_version)
      ~default_head:(fun _req ->
        incr default_head_calls;
        [ H.meta [ H.name "default-tag"; H.content "a&b" ] ])
      ~default_lang:(fun _req _sess ->
        incr default_lang_calls;
        "en-US")
      assets
  in
  let spec = Inertia.Page.make ~component:"Share/Show" ~props:sample_contract in
  let hostile_lang = "en\" onclick=\"alert(1)" in
  let hostile_body_class = "cm-body\"><script>alert(2)</script>" in
  let hostile_head =
    [
      H.meta
        [
          H.attr "property" "og:description";
          H.content "Gift for \"Alice\" & <Bob> 'quoted'";
        ];
      H.script
        [ H.type_ "application/ld+json" ]
        [
          H.raw_trusted
            (Inertia.escape_json_for_script
               (`Assoc
                  [ ("note", `String "</script><script>alert(3)</script>") ]));
        ];
    ]
  in
  (* 1. Initial HTML properly escapes hostile lang, body_class, and head nodes *)
  let req_html = Http.Request.make_test GET "/share/abc" in
  let resp_html =
    Inertia.render ~config ~session ~req:req_html ~title:"Share"
      ~lang:hostile_lang ~body_class:hostile_body_class ~head:hostile_head spec
      { title = "Gift"; count = 1l }
  in
  let html = Http.Response.body_string resp_html in
  Alcotest.(check bool)
    "hostile lang attribute escaped" true
    (contains_substring ~haystack:html
       ~needle:"<html lang=\"en&quot; onclick=&quot;alert(1)\">");
  Alcotest.(check bool)
    "hostile body_class attribute escaped" true
    (contains_substring ~haystack:html
       ~needle:
         "<body \
          class=\"cm-body&quot;&gt;&lt;script&gt;alert(2)&lt;/script&gt;\">");
  Alcotest.(check bool)
    "hostile og:description escaped" true
    (contains_substring ~haystack:html
       ~needle:
         "<meta property=\"og:description\" content=\"Gift for \
          &quot;Alice&quot; &amp; &lt;Bob&gt; &#39;quoted&#39;\">");
  Alcotest.(check bool)
    "no raw </script> tag breakout inside JSON-LD head node" false
    (contains_substring ~haystack:html ~needle:"</script><script>alert(3)");
  Alcotest.(check bool)
    "JSON-LD closing script tag escaped as <\\/script>" true
    (contains_substring ~haystack:html
       ~needle:"{\"note\":\"<\\/script><script>alert(3)<\\/script>\"}");
  (* 2. XHR Inertia JSON visit does not mutate JSON payload or invoke HTML-only resolvers *)
  default_head_calls := 0;
  default_lang_calls := 0;
  let req_xhr =
    Http.Request.make_test ~headers:[ ("X-Inertia", "true") ] GET "/share/abc"
  in
  let resp_xhr_plain =
    Inertia.render ~config ~session ~req:req_xhr ~title:"Share" spec
      { title = "Gift"; count = 1l }
  in
  let resp_xhr_with_head =
    Inertia.render ~config ~session ~req:req_xhr ~title:"Share" ~lang:"fr"
      ~body_class:"custom-body" ~head:hostile_head spec
      { title = "Gift"; count = 1l }
  in
  Alcotest.(check int)
    "default_head not invoked on XHR Inertia visits" 0 !default_head_calls;
  Alcotest.(check int)
    "default_lang not invoked on XHR Inertia visits" 0 !default_lang_calls;
  let json_plain = Http.Response.body_string resp_xhr_plain in
  let json_with_head = Http.Response.body_string resp_xhr_with_head in
  Alcotest.(check string)
    "XHR JSON body identical regardless of lang/body_class/head" json_plain
    json_with_head;
  let parsed = Yojson.Safe.from_string json_with_head in
  let keys =
    match parsed with
    | `Assoc kvs -> List.map fst kvs
    | _ -> Alcotest.fail "Expected JSON object"
  in
  Alcotest.(check bool)
    "XHR JSON has no lang, body_class, or head keys" false
    (List.mem "lang" keys || List.mem "body_class" keys || List.mem "head" keys)

let test_ssr_parse_sanitize_health_and_dispatcher () =
  let error = Result.is_error in
  List.iter
    (fun raw ->
      Alcotest.(check bool)
        ("rejects SSR transport " ^ raw)
        true
        (error (Inertia.Ssr.parse_transport raw)))
    [
      "";
      "http://";
      "http://127.0.0.1:70000/render";
      "http://127.0.0.1:0/render";
      "http://user:pass@127.0.0.1:13714/render";
      "http://127.0.0.1:13714/render\r\nX: y";
      "unix://";
      "unix://relative.sock";
      "unix:///";
      "https://127.0.0.1:13714/render";
    ];
  (match Inertia.Ssr.parse_transport "http://127.0.0.1:13714" with
  | Ok (Inertia.Ssr.Http_loopback { path = "/render"; _ }) -> ()
  | _ -> Alcotest.fail "default render path expected");
  (match Inertia.Ssr.parse_transport "http://127.0.0.1:13714/custom" with
  | Ok (Inertia.Ssr.Http_loopback { path = "/custom"; _ }) -> ()
  | _ -> Alcotest.fail "custom render path expected");
  (match
     Inertia.Ssr.parse_transport ~allow_remote:true "http://[::1]:9000/x"
   with
  | Ok (Inertia.Ssr.Http_loopback { port = 9000; path = "/x"; _ }) -> ()
  | _ -> Alcotest.fail "remote IPv6 transport expected");
  (match Inertia.Ssr.parse_transport "unix:///tmp/ssr.sock/app" with
  | Ok
      (Inertia.Ssr.Unix_socket
         { socket_path = "/tmp/ssr.sock/app"; path = "/render" }) ->
      ()
  | _ -> Alcotest.fail "Unix socket path expected");

  List.iter
    (fun raw ->
      Alcotest.(check bool)
        ("rejects SSR body " ^ raw)
        true
        (error (Inertia.Ssr.sanitize_ssr_body ~app_id:"app" raw)))
    [
      "";
      "<section id=\"app\">x</section>";
      "<div id=\"other\">x</div>";
      "<div id=\"app\">x</div> trailing";
      "<div id=\"app\">unclosed";
      "<script data-page=\"app\">{}</script><div id=\"app\">x</div><script \
       data-page=\"app\">{}</script>";
    ];
  (match
     Inertia.Ssr.sanitize_ssr_body ~app_id:"app"
       "<div id='app' class='x'>ok</div>"
   with
  | Ok cleaned ->
      Alcotest.(check string)
        "single-quoted root preserved" "<div id='app' class='x'>ok</div>"
        cleaned
  | Error msg -> Alcotest.fail ("single-quoted root rejected: " ^ msg));

  List.iter
    (fun (reason, expected) ->
      Alcotest.(check string)
        ("reason " ^ expected) expected
        (Inertia.Ssr.reason_to_string reason))
    [
      (Inertia.Ssr.Timeout { timeout_ms = 42 }, "timeout (42ms)");
      (Inertia.Ssr.Transport_error "boom", "transport_error: boom");
      (Inertia.Ssr.Http_status 502, "http_status (502)");
      ( Inertia.Ssr.Response_too_large { max_bytes = 10 },
        "response_too_large (> 10 bytes)" );
      (Inertia.Ssr.Invalid_json "bad", "invalid_json: bad");
      (Inertia.Ssr.Malformed_body "bad", "malformed_body: bad");
      (Inertia.Ssr.Circuit_open, "circuit_open");
    ];

  Eio_main.run @@ fun stdenv ->
  let clock = stdenv#clock in
  let body_ok =
    "{\"head\":[\"<meta name=\\\"x\\\">\"],\"body\":\"<div \
     id=\\\"app\\\"><p>ok</p></div>\"}"
  in
  let render ?(exclude_prefixes = []) ?(on_fallback = fun _ -> ()) dispatcher =
    let cfg =
      Inertia.Ssr.make_with_dispatcher ~clock ~exclude_prefixes ~on_fallback
        dispatcher
    in
    ( cfg,
      Inertia.Ssr.render cfg ~app_id:"app" ~component:"Posts/Index"
        ~url:"/posts" `Null )
  in
  let _, outcome = render (fun _ -> Ok (200, body_ok)) in
  (match outcome with
  | Inertia.Ssr.Rendered payload ->
      Alcotest.(check int) "SSR head count" 1 (List.length payload.head);
      Alcotest.(check string)
        "SSR body" "<div id=\"app\"><p>ok</p></div>" payload.body_html
  | _ -> Alcotest.fail "expected rendered SSR payload");
  let _, skipped =
    render ~exclude_prefixes:[ "/posts" ] (fun _ ->
        Alcotest.fail "excluded prefix dispatched")
  in
  Alcotest.(check bool)
    "excluded SSR is Skipped" true
    (skipped = Inertia.Ssr.Skipped);

  let fallback_reason dispatcher =
    match render dispatcher with
    | _, Inertia.Ssr.Fallback ev -> ev.reason
    | _ -> Alcotest.fail "expected SSR fallback"
  in
  let reason_invalid_json = fallback_reason (fun _ -> Ok (200, "not-json")) in
  Alcotest.(check string)
    "invalid SSR JSON fallback" "invalid_json"
    (match reason_invalid_json with
    | Inertia.Ssr.Invalid_json _ -> "invalid_json"
    | _ -> "other");
  (match fallback_reason (fun _ -> Ok (200, "[]")) with
  | Inertia.Ssr.Invalid_json _ -> ()
  | _ -> Alcotest.fail "non-object SSR JSON expected Invalid_json");
  (match
     fallback_reason (fun _ ->
         Ok (200, "{\"head\":[1],\"body\":\"<div id=\\\"app\\\"></div>\"}"))
   with
  | Inertia.Ssr.Invalid_json _ -> ()
  | _ -> Alcotest.fail "non-string SSR head expected Invalid_json");
  (match
     fallback_reason (fun _ ->
         Ok (200, "{\"head\":[],\"body\":\"<section></section>\"}"))
   with
  | Inertia.Ssr.Malformed_body _ -> ()
  | _ -> Alcotest.fail "malformed SSR body expected");
  (match fallback_reason (fun _ -> Ok (500, body_ok)) with
  | Inertia.Ssr.Http_status 500 -> ()
  | _ -> Alcotest.fail "HTTP 500 SSR expected");
  (match fallback_reason (fun _ -> Error "transport down") with
  | Inertia.Ssr.Transport_error "transport down" -> ()
  | _ -> Alcotest.fail "transport failure expected");

  let cfg_health =
    Inertia.Ssr.make_with_dispatcher ~clock (fun json ->
        match Yojson.Safe.Util.(json |> member "_health" |> to_bool_option) with
        | Some true -> Ok (200, "{\"status\":\"OK\"}")
        | _ -> Ok (200, body_ok))
  in
  (match Inertia.Ssr.health_check cfg_health with
  | Ok () -> ()
  | Error e ->
      Alcotest.fail ("health check failed: " ^ Inertia.Ssr.reason_to_string e));
  let cfg_bad_health =
    Inertia.Ssr.make_with_dispatcher ~clock (fun _ -> Ok (503, "no"))
  in
  (match Inertia.Ssr.health_check cfg_bad_health with
  | Error (Inertia.Ssr.Http_status 503) -> ()
  | _ -> Alcotest.fail "health 503 expected");
  let cfg_bad_health_json =
    Inertia.Ssr.make_with_dispatcher ~clock (fun _ -> Ok (200, "not-json"))
  in
  (match Inertia.Ssr.health_check cfg_bad_health_json with
  | Error (Inertia.Ssr.Invalid_json _) -> ()
  | _ -> Alcotest.fail "health invalid JSON expected");

  let fallback_count = ref 0 in
  let cfg_open =
    Inertia.Ssr.make_with_dispatcher ~clock ~failure_threshold:1
      ~on_fallback:(fun _ -> incr fallback_count)
      (fun _ -> Ok (500, "no"))
  in
  ignore
    (Inertia.Ssr.render cfg_open ~app_id:"app" ~component:"C" ~url:"/x" `Null);
  Alcotest.(check bool)
    "circuit opened" true
    (Inertia.Ssr.circuit_state cfg_open = Inertia.Ssr.Open);
  (match
     Inertia.Ssr.render cfg_open ~app_id:"app" ~component:"C" ~url:"/x" `Null
   with
  | Inertia.Ssr.Fallback { reason = Inertia.Ssr.Circuit_open; _ } -> ()
  | _ -> Alcotest.fail "open circuit expected Circuit_open fallback");
  Alcotest.(check int) "fallback callback fired twice" 2 !fallback_count

let test_ssr_http_error_branches () =
  Eio_main.run @@ fun stdenv ->
  let net = stdenv#net in
  let clock = stdenv#clock in
  let serve_raw raw fn =
    Eio.Switch.run @@ fun sw ->
    let sock =
      Eio.Net.listen net ~sw ~backlog:4 ~reuse_addr:true
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    in
    let port =
      match Eio.Net.listening_addr sock with
      | `Tcp (_, p) -> p
      | _ -> Alcotest.fail "expected TCP listener"
    in
    Eio.Fiber.fork ~sw (fun () ->
        let flow, _ = Eio.Net.accept ~sw sock in
        let reader = Eio.Buf_read.of_flow ~max_size:65_536 flow in
        let content_length = ref 0 in
        let strip_cr line =
          let len = String.length line in
          if len > 0 && line.[len - 1] = '\r' then String.sub line 0 (len - 1)
          else line
        in
        let rec headers () =
          let line = strip_cr (Eio.Buf_read.line reader) in
          if line <> "" then (
            (match String.index_opt line ':' with
            | Some idx ->
                let k =
                  String.lowercase_ascii (String.trim (String.sub line 0 idx))
                in
                if k = "content-length" then
                  content_length :=
                    Option.value ~default:0
                      (int_of_string_opt
                         (String.trim
                            (String.sub line (idx + 1)
                               (String.length line - idx - 1))))
            | None -> ());
            headers ())
        in
        headers ();
        if !content_length > 0 then
          ignore (Eio.Buf_read.take !content_length reader);
        Eio.Flow.copy_string raw flow;
        Eio.Flow.shutdown flow `Send);
    Fun.protect
      ~finally:(fun () -> try Eio.Net.close sock with _ -> ())
      (fun () -> fn port)
  in
  let render port =
    let transport =
      Result.get_ok
        (Inertia.Ssr.parse_transport
           (Printf.sprintf "http://127.0.0.1:%d/render" port))
    in
    let cfg =
      Inertia.Ssr.make ~net ~clock ~transport ~timeout_ms:500
        ~max_response_bytes:1024 ()
    in
    Inertia.Ssr.render cfg ~app_id:"app" ~component:"C" ~url:"/" `Null
  in
  let expect_fallback label expected raw =
    serve_raw raw @@ fun port ->
    match render port with
    | Inertia.Ssr.Fallback ev ->
        let reason = Inertia.Ssr.reason_to_string ev.reason in
        Alcotest.(check bool)
          (label ^ " reason " ^ reason)
          true
          (let n = String.length expected in
           let rec scan i =
             i + n <= String.length reason
             && (String.sub reason i n = expected || scan (i + 1))
           in
           scan 0)
    | _ -> Alcotest.fail (label ^ ": expected fallback")
  in
  expect_fallback "malformed status" "transport_error" "garbage\r\n\r\n";
  expect_fallback "negative content length" "transport_error"
    "HTTP/1.1 200 OK\r\nContent-Length: -1\r\n\r\n";
  expect_fallback "negative chunk" "transport_error"
    "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n-1\r\nx\r\n0\r\n\r\n";
  expect_fallback "truncated body" "transport_error"
    "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nab";
  expect_fallback "response too large" "response_too_large"
    ("HTTP/1.1 200 OK\r\nContent-Length: 2048\r\n\r\n" ^ String.make 2048 'x');
  expect_fallback "http 500" "http_status" "HTTP/1.1 500 Nope\r\n\r\n";
  (* Health check error branches. *)
  serve_raw "HTTP/1.1 200 OK\r\nContent-Length: 4\r\n\r\nnope" @@ fun port ->
  let transport =
    Result.get_ok
      (Inertia.Ssr.parse_transport
         (Printf.sprintf "http://127.0.0.1:%d/render" port))
  in
  let cfg = Inertia.Ssr.make ~net ~clock ~transport ~timeout_ms:500 () in
  (match Inertia.Ssr.health_check cfg with
  | Error (Inertia.Ssr.Invalid_json _) -> ()
  | Error e ->
      Alcotest.fail ("health invalid JSON: " ^ Inertia.Ssr.reason_to_string e)
  | Ok () -> Alcotest.fail "health accepted non-JSON");
  serve_raw "HTTP/1.1 503 Oops\r\n\r\n" @@ fun port ->
  let transport =
    Result.get_ok
      (Inertia.Ssr.parse_transport
         (Printf.sprintf "http://127.0.0.1:%d/render" port))
  in
  let cfg = Inertia.Ssr.make ~net ~clock ~transport ~timeout_ms:500 () in
  match Inertia.Ssr.health_check cfg with
  | Error (Inertia.Ssr.Http_status 503) -> ()
  | _ -> Alcotest.fail "health 503 expected"

let () =
  Alcotest.run "test_camavel_inertia"
    [
      ( "protocol",
        [
          Alcotest.test_case "initial HTML boot and XHR JSON visit" `Quick
            test_initial_html_boot_and_xhr_visit;
          Alcotest.test_case "top-level flash, sharedProps, 303, 409" `Quick
            test_flash_shared_303_and_409;
          Alcotest.test_case
            "partial reloads, error bags, safe Referer, BigInt flags" `Quick
            test_partial_reloads_error_bags_referer_and_bigint;
          Alcotest.test_case
            "HTTPS :443 authority, dropped Origin fallback, HTML boot partial \
             guard"
            `Quick test_authority_https_and_non_inertia_partial;
          Alcotest.test_case
            "per-request head nodes, lang, and body_class defaults and \
             overrides"
            `Quick test_head_lang_body_class_defaults_and_overrides;
          Alcotest.test_case
            "Config default_head and default_lang resolvers and SSR head \
             composition"
            `Quick test_default_head_and_default_lang_resolvers;
          Alcotest.test_case
            "head, lang, and body_class HTML escaping and XHR JSON isolation"
            `Quick test_head_lang_body_class_escaping_and_xhr_isolation;
        ] );
      ( "ssr",
        [
          Alcotest.test_case "transport validation and HTML body sanitizer"
            `Quick test_ssr_transport_and_sanitizer;
          Alcotest.test_case
            "bounded timeout, size cap, and atomic circuit breaker transitions"
            `Quick test_ssr_timeout_cap_and_circuit_breaker;
          Alcotest.test_case "cancelled probe releases the slot" `Quick
            test_ssr_cancelled_probe_releases_slot;
          Loopback_case.test_case
            "live Eio loopback TCP (chunked) and Unix socket round-trips" `Quick
            test_ssr_live_tcp_and_unix_wrapped;
          Alcotest.test_case
            "transport, sanitizer, health, and dispatcher edge cases" `Quick
            test_ssr_parse_sanitize_health_and_dispatcher;
          Loopback_case.test_case "HTTP parser and health error branches" `Quick
            test_ssr_http_error_branches;
        ] );
      ( "vite",
        [
          Alcotest.test_case "Vite manifest loader, dev mode, and test_stub"
            `Quick test_vite_manifest_and_dev_mode;
        ] );
    ]
