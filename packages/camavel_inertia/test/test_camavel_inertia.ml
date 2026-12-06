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
        ] );
      ( "vite",
        [
          Alcotest.test_case "Vite manifest loader, dev mode, and test_stub"
            `Quick test_vite_manifest_and_dev_mode;
        ] );
    ]
