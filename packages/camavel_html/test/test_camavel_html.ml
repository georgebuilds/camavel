module H = Camavel_html
module Hx = Camavel_html.Hx
module Route = Camavel_shared.Route
module Ids = Camavel_shared.Ids
module Http = Camavel_http

let hostile_fragments =
  [|
    "<script>alert(1)</script>";
    "</script><img src=x onerror=alert(1)>";
    "</SCRIPT >";
    "<!-- -->";
    "\" autofocus onfocus=\"alert(1)";
    "' onmouseover='alert(1)";
    "&lt;script&gt;";
    "javascript:alert(1)";
    "\x00\r\n\t";
    "\xe2\x80\xa8";
    "\xe2\x80\xa9";
    "\xe2\x80\xaeRTL\xf0\x9f\x90\xaa";
  |]

let gen_adversarial =
  QCheck2.Gen.(
    oneof_weighted
      [
        (3, oneof_array hostile_fragments);
        (4, map2 ( ^ ) (oneof_array hostile_fragments) string);
        (3, string);
      ])

let contains_substring ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec scan i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else scan (i + 1)
  in
  nlen = 0 || scan 0

let decode_html_entities s =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len then Buffer.contents buf
    else if i + 5 <= len && String.sub s i 5 = "&amp;" then (
      Buffer.add_char buf '&';
      loop (i + 5))
    else if i + 4 <= len && String.sub s i 4 = "&lt;" then (
      Buffer.add_char buf '<';
      loop (i + 4))
    else if i + 4 <= len && String.sub s i 4 = "&gt;" then (
      Buffer.add_char buf '>';
      loop (i + 4))
    else if i + 6 <= len && String.sub s i 6 = "&quot;" then (
      Buffer.add_char buf '"';
      loop (i + 6))
    else if i + 5 <= len && String.sub s i 5 = "&#39;" then (
      Buffer.add_char buf '\'';
      loop (i + 5))
    else (
      Buffer.add_char buf s.[i];
      loop (i + 1))
  in
  loop 0

let prop_text_escaped =
  QCheck2.Test.make ~count:1000 ~name:"txt/escape_html escapes markup (1000)"
    gen_adversarial (fun payload ->
      let rendered = H.to_string (H.p [] [ H.txt payload ]) in
      let inner = String.sub rendered 3 (String.length rendered - 7) in
      let direct = H.escape_html payload in
      String.equal inner direct
      && (not (String.contains inner '<'))
      && (not (String.contains inner '>'))
      && String.equal (decode_html_entities inner) payload)

let prop_attr_escaped =
  QCheck2.Test.make ~count:1000
    ~name:"escape_attr escapes quotes and brackets (1000)" gen_adversarial
    (fun payload ->
      let rendered = H.to_string (H.input [ H.value payload ]) in
      let prefix = "<input value=\"" in
      let suffix = "\">" in
      let plen = String.length prefix and slen = String.length suffix in
      String.length rendered >= plen + slen
      && String.sub rendered 0 plen = prefix
      && String.sub rendered (String.length rendered - slen) slen = suffix
      &&
      let body =
        String.sub rendered plen (String.length rendered - plen - slen)
      in
      String.equal body (H.escape_attr payload)
      && (not (String.contains body '"'))
      && (not (String.contains body '<'))
      && (not (String.contains body '>'))
      && String.equal (decode_html_entities body) payload)

let prop_json_script_safe_and_roundtrips =
  QCheck2.Test.make ~count:1000
    ~name:
      "escape_json_for_script blocks breakouts and round-trips RFC 8259 (1000)"
    gen_adversarial (fun payload ->
      let raw_json =
        Yojson.Safe.to_string (`Assoc [ ("title", `String payload) ])
      in
      let rendered = H.to_string (H.json_script ~id:"page" ~raw_json ()) in
      let prefix = "<script type=\"application/json\" id=\"page\">" in
      let suffix = "</script>" in
      let plen = String.length prefix and slen = String.length suffix in
      let inner =
        String.sub rendered plen (String.length rendered - plen - slen)
      in
      let lower_inner = String.lowercase_ascii inner in
      let no_breakout =
        H.is_safe_script_json inner
        && (not (contains_substring ~haystack:lower_inner ~needle:"</"))
        && (not (contains_substring ~haystack:inner ~needle:"<!--"))
        && (not (contains_substring ~haystack:inner ~needle:"\xe2\x80\xa8"))
        && not (contains_substring ~haystack:inner ~needle:"\xe2\x80\xa9")
      in
      let roundtrips =
        match Yojson.Safe.from_string inner with
        | `Assoc [ ("title", `String decoded) ] -> String.equal decoded payload
        | _ -> false
      in
      no_breakout && roundtrips)

let prop_hx_headers_valid_json =
  QCheck2.Test.make ~count:1000
    ~name:"Hx.headers always emits valid HTML-escaped JSON (1000)"
    gen_adversarial (fun token ->
      let html =
        H.to_string (H.form [ Hx.headers [ ("X-CSRF-Token", token) ] ] [])
      in
      let prefix = "<form hx-headers=\"" in
      let suffix = "\"></form>" in
      let plen = String.length prefix and slen = String.length suffix in
      if
        String.length html < plen + slen
        || String.sub html 0 plen <> prefix
        || String.sub html (String.length html - slen) slen <> suffix
      then false
      else
        let attr_body =
          String.sub html plen (String.length html - plen - slen)
        in
        let no_unescaped =
          (not (String.contains attr_body '"'))
          && not (String.contains attr_body '<')
        in
        let decoded_json = decode_html_entities attr_body in
        let valid_roundtrip =
          match Yojson.Safe.from_string decoded_json with
          | `Assoc [ ("X-CSRF-Token", `String roundtripped) ] ->
              String.equal roundtripped token
          | _ -> false
        in
        no_unescaped && valid_roundtrip)

let test_deterministic_guards () =
  let assert_invalid_arg label f =
    match f () with
    | exception Invalid_argument _ -> ()
    | _ -> Alcotest.fail ("Expected Invalid_argument for: " ^ label)
  in
  assert_invalid_arg "javascript: external href" (fun () ->
      ignore (H.unsafe_external_href "  JaVaScRiPt:alert(1)"));
  assert_invalid_arg "tab-obfuscated javascript: href" (fun () ->
      ignore (H.unsafe_external_href "java\tscript:alert(1)"));
  assert_invalid_arg "data: external href" (fun () ->
      ignore (H.unsafe_external_href "data:text/html,<script>alert(1)</script>"));
  assert_invalid_arg "vbscript: external href" (fun () ->
      ignore (H.unsafe_external_href "vbscript:msgbox(1)"));
  assert_invalid_arg "void element with children" (fun () ->
      ignore (H.el "input" [] [ H.txt "bad" ]));
  assert_invalid_arg "tag name injection" (fun () ->
      ignore (H.el "div onclick=alert(1)" [] []));
  assert_invalid_arg "empty tag name" (fun () -> ignore (H.el "" [] []));
  assert_invalid_arg "numeric leading tag name" (fun () ->
      ignore (H.el "1div" [] []));
  let custom_el = H.to_string (H.el "my-widget" [] [ H.txt "ok" ]) in
  Alcotest.(check string)
    "valid custom element tag allowed" "<my-widget>ok</my-widget>" custom_el;
  assert_invalid_arg "non-void element as void_el" (fun () ->
      ignore (H.void_el "div" []));
  assert_invalid_arg "empty attribute name" (fun () -> ignore (H.attr "" "x"));
  assert_invalid_arg "attribute name injection" (fun () ->
      ignore (H.attr "id=\"x\" onclick" "alert(1)"));
  assert_invalid_arg "preescaped_json_script rejects </script>" (fun () ->
      ignore
        (H.preescaped_json_script ~id:"page" ~escaped_json:{|{"x":"</script>"}|}
           ()));
  assert_invalid_arg "preescaped_json_script rejects <!--" (fun () ->
      ignore
        (H.preescaped_json_script ~id:"page" ~escaped_json:{|{"x":"<!--"}|} ()));
  assert_invalid_arg "preescaped_json_script rejects U+2028" (fun () ->
      ignore
        (H.preescaped_json_script ~id:"page"
           ~escaped_json:"{\"x\":\"\xe2\x80\xa8\"}" ()));
  assert_invalid_arg "preescaped_json_script rejects U+2029" (fun () ->
      ignore
        (H.preescaped_json_script ~id:"page"
           ~escaped_json:"{\"x\":\"\xe2\x80\xa9\"}" ()));
  let safe_ext =
    H.to_string
      (H.a [ H.unsafe_external_href "https://ocaml.org" ] [ H.txt "OCaml" ])
  in
  Alcotest.(check string)
    "https external link allowed" "<a href=\"https://ocaml.org\">OCaml</a>"
    safe_ext;
  let trusted = H.to_string (H.raw_trusted "<b>trusted</b>") in
  Alcotest.(check string) "raw_trusted emits verbatim" "<b>trusted</b>" trusted

let test_routes_csrf_and_forms () =
  Eio_main.run @@ fun stdenv ->
  let store = Http.Session.Store.in_memory () in
  let session = store.load_or_create ~clock:stdenv#clock ~cookie_value:None in
  let csrf_tok = Http.Csrf.token session in
  let tok_str = Http.Csrf.token_to_string csrf_tok in
  let post_param = Route.Param.id ~name:"post_id" (module Ids.Post_id) in
  let r_get =
    Route.make ~name:"posts.index" ~group:Route.Group.Web ~meth:Route.Method.GET
      ~access:Route.Auth.Authenticated (Route.Path.s "posts")
  in
  let r_post =
    Route.make ~name:"posts.store" ~group:Route.Group.Web
      ~meth:Route.Method.POST ~access:Route.Auth.Authenticated
      (Route.Path.s "posts")
  in
  let r_patch =
    Route.make ~name:"posts.update" ~group:Route.Group.Web
      ~meth:Route.Method.PATCH ~access:Route.Auth.Authenticated
      Route.Path.(s "posts" /: post_param)
  in
  let r_delete =
    Route.make ~name:"posts.delete" ~group:Route.Group.Web
      ~meth:Route.Method.DELETE ~access:Route.Auth.Authenticated
      Route.Path.(s "posts" /: post_param)
  in
  let pid = Result.get_ok (Ids.Post_id.of_string "pst_42") in
  let link_html =
    H.to_string (H.a_route ~attrs:[ H.class_ "nav" ] r_get () [ H.txt "Posts" ])
  in
  Alcotest.(check string)
    "a_route renders typed link" "<a href=\"/posts\" class=\"nav\">Posts</a>"
    link_html;
  let abs_html =
    H.to_string
      (H.a
         [ H.absolute_href_route ~base_url:"https://camavel.test/" r_get () ]
         [ H.txt "Posts" ])
  in
  Alcotest.(check string)
    "absolute_href_route strips trailing slash"
    "<a href=\"https://camavel.test/posts\">Posts</a>" abs_html;
  let csrf_html = H.to_string (H.csrf_input csrf_tok) in
  Alcotest.(check string)
    "csrf_input hidden field"
    (Printf.sprintf "<input type=\"hidden\" name=\"_csrf\" value=\"%s\">"
       tok_str)
    csrf_html;
  let get_form =
    H.to_string (H.form_route ~csrf:csrf_tok r_get () [ H.txt "search" ])
  in
  Alcotest.(check string)
    "GET form_route omits _csrf and _method"
    "<form method=\"get\" action=\"/posts\">search</form>" get_form;
  let post_form =
    H.to_string (H.form_route ~csrf:csrf_tok r_post () [ H.txt "create" ])
  in
  Alcotest.(check bool)
    "POST form_route prepends _csrf" true
    (contains_substring ~haystack:post_form ~needle:"name=\"_csrf\""
    && not (contains_substring ~haystack:post_form ~needle:"name=\"_method\""));
  let patch_form =
    H.to_string
      (H.form_route ~csrf:csrf_tok
         ~attrs:[ H.hx_patch r_patch pid ]
         r_patch pid
         [ H.txt "save" ])
  in
  Alcotest.(check bool)
    "PATCH form_route prepends _csrf and _method=PATCH" true
    (contains_substring ~haystack:patch_form
       ~needle:"method=\"post\" action=\"/posts/pst_42\""
    && contains_substring ~haystack:patch_form ~needle:"name=\"_csrf\""
    && contains_substring ~haystack:patch_form
         ~needle:"<input type=\"hidden\" name=\"_method\" value=\"PATCH\">"
    && contains_substring ~haystack:patch_form
         ~needle:"hx-patch=\"/posts/pst_42\"");
  let delete_form =
    H.to_string (H.form_route ~csrf:csrf_tok r_delete pid [ H.txt "del" ])
  in
  Alcotest.(check bool)
    "DELETE form_route prepends _method=DELETE" true
    (contains_substring ~haystack:delete_form
       ~needle:"<input type=\"hidden\" name=\"_method\" value=\"DELETE\">")

let test_htmx_helpers_and_detectors () =
  Eio_main.run @@ fun stdenv ->
  let store = Http.Session.Store.in_memory () in
  let session = store.load_or_create ~clock:stdenv#clock ~cookie_value:None in
  let csrf_tok = Http.Csrf.token session in
  let r_get =
    Route.make ~name:"html.posts.index" ~group:Route.Group.Web
      ~meth:Route.Method.GET ~access:Route.Auth.Authenticated
      Route.Path.(s "html" / "posts")
  in
  let rendered =
    H.to_string
      (H.button
         [
           H.hx_get r_get ();
           H.hx_target "#panel";
           H.hx_swap `Outer_html;
           H.hx_select "#inner";
           H.hx_push_url (`Path "/html/posts");
           Hx.csrf_header csrf_tok;
           Hx.confirm "Proceed?";
           Hx.boost true;
           Hx.trigger "click";
           Hx.indicator "#spin";
           Hx.disabled_elt "this";
         ]
         [ H.txt "Load" ])
  in
  Alcotest.(check bool)
    "hx attributes emitted" true
    (contains_substring ~haystack:rendered ~needle:"hx-get=\"/html/posts\""
    && contains_substring ~haystack:rendered ~needle:"hx-target=\"#panel\""
    && contains_substring ~haystack:rendered ~needle:"hx-swap=\"outerHTML\""
    && contains_substring ~haystack:rendered ~needle:"hx-select=\"#inner\""
    && contains_substring ~haystack:rendered
         ~needle:"hx-push-url=\"/html/posts\""
    && contains_substring ~haystack:rendered ~needle:"hx-confirm=\"Proceed?\""
    && contains_substring ~haystack:rendered ~needle:"hx-boost=\"true\""
    && contains_substring ~haystack:rendered ~needle:"X-CSRF-Token");
  let req_plain = Http.Request.make_test GET "/html/posts" in
  Alcotest.(check bool) "plain not htmx" false (H.is_htmx req_plain);
  Alcotest.(check bool)
    "plain not fragment" false
    (H.is_htmx_fragment req_plain);
  let req_hx =
    Http.Request.make_test
      ~headers:
        [
          ("HX-Request", "true");
          ("HX-Target", "post-edit-panel");
          ("HX-Trigger-Name", "save_btn");
        ]
      PATCH "/html/posts/pst_1"
  in
  Alcotest.(check bool) "hx is_htmx" true (H.is_htmx req_hx);
  Alcotest.(check bool) "hx not boosted" false (H.is_htmx_boosted req_hx);
  Alcotest.(check bool) "hx is_fragment" true (H.is_htmx_fragment req_hx);
  Alcotest.(check (option string))
    "hx target_id" (Some "post-edit-panel") (Hx.target_id req_hx);
  Alcotest.(check (option string))
    "hx trigger_name" (Some "save_btn") (Hx.trigger_name req_hx);
  let req_boosted =
    Http.Request.make_test
      ~headers:[ ("HX-Request", "true"); ("HX-Boosted", "true") ]
      GET "/html/posts"
  in
  Alcotest.(check bool) "boosted is_htmx" true (H.is_htmx req_boosted);
  Alcotest.(check bool)
    "boosted is_boosted" true
    (H.is_htmx_boosted req_boosted);
  Alcotest.(check bool)
    "boosted is not fragment" false
    (H.is_htmx_fragment req_boosted);
  let resp =
    Http.Response.empty Http.Status.ok
    |> Hx.with_redirect "/login" |> Hx.with_retarget "#err"
    |> Hx.with_reswap `Text_content
  in
  Alcotest.(check (option string))
    "HX-Redirect" (Some "/login")
    (Http.Response.header resp "HX-Redirect");
  Alcotest.(check (option string))
    "HX-Retarget" (Some "#err")
    (Http.Response.header resp "HX-Retarget");
  Alcotest.(check (option string))
    "HX-Reswap" (Some "textContent")
    (Http.Response.header resp "HX-Reswap")

let test_layout_and_forms_partials () =
  let r_home =
    Route.make ~name:"posts.index" ~group:Route.Group.Web ~meth:Route.Method.GET
      ~access:Route.Auth.Authenticated (Route.Path.s "posts")
  in
  let doc =
    H.Layout.document_shell
      {
        lang = "en";
        title = "Edit <Post>";
        stylesheets = [ "/assets/app.css" ];
        scripts_defer = [ "/assets/htmx.min.js" ];
        brand_title = "Camavel Starter";
        brand_href = H.href_route r_home ();
        badge = Some "HTMX";
        principal_email = Some "ada@example.com";
        nav_links =
          [
            {
              label = "Posts";
              href_attr = H.href_route r_home ();
              active = true;
            };
          ];
        flash_success = Some "Saved!";
        flash_error = None;
      }
      [ H.h1 [] [ H.txt "Workspace" ] ]
  in
  Alcotest.(check bool)
    "document starts with DOCTYPE" true
    (String.starts_with ~prefix:"<!DOCTYPE html>" doc);
  Alcotest.(check bool)
    "layout escapes title and renders shell" true
    (contains_substring ~haystack:doc ~needle:"<title>Edit &lt;Post&gt;</title>"
    && contains_substring ~haystack:doc ~needle:"/assets/htmx.min.js"
    && contains_substring ~haystack:doc ~needle:"ada@example.com"
    && contains_substring ~haystack:doc ~needle:"Saved!"
    && contains_substring ~haystack:doc ~needle:"aria-current=\"page\"");
  Alcotest.(check bool)
    "parse_patch_mode keep" true
    (H.Forms.parse_patch_mode ~mode_raw:(Some "keep") ~value_raw:(Some "x")
    = Camavel_shared.Patch.Keep);
  Alcotest.(check bool)
    "parse_patch_mode clear" true
    (H.Forms.parse_patch_mode ~mode_raw:(Some "CLEAR") ~value_raw:(Some "x")
    = Camavel_shared.Patch.Clear);
  Alcotest.(check bool)
    "parse_patch_mode set" true
    (H.Forms.parse_patch_mode ~mode_raw:(Some "set") ~value_raw:(Some "hello")
    = Camavel_shared.Patch.Set "hello");
  let field_html =
    H.to_string
      (H.Forms.text_input ~id:"title" ~name:"title" ~label:"Title" ~value:"Bad"
         ~required:true ~messages:[ "Title is required." ] ())
  in
  Alcotest.(check bool)
    "accessible aria-invalid and aria-describedby" true
    (contains_substring ~haystack:field_html ~needle:"aria-invalid=\"true\""
    && contains_substring ~haystack:field_html
         ~needle:"aria-describedby=\"title-errors\""
    && contains_substring ~haystack:field_html ~needle:"id=\"title-errors\""
    && contains_substring ~haystack:field_html ~needle:"Title is required.");
  let patch_html =
    H.to_string
      (H.Forms.patch_text_fieldset ~field_id:"subtitle" ~name:"subtitle"
         ~legend:"Subtitle" ~state:H.Forms.Clear ~messages:[ "Too long." ] ())
  in
  Alcotest.(check bool)
    "patch_text_fieldset checks clear radio and links errors" true
    (contains_substring ~haystack:patch_html ~needle:"data-patch-mode=\"clear\""
    && contains_substring ~haystack:patch_html
         ~needle:"name=\"subtitle_mode\" value=\"clear\" checked"
    && contains_substring ~haystack:patch_html
         ~needle:"aria-describedby=\"subtitle-errors\""
    && contains_substring ~haystack:patch_html ~needle:"Too long.");
  let summary_html =
    H.to_string
      (H.Forms.error_summary [ ("title", [ "Required" ]); ("empty", []) ])
  in
  Alcotest.(check bool)
    "error_summary renders non-empty errors" true
    (contains_substring ~haystack:summary_html ~needle:"role=\"alert\""
    && contains_substring ~haystack:summary_html ~needle:"title: Required"
    && not (contains_substring ~haystack:summary_html ~needle:"empty:"))

let run_qcheck prop () = QCheck2.Test.check_exn prop

let () =
  Alcotest.run "test_camavel_html"
    [
      ( "qcheck2_escaping",
        [
          Alcotest.test_case "txt/escape_html (1000)" `Quick
            (run_qcheck prop_text_escaped);
          Alcotest.test_case "escape_attr (1000)" `Quick
            (run_qcheck prop_attr_escaped);
          Alcotest.test_case "escape_json_for_script RFC 8259 (1000)" `Quick
            (run_qcheck prop_json_script_safe_and_roundtrips);
          Alcotest.test_case "Hx.headers JSON escaping (1000)" `Quick
            (run_qcheck prop_hx_headers_valid_json);
        ] );
      ( "guards_and_helpers",
        [
          Alcotest.test_case "scheme, void, attr, script-json, raw_trusted"
            `Quick test_deterministic_guards;
          Alcotest.test_case "a_route, form_route, csrf_input, _method" `Quick
            test_routes_csrf_and_forms;
          Alcotest.test_case
            "Hx.* attributes, request detectors, response headers" `Quick
            test_htmx_helpers_and_detectors;
          Alcotest.test_case "Layout.document_shell and Forms partials" `Quick
            test_layout_and_forms_partials;
        ] );
    ]
