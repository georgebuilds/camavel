module H = App.Framework.Html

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

let prop_text_escaped =
  QCheck2.Test.make ~count:1000
    ~name:"text node escapes markup in both candidates"
    gen_adversarial (fun payload ->
      let comb_out = H.to_string (H.p [] [ H.text payload ]) in
      let jsx_out = JSX.render (JSX.node "p" [] [ JSX.string payload ]) in
      let inner s = String.sub s 3 (String.length s - 7) in
      let safe body =
        (not (String.contains body '<')) && not (String.contains body '>')
      in
      safe (inner comb_out) && safe (inner jsx_out))

let prop_attr_escaped =
  QCheck2.Test.make ~count:1000
    ~name:"attribute values escape quotes in both candidates"
    gen_adversarial (fun payload ->
      let comb_out = H.to_string (H.input [ H.value payload ]) in
      let jsx_out =
        JSX.render (JSX.node "input" [ ("value", `String payload) ] [])
      in
      let check_value_attr html =
        let prefix = "value=\"" in
        let start = String.length "<input " + String.length prefix in
        let last_quote = String.rindex html '"' in
        last_quote >= start
        &&
        let body = String.sub html start (last_quote - start) in
        (not (String.contains body '"')) && not (String.contains body '<')
      in
      check_value_attr comb_out && check_value_attr jsx_out)

let prop_json_script_safe_and_roundtrips =
  QCheck2.Test.make ~count:1000
    ~name:"json_script blocks breakouts and round-trips Yojson"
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
        (not (contains_substring ~haystack:lower_inner ~needle:"</"))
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

let prop_hx_headers_valid_json =
  QCheck2.Test.make ~count:1000
    ~name:"Hx.csrf_header always yields valid HTML-escaped JSON"
    gen_adversarial (fun token ->
      let html = H.to_string (H.form [ H.Hx.csrf_header token ] []) in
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
        let no_unescaped_quote_or_lt =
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
        no_unescaped_quote_or_lt && valid_roundtrip)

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
      ignore (H.el "input" [] [ H.text "bad" ]));
  assert_invalid_arg "non-void element as void_el" (fun () ->
      ignore (H.void_el "div" []));
  assert_invalid_arg "empty attribute name" (fun () ->
      ignore (H.attr "" "x"));
  assert_invalid_arg "attribute name injection" (fun () ->
      ignore (H.attr "id=\"x\" onclick" "alert(1)"));
  assert_invalid_arg "preescaped_json_script rejects </script>" (fun () ->
      ignore
        (H.preescaped_json_script ~id:"page"
           ~escaped_json:{|{"x":"</script>"}|} ()));
  assert_invalid_arg "preescaped_json_script rejects <!--" (fun () ->
      ignore
        (H.preescaped_json_script ~id:"page"
           ~escaped_json:{|{"x":"<!--"}|} ()));
  assert_invalid_arg "preescaped_json_script rejects U+2028" (fun () ->
      ignore
        (H.preescaped_json_script ~id:"page"
           ~escaped_json:"{\"x\":\"\xe2\x80\xa8\"}" ()));
  let safe_ext = H.to_string (H.a [ H.unsafe_external_href "https://ocaml.org" ] [ H.text "OCaml" ]) in
  Alcotest.(check string) "https external link allowed"
    "<a href=\"https://ocaml.org\">OCaml</a>" safe_ext

let run_qcheck prop () =
  QCheck2.Test.check_exn prop

let () =
  Alcotest.run "html_escaping_security"
    [
      ( "qcheck2_1000_payloads",
        [
          Alcotest.test_case "prop_text_escaped (1000)" `Quick
            (run_qcheck prop_text_escaped);
          Alcotest.test_case "prop_attr_escaped (1000)" `Quick
            (run_qcheck prop_attr_escaped);
          Alcotest.test_case "prop_json_script_safe_and_roundtrips (1000)" `Quick
            (run_qcheck prop_json_script_safe_and_roundtrips);
          Alcotest.test_case "prop_hx_headers_valid_json (1000)" `Quick
            (run_qcheck prop_hx_headers_valid_json);
        ] );
      ( "deterministic_guards",
        [
          Alcotest.test_case "scheme, void, attr, and script-json guards" `Quick
            test_deterministic_guards;
        ] );
    ]
