module H = App.Framework.Html
module Http = App.Framework.Http
module Session = App.Framework.Session
module Csrf = App.Framework.Csrf
module Inertia = App.Framework.Inertia
module Field_errors = App.Domain.Validation.Field_errors

let contains_substring ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec scan i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else scan (i + 1)
  in
  nlen = 0 || scan 0

let assert_contains label ~haystack ~needle =
  if not (contains_substring ~haystack ~needle) then
    Alcotest.failf "%s: expected substring %S in:\n%s" label needle haystack

let assert_not_contains label ~haystack ~needle =
  if contains_substring ~haystack ~needle then
    Alcotest.failf "%s: unexpected substring %S in:\n%s" label needle haystack

let unwrap_ok = function
  | Ok v -> v
  | Error msg -> Alcotest.fail msg

let sample_post ?(title = "Release Notes & <Draft>") ?(subtitle = Some "Sub <title>") () :
    Shared.Posts_contract.Post_dto.t =
  {
    id = unwrap_ok (Shared.Ids.Post_id.of_string "pst_042");
    team_slug = unwrap_ok (Shared.Ids.Team_slug.of_string "editorial");
    slug = "release-notes";
    title;
    subtitle;
    body = "Body with \"quotes\" & <tags>.";
    status = Published { published_at = "2026-12-05T18:00:00Z" };
    version = unwrap_ok (Shared.Ids.Int32_count.of_int32 7l);
    revision_seq = 9007199254740993L;
    updated_at = "2026-12-05T18:30:00Z";
  }

let sample_principal () : Session.Principal.t =
  {
    user_id = unwrap_ok (Shared.Ids.User_id.of_string "usr_001");
    email = "editor@example.test";
    email_verified_at = Some "2026-12-01T00:00:00Z";
  }

let sample_errors () =
  Field_errors.empty
  |> Field_errors.add "title" "Title must be at least 3 characters"
  |> Field_errors.add "subtitle" "Subtitle contains forbidden markup"

let make_comb_vm ?(subtitle_input = App.Views.Posts_comb.Keep (Some "Sub <title>"))
    ?(errors = Field_errors.empty) ?(flash_message = None) ~csrf_token () :
    App.Views.Posts_comb.vm =
  let post = sample_post () in
  {
    post;
    principal = sample_principal ();
    csrf_token;
    title_value = post.title;
    body_value = post.body;
    subtitle_input;
    errors;
    flash_message;
  }

let make_jsx_vm ?(subtitle_input = App.Views.Posts_jsx.Keep (Some "Sub <title>"))
    ?(errors = Field_errors.empty) ?(flash_message = None) ~csrf_token () :
    App.Views.Posts_jsx.vm =
  let post = sample_post () in
  {
    post;
    principal = sample_principal ();
    csrf_token;
    title_value = post.title;
    body_value = post.body;
    subtitle_input;
    errors;
    flash_message;
  }

let test_surface1_inertia_root () =
  let raw_page_json =
    Yojson.Safe.to_string
      (`Assoc
        [
          ("component", `String "Posts/Edit");
          ("props", `Assoc [ ("title", `String "</script><!-- boom -->\xe2\x80\xa8") ]);
          ("url", `String "/posts/pst_042/edit");
          ("version", `String "v1");
        ])
  in
  let escaped = H.escape_json_for_script raw_page_json in
  let prod_html =
    App.Views.Inertia_root.render
      {
        app_id = "app";
        escaped_page_json = escaped;
        title = "Edit <Post> & Notes";
        entry_js = "/assets/app-abc123.js";
        entry_css = [ "/assets/app-abc123.css" ];
        dev_vite_origin = None;
      }
  in
  assert_contains "doctype" ~haystack:prod_html ~needle:"<!DOCTYPE html>";
  assert_contains "escaped title" ~haystack:prod_html
    ~needle:"<title>Edit &lt;Post&gt; &amp; Notes</title>";
  assert_contains "prod css link" ~haystack:prod_html
    ~needle:"<link rel=\"stylesheet\" href=\"/assets/app-abc123.css\">";
  assert_contains "prod module script" ~haystack:prod_html
    ~needle:"<script type=\"module\" defer src=\"/assets/app-abc123.js\"></script>";
  assert_contains "mount div" ~haystack:prod_html ~needle:"<div id=\"app\"></div>";
  assert_contains "json script tag" ~haystack:prod_html
    ~needle:"<script type=\"application/json\" id=\"page\" data-page=\"app\">";
  assert_not_contains "no raw script breakout" ~haystack:prod_html
    ~needle:"</script><!--";
  let dev_html =
    App.Views.Inertia_root.render
      {
        app_id = "app";
        escaped_page_json = escaped;
        title = "Dev Mode";
        entry_js = "resources/js/app.ts";
        entry_css = [];
        dev_vite_origin = Some "http://127.0.0.1:5173";
      }
  in
  assert_contains "vite client" ~haystack:dev_html
    ~needle:"<script type=\"module\" src=\"http://127.0.0.1:5173/@vite/client\"></script>";
  assert_contains "vite entry" ~haystack:dev_html
    ~needle:"<script type=\"module\" src=\"http://127.0.0.1:5173/resources/js/app.ts\"></script>"

let test_surface3_multipart_mail () =
  let post =
    sample_post
      ~title:"Quarterly <Report>\r\nBcc: attacker@evil.test"
      ~subtitle:(Some "Q4 & <Summary>")
      ()
  in
  let rendered =
    App.Mail.Post_published_mail.render
      {
        app_base_url = "https://publishing.example.com/";
        recipient_email = "reader@example.test";
        author_email = "editor@example.test";
        post;
      }
  in
  Alcotest.(check string) "recipient preserved" "reader@example.test" rendered.to_;
  Alcotest.(check bool) "subject strips CR" false (String.contains rendered.subject '\r');
  Alcotest.(check bool) "subject strips LF" false (String.contains rendered.subject '\n');
  assert_contains "subject prefix" ~haystack:rendered.subject
    ~needle:"[Publishing Workspace] Published: Quarterly <Report>";
  assert_contains "html doctype" ~haystack:rendered.html_body ~needle:"<!DOCTYPE html>";
  assert_contains "html escaped title" ~haystack:rendered.html_body
    ~needle:"Quarterly &lt;Report&gt;";
  assert_contains "html escaped subtitle" ~haystack:rendered.html_body
    ~needle:"Q4 &amp; &lt;Summary&gt;";
  assert_contains "html absolute typed link" ~haystack:rendered.html_body
    ~needle:"href=\"https://publishing.example.com/posts/pst_042/edit\"";
  assert_not_contains "no double slash in link" ~haystack:rendered.html_body
    ~needle:"https://publishing.example.com//posts/";
  assert_contains "text absolute link" ~haystack:rendered.text_body
    ~needle:"Open post: https://publishing.example.com/posts/pst_042/edit";
  assert_contains "text author" ~haystack:rendered.text_body
    ~needle:"Published by editor@example.test."

let assert_form_invariants ~candidate_name ~expect_errors ~expect_flash ~expect_checked_mode html =
  let check needle =
    assert_contains (candidate_name ^ " contains") ~haystack:html ~needle
  in
  check "id=\"post-edit-panel\"";
  check (if expect_errors then "data-state=\"invalid\"" else "data-state=\"clean\"");
  check "method=\"post\"";
  check "action=\"/posts/pst_042\"";
  check "hx-patch=\"/posts/pst_042\"";
  check "hx-target=\"#post-edit-panel\"";
  check "hx-swap=\"outerHTML\"";
  check "hx-headers=\"{&quot;X-CSRF-Token&quot;:&quot;";
  check "name=\"_csrf\"";
  check "name=\"version\" value=\"7\"";
  check "Release Notes &amp; &lt;Draft&gt;";
  check "Body with &quot;quotes&quot; &amp; &lt;tags&gt;.";
  check "href=\"/posts\"";
  check "Save changes";
  check ("value=\"" ^ expect_checked_mode ^ "\" checked");
  if expect_errors then (
    check "Please fix the highlighted fields:";
    check "title: Title must be at least 3 characters";
    check "aria-invalid=\"true\"";
    check "aria-describedby=\"title-errors\"";
    check "id=\"title-errors\"")
  else (
    assert_not_contains (candidate_name ^ " clean has no summary")
      ~haystack:html ~needle:"Please fix the highlighted fields:";
    check "aria-invalid=\"false\"");
  match expect_flash with
  | Some msg ->
      check "role=\"status\"";
      check msg
  | None ->
      assert_not_contains (candidate_name ^ " no flash")
        ~haystack:html ~needle:"role=\"status\""

let test_surface2_candidate_parity () =
  let csrf_token = "tok_abc123_safe" in
  (* Case 1: Clean full page with Keep subtitle and flash *)
  let comb_page =
    App.Views.Posts_comb.render_page
      (make_comb_vm ~flash_message:(Some "Post saved.") ~csrf_token ())
  in
  let jsx_page =
    App.Views.Posts_jsx.render_page
      (make_jsx_vm ~flash_message:(Some "Post saved.") ~csrf_token ())
  in
  List.iter
    (fun (name, html) ->
      assert_contains (name ^ " doctype") ~haystack:html ~needle:"<!DOCTYPE html>";
      assert_contains (name ^ " header email") ~haystack:html ~needle:"editor@example.test";
      assert_contains (name ^ " htmx script") ~haystack:html ~needle:"/assets/htmx.min.js";
      assert_form_invariants ~candidate_name:name ~expect_errors:false
        ~expect_flash:(Some "Post saved.") ~expect_checked_mode:"keep" html)
    [ ("posts_comb full", comb_page); ("posts_jsx full", jsx_page) ];

  (* Case 2: HTMX partial swap with validation errors and Clear subtitle *)
  let errors = sample_errors () in
  let comb_partial =
    App.Views.Posts_comb.render_form_partial
      (make_comb_vm ~subtitle_input:Clear ~errors ~csrf_token ())
  in
  let jsx_partial =
    App.Views.Posts_jsx.render_form_partial
      (make_jsx_vm ~subtitle_input:Clear ~errors ~csrf_token ())
  in
  List.iter
    (fun (name, html) ->
      assert_not_contains (name ^ " partial omits doctype") ~haystack:html ~needle:"<!DOCTYPE html>";
      assert_not_contains (name ^ " partial omits html tag") ~haystack:html ~needle:"<html";
      assert_form_invariants ~candidate_name:name ~expect_errors:true
        ~expect_flash:None ~expect_checked_mode:"clear" html)
    [ ("posts_comb partial", comb_partial); ("posts_jsx partial", jsx_partial) ];

  (* Case 3: Set subtitle state *)
  let comb_set =
    App.Views.Posts_comb.render_form_partial
      (make_comb_vm ~subtitle_input:(Set "Fresh <subtitle>") ~csrf_token ())
  in
  let jsx_set =
    App.Views.Posts_jsx.render_form_partial
      (make_jsx_vm ~subtitle_input:(Set "Fresh <subtitle>") ~csrf_token ())
  in
  List.iter
    (fun (name, html) ->
      assert_form_invariants ~candidate_name:name ~expect_errors:false
        ~expect_flash:None ~expect_checked_mode:"set" html;
      assert_contains (name ^ " escaped subtitle value") ~haystack:html
        ~needle:"value=\"Fresh &lt;subtitle&gt;\"")
    [ ("posts_comb set", comb_set); ("posts_jsx set", jsx_set) ]

let response_body_to_string (resp : Http.Response.t) =
  match resp.body with
  | Http.Body.Empty -> ""
  | Http.Body.String s -> s
  | Http.Body.Stream _ -> Alcotest.fail "Unexpected streaming body in view response"

let test_in_process_http_htmx_and_inertia () =
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let store = Session.Store.in_memory () in
  let session, cookie_token = Session.Store.load_or_create store ~cookie_token:None in
  let principal = sample_principal () in
  Session.set_principal session (Some principal);
  Session.Store.persist store session ~raw_token:cookie_token;
  let csrf_token = Csrf.token_to_string (Csrf.token session) in
  let cookie_hdr = Session.cookie_name ^ "=" ^ cookie_token in

  let query_engine req =
    match List.assoc_opt "engine" (Http.Request.query req) with
    | Some ("jsx" :: _) -> `Jsx
    | _ -> `Comb
  in

  let is_hx_request req =
    match Http.Request.header req "HX-Request" with
    | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
    | None -> false
  in

  let handler =
    Http.Router.dispatch ~env:()
      ~load_principal:(fun req ->
        match Http.Request.cookie req Session.cookie_name with
        | Some tok ->
            let s, _ = Session.Store.load_or_create store ~cookie_token:(Some tok) in
            Session.principal s
        | None -> None)
      ~on_unauthenticated:(fun _ _ -> Http.Response.empty Http.Status.unauthorized)
      ~on_unverified:(fun _ _ -> Http.Response.empty Http.Status.forbidden)
      [
        Http.Router.authenticated Shared.Web_paths.posts_edit_html
          (fun () principal _post_id req ->
            let post = sample_post () in
            let html =
              match query_engine req with
              | `Comb ->
                  App.Views.Posts_comb.render_page
                    {
                      post;
                      principal;
                      csrf_token;
                      title_value = post.title;
                      body_value = post.body;
                      subtitle_input = Keep post.subtitle;
                      errors = Field_errors.empty;
                      flash_message = None;
                    }
              | `Jsx ->
                  App.Views.Posts_jsx.render_page
                    {
                      post;
                      principal;
                      csrf_token;
                      title_value = post.title;
                      body_value = post.body;
                      subtitle_input = Keep post.subtitle;
                      errors = Field_errors.empty;
                      flash_message = None;
                    }
            in
            Http.Response.html Http.Status.ok html);
        Http.Router.authenticated Shared.Web_paths.posts_update
          (fun () principal _post_id req ->
            match
              Csrf.verify ~allowed_origins:[ "http://127.0.0.1:8000" ]
                ~session ~form_token:None req
            with
            | Error _ -> Http.Response.empty Http.Status.csrf_mismatch
            | Ok () ->
                let post = sample_post () in
                let errors = sample_errors () in
                let html =
                  match (query_engine req, is_hx_request req) with
                  | `Comb, true ->
                      App.Views.Posts_comb.render_form_partial
                        {
                          post;
                          principal;
                          csrf_token;
                          title_value = "x";
                          body_value = post.body;
                          subtitle_input = Clear;
                          errors;
                          flash_message = None;
                        }
                  | `Jsx, true ->
                      App.Views.Posts_jsx.render_form_partial
                        {
                          post;
                          principal;
                          csrf_token;
                          title_value = "x";
                          body_value = post.body;
                          subtitle_input = Clear;
                          errors;
                          flash_message = None;
                        }
                  | `Comb, false ->
                      App.Views.Posts_comb.render_page
                        {
                          post;
                          principal;
                          csrf_token;
                          title_value = "x";
                          body_value = post.body;
                          subtitle_input = Clear;
                          errors;
                          flash_message = None;
                        }
                  | `Jsx, false ->
                      App.Views.Posts_jsx.render_page
                        {
                          post;
                          principal;
                          csrf_token;
                          title_value = "x";
                          body_value = post.body;
                          subtitle_input = Clear;
                          errors;
                          flash_message = None;
                        }
                in
                Http.Response.html Http.Status.unprocessable html);
      ]
  in

  let post_id = unwrap_ok (Shared.Ids.Post_id.of_string "pst_042") in
  let edit_html_path = Shared.Route.url Shared.Web_paths.posts_edit_html post_id in
  let update_path = Shared.Route.url Shared.Web_paths.posts_update post_id in

  (* 1. Full browser GET for both engines *)
  List.iter
    (fun engine ->
      let req =
        Http.Request.make_test ~sw
          ~headers:[ ("Cookie", cookie_hdr) ]
          GET (edit_html_path ^ "?engine=" ^ engine)
      in
      let resp = handler req in
      Alcotest.(check int) ("GET full page 200 (" ^ engine ^ ")") 200 resp.status;
      let body = response_body_to_string resp in
      assert_contains ("GET " ^ engine ^ " doctype") ~haystack:body ~needle:"<!DOCTYPE html>";
      assert_contains ("GET " ^ engine ^ " csrf") ~haystack:body ~needle:csrf_token;
      assert_contains ("GET " ^ engine ^ " hx-patch") ~haystack:body
        ~needle:"hx-patch=\"/posts/pst_042\"")
    [ "comb"; "jsx" ];

  (* 2. HTMX PATCH without CSRF token is rejected with 419 *)
  let bad_req =
    Http.Request.make_test ~sw
      ~headers:[ ("Cookie", cookie_hdr); ("HX-Request", "true") ]
      PATCH (update_path ^ "?engine=comb")
  in
  let bad_resp = handler bad_req in
  Alcotest.(check int) "missing CSRF rejected with 419" 419 bad_resp.status;

  (* 3. HTMX PATCH with valid X-CSRF-Token returns 422 partial swap for both engines *)
  List.iter
    (fun engine ->
      let req =
        Http.Request.make_test ~sw
          ~headers:
            [
              ("Cookie", cookie_hdr);
              ("HX-Request", "true");
              (Csrf.header_name, csrf_token);
              ("Origin", "http://127.0.0.1:8000");
            ]
          PATCH (update_path ^ "?engine=" ^ engine)
      in
      let resp = handler req in
      Alcotest.(check int) ("HX PATCH 422 (" ^ engine ^ ")") 422 resp.status;
      let body = response_body_to_string resp in
      assert_not_contains ("HX " ^ engine ^ " omits doctype") ~haystack:body
        ~needle:"<!DOCTYPE html>";
      assert_contains ("HX " ^ engine ^ " panel") ~haystack:body
        ~needle:"id=\"post-edit-panel\"";
      assert_contains ("HX " ^ engine ^ " errors") ~haystack:body
        ~needle:"Please fix the highlighted fields:";
      assert_contains ("HX " ^ engine ^ " clear checked") ~haystack:body
        ~needle:"value=\"clear\" checked")
    [ "comb"; "jsx" ];

  (* 4. Inertia.render wired with App.Views.Inertia_root.render *)
  let inertia_config : Inertia.Config.t =
    {
      app_id = "app";
      asset_version = (fun () -> "v1");
      entry_js = "/assets/app.js";
      entry_css = [ "/assets/app.css" ];
      dev_vite_origin = None;
      render_root = App.Views.Inertia_root.render;
    }
  in
  let page_spec : Shared.Posts_contract.posts_edit_props Inertia.Page.spec =
    { component = "Posts/Edit"; props = Shared.Posts_contract.posts_edit_props }
  in
  let post = sample_post ~title:"Hostile </script> Title" () in
  let initial_req =
    Http.Request.make_test ~sw GET "/posts/pst_042/edit"
  in
  let initial_resp =
    Inertia.render ~config:inertia_config ~session ~req:initial_req
      ~title:"Edit Post" page_spec
      { post; update_url = Shared.Route.url Shared.Web_paths.posts_update post.id }
  in
  Alcotest.(check int) "Inertia initial load 200" 200 initial_resp.status;
  let initial_body = response_body_to_string initial_resp in
  assert_contains "Inertia root doctype" ~haystack:initial_body ~needle:"<!DOCTYPE html>";
  assert_contains "Inertia root script tag" ~haystack:initial_body
    ~needle:"<script type=\"application/json\" id=\"page\" data-page=\"app\">";
  assert_not_contains "Inertia root blocks </script> breakout" ~haystack:initial_body
    ~needle:"Hostile </script>"

let () =
  Alcotest.run "html_bakeoff_and_surfaces"
    [
      ( "surfaces",
        [
          Alcotest.test_case "Surface 1: Inertia v3 root shell" `Quick
            test_surface1_inertia_root;
          Alcotest.test_case "Surface 3: Multipart transactional mail" `Quick
            test_surface3_multipart_mail;
        ] );
      ( "bakeoff_parity",
        [
          Alcotest.test_case "Surface 2: Candidate A vs Candidate B structural parity"
            `Quick test_surface2_candidate_parity;
          Alcotest.test_case "In-process HTTP HTMX swap, CSRF, and Inertia root"
            `Quick test_in_process_http_htmx_and_inertia;
        ] );
    ]
