module Http = Camavel_http
module Inertia = Camavel_inertia
module Html = Camavel_html
module Client = Camavel_test.Test_client
module Contract = Camavel_shared.Contract
module Route = Camavel_shared.Route

type demo_props = { greeting : string; seq : int64 }

let demo_contract : demo_props Contract.t =
  Contract.object_ ~name:"DemoProps"
    (Contract.Obj.make (fun greeting seq -> { greeting; seq })
    |> Contract.Obj.field "greeting" Contract.string (fun p -> p.greeting)
    |> Contract.Obj.field "seq" Contract.int64_bigint (fun p -> p.seq))

let demo_spec = Inertia.Page.make ~component:"Demo/Show" ~props:demo_contract

let test_cookie_jar_csrf_redirects_inertia_and_htmx () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let store = Http.Session.Store.in_memory () in
  let assets = Inertia.Vite.test_stub ~asset_version:"v1" () in
  let inertia_cfg =
    Inertia.Config.make ~asset_version:(fun () -> "v1") assets
  in
  let handler (req : Http.Request.t) =
    let cookie_value = Http.Request.cookie req store.cookie_name in
    let session = store.load_or_create ~clock:stdenv#clock ~cookie_value in
    let finalize resp =
      match store.persist ~clock:stdenv#clock session with
      | Error _ -> Http.Response.empty Http.Status.internal_server_error
      | Ok raw_val ->
          resp
          |> Http.Response.add_set_cookie
               (Http.Session.cookie_header ~cookie_name:store.cookie_name
                  ~max_age_s:store.ttl_s ~secure:false raw_val)
          |> Http.Response.add_set_cookie
               (Http.Csrf.xsrf_cookie_header ~secure:false session)
    in
    match (Http.Request.meth req, Http.Request.path req) with
    | GET, "/demo" ->
        Inertia.render ~config:inertia_cfg ~session ~req ~title:"Demo" demo_spec
          { greeting = "Hello"; seq = 9_007_199_254_740_993L }
        |> finalize
    | PATCH, "/demo" -> (
        match
          Http.Csrf.verify
            ~allowed_origins:[ "http://127.0.0.1:8000" ]
            ~session req
        with
        | Error err -> Http.Csrf.error_response req err |> finalize
        | Ok () ->
            let json = Yojson.Safe.from_string (Http.Request.body req) in
            let title =
              Yojson.Safe.Util.(member "title" json |> to_string_option)
              |> Option.value ~default:""
            in
            if String.trim title = "" then
              Inertia.redirect_with_errors ~session ~req ~fallback:"/demo"
                [ ("title", [ "Title is required." ]) ]
              |> finalize
            else (
              Http.Session.put_flash_message session ~level:`Success "Updated!";
              Inertia.redirect ~req ~location:"/demo" |> finalize))
    | PATCH, "/html/demo" -> (
        match
          Http.Csrf.verify
            ~allowed_origins:[ "http://127.0.0.1:8000" ]
            ~session req
        with
        | Error err -> Http.Csrf.error_response req err |> finalize
        | Ok () ->
            if Html.is_htmx_fragment req then
              Http.Response.html Http.Status.ok
                (Html.to_string
                   (Html.section [ Html.id "panel" ] [ Html.txt "Swapped" ]))
              |> finalize
            else
              Http.Response.redirect ~status:Http.Status.see_other "/demo"
              |> finalize)
    | _ -> Http.Response.empty Http.Status.not_found
  in
  let client = Client.make ~sw handler in
  (* 1. Initial HTML load sets session + XSRF-TOKEN cookies and parses embedded script *)
  let r_init = Client.get client "/demo" in
  Client.assert_status 200 r_init;
  Client.assert_header "Vary" "X-Inertia" r_init;
  Alcotest.(check bool)
    "xsrf_token populated" true
    (Option.is_some (Client.xsrf_token client));
  let page_init = Client.assert_inertia_component "Demo/Show" r_init in
  Alcotest.(check bool) "big_integers true" true page_init.big_integers;
  Alcotest.(check bool)
    "preserve_big_integers true" true page_init.preserve_big_integers;

  (* 2. Missing CSRF rejected with 419 *)
  let r_419 =
    Client.patch_inertia client ~with_csrf:false "/demo"
      (`Assoc [ ("title", `String "OK") ])
  in
  Client.assert_status 419 r_419;

  (* 3. Invalid PATCH with error bag follows 303 redirect and surfaces error bag *)
  let r_err_red =
    Client.patch_inertia client ~error_bag:"demoBag" "/demo"
      (`Assoc [ ("title", `String "") ])
  in
  Client.assert_status 303 r_err_red;
  let r_err_page = Client.follow_redirect client ~as_inertia:true r_err_red in
  Client.assert_status 200 r_err_page;
  Client.assert_inertia_error ~bag:"demoBag" ~field:"title"
    ~substring:"required" r_err_page;

  (* 4. Valid PATCH follows 303 redirect and surfaces top-level flash *)
  let r_ok_red =
    Client.patch_inertia client "/demo" (`Assoc [ ("title", `String "Good") ])
  in
  Client.assert_status 303 r_ok_red;
  let r_ok_page = Client.follow_redirect client ~as_inertia:true r_ok_red in
  Client.assert_status 200 r_ok_page;
  Client.assert_inertia_flash ~key:"success" ~expected:"Updated!" r_ok_page;

  (* 5. HTMX helper sends HX-Request + X-CSRF-Token and receives fragment without DOCTYPE *)
  let r_hx =
    Client.patch_htmx_form client ~target:"panel" "/html/demo"
      [ ("title", "Hello") ]
  in
  Client.assert_status 200 r_hx;
  Client.assert_html_contains "Swapped" r_hx;
  Client.assert_html_not_contains "<!DOCTYPE html>" r_hx

let test_parse_inertia_page_errors_and_embedded_payload () =
  let response ?(content_type = "application/json") body : Client.test_response
      =
    { status = 200; headers = [ ("Content-Type", content_type) ]; body }
  in
  (match Client.parse_inertia_page (response "not-json") with
  | Error msg ->
      Alcotest.(check bool)
        "invalid JSON message" true
        (String.length msg > 0
        && String.starts_with ~prefix:"Invalid Inertia page JSON" msg)
  | Ok _ -> Alcotest.fail "invalid JSON parsed as Inertia page");
  (match Client.parse_inertia_page (response "[]") with
  | Error msg ->
      Alcotest.(check bool)
        "non-object message" true
        (String.starts_with ~prefix:"Inertia page payload must be a JSON object"
           msg)
  | Ok _ -> Alcotest.fail "non-object parsed as Inertia page");
  (match Client.parse_inertia_page (response {|{"component":"Demo/Show"}|}) with
  | Error msg ->
      Alcotest.(check bool)
        "missing field message" true
        (String.length msg > 0
        && String.starts_with ~prefix:"Missing string field in Inertia page" msg
        )
  | Ok _ -> Alcotest.fail "missing field parsed as Inertia page");
  (match
     Client.parse_inertia_page
       (response ~content_type:"text/html" "<html><body>plain</body></html>")
   with
  | Error msg ->
      Alcotest.(check bool)
        "missing embedded payload message" true
        (String.length msg > 0)
  | Ok _ -> Alcotest.fail "HTML without payload parsed as Inertia page");
  let embedded =
    "<html><body><script type=\"application/json\" \
     data-page=\"app\">{\"component\":\"Demo/Embedded\",\"url\":\"/demo\",\"version\":\"v9\",\"props\":{\"count\":2},\"sharedProps\":[\"auth\",\"errors\"],\"flash\":{\"success\":\"Saved\"},\"bigIntegers\":true}</script></body></html>"
  in
  match
    Client.parse_inertia_page (response ~content_type:"text/html" embedded)
  with
  | Error msg -> Alcotest.fail ("embedded payload rejected: " ^ msg)
  | Ok page ->
      Alcotest.(check string)
        "embedded component" "Demo/Embedded" page.component;
      Alcotest.(check string) "embedded url" "/demo" page.url;
      Alcotest.(check string) "embedded version" "v9" page.version;
      Alcotest.(check (list string))
        "embedded shared props" [ "auth"; "errors" ] page.shared_props;
      Alcotest.(check bool) "embedded big integers" true page.big_integers;
      Alcotest.(check bool)
        "embedded flash present" true
        (match page.flash with Some (`Assoc _) -> true | _ -> false)

let test_multipart_encoding () =
  let ct, body =
    Client.encode_multipart ~boundary:"BOUNDARY"
      [
        Client.Field_part { name = "ti\"tle"; value = "hello" };
        Client.Field_part { name = "bad\r\nname"; value = "v" };
        Client.File_part
          {
            name = "file";
            filename = "a\"b.txt";
            content_type = Some "text/plain\r\nX-Evil: 1";
            content = "file-body";
          };
      ]
  in
  Alcotest.(check bool)
    "multipart content type" true
    (String.starts_with ~prefix:"multipart/form-data; boundary=BOUNDARY" ct);
  Alcotest.(check bool)
    "field name escaped" true
    (let rec has sub s i =
       if i + String.length sub > String.length s then false
       else if String.sub s i (String.length sub) = sub then true
       else has sub s (i + 1)
     in
     has "name=\"ti\\\"tle\"" body 0);
  Alcotest.(check bool)
    "CRLF stripped from field name" false
    (let rec has sub s i =
       if i + String.length sub > String.length s then false
       else if String.sub s i (String.length sub) = sub then true
       else has sub s (i + 1)
     in
     has "bad\r\nname" body 0);
  Alcotest.(check bool)
    "file content present" true
    (let rec has sub s i =
       if i + String.length sub > String.length s then false
       else if String.sub s i (String.length sub) = sub then true
       else has sub s (i + 1)
     in
     has "file-body" body 0);
  Alcotest.(check bool)
    "file content type header sanitized" false
    (let rec has sub s i =
       if i + String.length sub > String.length s then false
       else if String.sub s i (String.length sub) = sub then true
       else has sub s (i + 1)
     in
     has "text/plain\r\nX-Evil" body 0)

let test_route_helpers () =
  Eio_main.run @@ fun _stdenv ->
  Eio.Switch.run @@ fun sw ->
  let handler (req : Http.Request.t) =
    let body = Http.Request.body req in
    Http.Response.json Http.Status.ok
      (`Assoc
         [
           ("method", `String (Http.Method.to_string (Http.Request.meth req)));
           ("path", `String (Http.Request.path req));
           ("body", `String body);
           ( "inertia",
             `Bool (Option.is_some (Http.Request.header req "X-Inertia")) );
         ])
  in
  let client = Client.make ~sw handler in
  let get_route =
    Route.make ~name:"test.get" ~group:Route.Group.Web ~meth:Route.Method.GET
      ~access:Route.Auth.Public
      Route.Path.(s "items" /: Route.Param.string ~name:"id")
  in
  let post_route =
    Route.make ~name:"test.post" ~group:Route.Group.Api ~meth:Route.Method.POST
      ~access:Route.Auth.Public
      Route.Path.(s "items")
  in
  let patch_route =
    Route.make ~name:"test.patch" ~group:Route.Group.Api
      ~meth:Route.Method.PATCH ~access:Route.Auth.Public
      Route.Path.(s "items" /: Route.Param.string ~name:"id")
  in
  let delete_route =
    Route.make ~name:"test.delete" ~group:Route.Group.Api
      ~meth:Route.Method.DELETE ~access:Route.Auth.Public
      Route.Path.(s "items" /: Route.Param.string ~name:"id")
  in
  let check label response expected_method expected_path =
    Client.assert_status 200 response;
    let json = Yojson.Safe.from_string response.body in
    Alcotest.(check string)
      (label ^ " method") expected_method
      Yojson.Safe.Util.(json |> member "method" |> to_string);
    Alcotest.(check string)
      (label ^ " path") expected_path
      Yojson.Safe.Util.(json |> member "path" |> to_string);
    json
  in
  ignore
    (check "get_route"
       (Client.get_route client get_route "42")
       "GET" "/items/42");
  ignore
    (check "post_route_json"
       (Client.post_route_json client post_route ()
          (`Assoc [ ("name", `String "x") ]))
       "POST" "/items");
  ignore
    (check "patch_route_json"
       (Client.patch_route_json client patch_route "42"
          (`Assoc [ ("name", `String "y") ]))
       "PATCH" "/items/42");
  ignore
    (check "post_route_form"
       (Client.post_route_form client post_route () [ ("name", "x") ])
       "POST" "/items");
  ignore
    (check "patch_route_form"
       (Client.patch_route_form client patch_route "42" [ ("name", "y") ])
       "PATCH" "/items/42");
  ignore
    (check "delete_route"
       (Client.delete_route client delete_route "42")
       "DELETE" "/items/42");
  let inertia_json =
    check "get_route_inertia"
      (Client.get_route_inertia client get_route "42")
      "GET" "/items/42"
  in
  Alcotest.(check bool)
    "inertia header forwarded" true
    Yojson.Safe.Util.(inertia_json |> member "inertia" |> to_bool);
  ignore
    (check "post_route_inertia"
       (Client.post_route_inertia client post_route ()
          (`Assoc [ ("name", `String "x") ]))
       "POST" "/items");
  ignore
    (check "patch_route_inertia"
       (Client.patch_route_inertia client patch_route "42"
          (`Assoc [ ("name", `String "y") ]))
       "PATCH" "/items/42");
  ignore
    (check "delete_route_inertia"
       (Client.delete_route_inertia client delete_route "42")
       "DELETE" "/items/42")

let () =
  Alcotest.run "test_test_client"
    [
      ( "test_client",
        [
          Alcotest.test_case
            "cookie jar, CSRF, redirects, Inertia HTML/JSON, and HTMX helpers"
            `Quick test_cookie_jar_csrf_redirects_inertia_and_htmx;
          Alcotest.test_case
            "parse Inertia page errors and embedded script payload" `Quick
            test_parse_inertia_page_errors_and_embedded_payload;
          Alcotest.test_case "multipart field and file encoding" `Quick
            test_multipart_encoding;
          Alcotest.test_case "typed route helpers" `Quick test_route_helpers;
        ] );
    ]
