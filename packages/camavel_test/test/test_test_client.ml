module Http = Camavel_http
module Inertia = Camavel_inertia
module Html = Camavel_html
module Client = Camavel_test.Test_client
module Contract = Camavel_shared.Contract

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

let () =
  Alcotest.run "test_test_client"
    [
      ( "test_client",
        [
          Alcotest.test_case
            "cookie jar, CSRF, redirects, Inertia HTML/JSON, and HTMX helpers"
            `Quick test_cookie_jar_csrf_redirects_inertia_and_htmx;
        ] );
    ]
