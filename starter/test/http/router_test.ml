module Http = Camavel_http
module Route = Camavel_shared.Route
module Ids = Starter_shared.Ids

let unverified_principal : Http.Session.Principal.t =
  {
    user_id = Result.get_ok (Camavel_shared.Ids.User_id.of_string "usr_101");
    email = "unverified@example.com";
    email_verified_at = None;
  }

let verified_principal : Http.Session.Principal.t =
  {
    user_id = Result.get_ok (Camavel_shared.Ids.User_id.of_string "usr_202");
    email = "verified@example.com";
    email_verified_at = Some "2026-12-05T12:00:00Z";
  }

let test_middleware_scope_mount_and_405 () =
  let trace = ref [] in
  let record_mw label next req =
    trace := !trace @ [ "before:" ^ label ];
    let resp = next req in
    trace := !trace @ [ "after:" ^ label ];
    Http.Response.add_header "X-Trace" label resp
  in
  let req_tag_key = Http.Request.Attr.create_key ~name:"tag" () in
  let attr_mw next req =
    next (Http.Request.with_attr req_tag_key "scoped-attr" req)
  in
  let r_get =
    Route.make ~name:"items.show" ~group:Route.Group.Api ~meth:Route.Method.GET
      ~access:Route.Auth.Public
      Route.Path.(s "items" /: Route.Param.string ~name:"id")
  in
  let r_patch =
    Route.make ~name:"items.update" ~group:Route.Group.Api
      ~meth:Route.Method.PATCH ~access:Route.Auth.Public
      Route.Path.(s "items" /: Route.Param.string ~name:"id")
  in
  let entries =
    [
      Http.Router.scope ~prefix:"/v1"
        ~middleware:[ record_mw "scope"; attr_mw ]
        [
          Http.Router.public
            ~middleware:[ record_mw "route" ]
            r_get
            (fun () item_id req ->
              let tag =
                Option.value ~default:"missing"
                  (Http.Request.attr req_tag_key req)
              in
              Http.Response.text Http.Status.ok
                (Printf.sprintf "get:%s:%s" item_id tag));
          Http.Router.public r_patch (fun () item_id _req ->
              Http.Response.text Http.Status.ok ("patch:" ^ item_id));
        ];
      Http.Router.mount ~prefix:"/sub"
        ~middleware:[ record_mw "mount" ]
        (fun req ->
          Http.Response.text Http.Status.ok
            (Printf.sprintf "prefix=%s path=%s raw=%s q=%s"
               (Http.Request.mount_prefix req)
               (Http.Request.path req)
               (Http.Request.raw_target req)
               (Option.value ~default:"" (Http.Request.query_param req "k"))));
    ]
  in
  (* Verify Router.meta reflects scoped prefixes *)
  let metas = Http.Router.meta entries in
  Alcotest.(check (list string))
    "scoped meta patterns"
    [ "/v1/items/:id"; "/v1/items/:id" ]
    (List.map (fun (m : Route.Meta.t) -> m.pattern) metas);
  let app =
    Http.Router.Api.dispatch ~env:()
      ~middleware:
        [
          record_mw "outer";
          Http.Middleware.with_default_headers [ ("X-App", "camavel") ];
        ]
      ~load_principal:(fun _ -> None)
      entries
  in
  (* 1. Ordered middleware composition *)
  trace := [];
  let resp = app (Http.Request.make_test GET "/v1/items/hello%20world") in
  Alcotest.(check int) "scoped GET 200" 200 (Http.Response.status resp);
  Alcotest.(check string)
    "decoded param and attr" "get:hello world:scoped-attr"
    (Http.Response.body_string resp);
  Alcotest.(check (list string))
    "middleware order"
    [
      "before:outer";
      "before:scope";
      "before:route";
      "after:route";
      "after:scope";
      "after:outer";
    ]
    !trace;
  Alcotest.(check (option string))
    "default header applied" (Some "camavel")
    (Http.Response.header resp "X-App");
  (* 2. 405 Method Not Allowed with Allow header *)
  let resp_405 = app (Http.Request.make_test DELETE "/v1/items/42") in
  Alcotest.(check int) "405 status" 405 (Http.Response.status resp_405);
  Alcotest.(check (option string))
    "Allow header" (Some "GET, PATCH, HEAD")
    (Http.Response.header resp_405 "Allow");
  (* 3. Segment-safe Router.mount *)
  let resp_mount_exact = app (Http.Request.make_test GET "/sub") in
  Alcotest.(check int)
    "mount exact 200" 200
    (Http.Response.status resp_mount_exact);
  Alcotest.(check string)
    "mount exact stripped" "prefix=/sub path=/ raw=/sub q="
    (Http.Response.body_string resp_mount_exact);
  let resp_mount_child =
    app (Http.Request.make_test GET "/sub/child/1?k=val")
  in
  Alcotest.(check int)
    "mount child 200" 200
    (Http.Response.status resp_mount_child);
  Alcotest.(check string)
    "mount child stripped"
    "prefix=/sub path=/child/1 raw=/sub/child/1?k=val q=val"
    (Http.Response.body_string resp_mount_child);
  let resp_non_match = app (Http.Request.make_test GET "/subv2") in
  Alcotest.(check int)
    "/subv2 does not match /sub" 404
    (Http.Response.status resp_non_match);
  let resp_non_match2 = app (Http.Request.make_test GET "/subv2/child") in
  Alcotest.(check int)
    "/subv2/child does not match /sub" 404
    (Http.Response.status resp_non_match2)

let test_access_indexed_web_and_api_dispatch () =
  let current_principal = ref None in
  let load_principal _req = !current_principal in
  let web_entries =
    [
      Http.Router.public Starter_shared.Web_paths.healthz (fun () () _req ->
          Http.Response.text Http.Status.ok "healthy");
      Http.Router.authenticated Starter_shared.Web_paths.posts_edit
        (fun () (p : Http.Session.Principal.t) post_id _req ->
          Http.Response.text Http.Status.ok
            (Printf.sprintf "edit:%s:%s"
               (Ids.Post_id.to_string post_id)
               p.email));
      Http.Router.authenticated Starter_shared.Web_paths.posts_update
        (fun () (p : Http.Session.Principal.t) post_id _req ->
          Http.Response.text Http.Status.ok
            (Printf.sprintf "update:%s:%s"
               (Ids.Post_id.to_string post_id)
               p.email));
      Http.Router.verified Starter_shared.Web_paths.posts_publish
        (fun () (vp : Http.Session.Verified_principal.t) post_id _req ->
          Http.Response.text Http.Status.ok
            (Printf.sprintf "publish:%s:%s:%s"
               (Ids.Post_id.to_string post_id)
               (Http.Session.Verified_principal.email vp)
               (Http.Session.Verified_principal.verified_at vp)));
    ]
  in
  let web_app =
    Http.Router.Web.dispatch ~env:() ~login_url:"/login" ~load_principal
      web_entries
  in
  (* Public route accessible without principal *)
  current_principal := None;
  let r_pub = web_app (Http.Request.make_test GET "/healthz") in
  Alcotest.(check int) "web public 200" 200 (Http.Response.status r_pub);
  (* Unauthenticated GET -> 302 /login *)
  let r_unauth_get = web_app (Http.Request.make_test GET "/posts/pst_1/edit") in
  Alcotest.(check int)
    "web unauth GET 302" 302
    (Http.Response.status r_unauth_get);
  Alcotest.(check (option string))
    "web unauth GET Location" (Some "/login")
    (Http.Response.header r_unauth_get "Location");
  (* Unauthenticated PATCH -> 303 /login *)
  let r_unauth_patch = web_app (Http.Request.make_test PATCH "/posts/pst_1") in
  Alcotest.(check int)
    "web unauth PATCH 303" 303
    (Http.Response.status r_unauth_patch);
  (* Unauthenticated POST verified route -> 303 /login *)
  let r_unauth_pub =
    web_app (Http.Request.make_test POST "/posts/pst_1/publish")
  in
  Alcotest.(check int)
    "web unauth verified POST 303" 303
    (Http.Response.status r_unauth_pub);
  (* Unverified principal: authenticated succeeds, verified returns 403 *)
  current_principal := Some unverified_principal;
  let r_auth_ok = web_app (Http.Request.make_test GET "/posts/pst_1/edit") in
  Alcotest.(check int) "web auth 200" 200 (Http.Response.status r_auth_ok);
  Alcotest.(check string)
    "web auth injected principal" "edit:pst_1:unverified@example.com"
    (Http.Response.body_string r_auth_ok);
  let r_unver_403 =
    web_app (Http.Request.make_test POST "/posts/pst_1/publish")
  in
  Alcotest.(check int)
    "web unverified returns 403" 403
    (Http.Response.status r_unver_403);
  (* Verified principal: verified route succeeds with Verified_principal.t *)
  current_principal := Some verified_principal;
  let r_ver_ok = web_app (Http.Request.make_test POST "/posts/pst_1/publish") in
  Alcotest.(check int) "web verified 200" 200 (Http.Response.status r_ver_ok);
  Alcotest.(check string)
    "web verified injected principal"
    "publish:pst_1:verified@example.com:2026-12-05T12:00:00Z"
    (Http.Response.body_string r_ver_ok);

  (* API dispatch *)
  let api_verified_route =
    Route.make ~name:"api.posts.publish" ~group:Route.Group.Api
      ~meth:Route.Method.POST ~access:Route.Auth.Verified
      Route.Path.(
        s "api" / "posts"
        /: Route.Param.id ~name:"post_id" (module Ids.Post_id)
        / "publish")
  in
  let api_entries =
    [
      Http.Router.authenticated Starter_shared.Api_paths.api_posts_show
        (fun () (p : Http.Session.Principal.t) post_id _req ->
          Http.Response.json Http.Status.ok
            (`Assoc
               [
                 ("postId", `String (Ids.Post_id.to_string post_id));
                 ("email", `String p.email);
               ]));
      Http.Router.verified api_verified_route
        (fun () (vp : Http.Session.Verified_principal.t) post_id _req ->
          Http.Response.json Http.Status.ok
            (`Assoc
               [
                 ("postId", `String (Ids.Post_id.to_string post_id));
                 ( "verifiedBy",
                   `String (Http.Session.Verified_principal.email vp) );
               ]));
    ]
  in
  let api_app = Http.Router.Api.dispatch ~env:() ~load_principal api_entries in
  (* Unauthenticated API -> 401 JSON *)
  current_principal := None;
  let a_401 = api_app (Http.Request.make_test GET "/api/posts/pst_9") in
  Alcotest.(check int) "api 401 status" 401 (Http.Response.status a_401);
  Alcotest.(check string)
    "api 401 error" "unauthenticated"
    Yojson.Safe.Util.(
      Yojson.Safe.from_string (Http.Response.body_string a_401)
      |> member "error" |> to_string);
  (* Unverified API -> 403 JSON on verified route, 200 on authenticated route *)
  current_principal := Some unverified_principal;
  let a_200 = api_app (Http.Request.make_test GET "/api/posts/pst_9") in
  Alcotest.(check int) "api auth 200" 200 (Http.Response.status a_200);
  Alcotest.(check string)
    "api auth injected email" "unverified@example.com"
    Yojson.Safe.Util.(
      Yojson.Safe.from_string (Http.Response.body_string a_200)
      |> member "email" |> to_string);
  let a_403 =
    api_app (Http.Request.make_test POST "/api/posts/pst_9/publish")
  in
  Alcotest.(check int) "api unverified 403" 403 (Http.Response.status a_403);
  Alcotest.(check string)
    "api 403 error" "email_unverified"
    Yojson.Safe.Util.(
      Yojson.Safe.from_string (Http.Response.body_string a_403)
      |> member "error" |> to_string);
  (* Verified API -> 200 JSON *)
  current_principal := Some verified_principal;
  let a_ver =
    api_app (Http.Request.make_test POST "/api/posts/pst_9/publish")
  in
  Alcotest.(check int) "api verified 200" 200 (Http.Response.status a_ver);
  Alcotest.(check string)
    "api verified injected email" "verified@example.com"
    Yojson.Safe.Util.(
      Yojson.Safe.from_string (Http.Response.body_string a_ver)
      |> member "verifiedBy" |> to_string)

let test_route_url_multi_param_and_validate_unique () =
  let team_p = Route.Param.id ~name:"team" (module Ids.Team_slug) in
  let page_p = Route.Param.int32_count ~name:"page" in
  let multi =
    Route.make ~name:"teams.posts.page" ~group:Route.Group.Web
      ~meth:Route.Method.GET ~access:Route.Auth.Public
      Route.Path.(s "teams" /: team_p / "page" /+: page_p)
  in
  let team = Result.get_ok (Ids.Team_slug.of_string "acme-core") in
  let page = Result.get_ok (Ids.Int32_count.of_int 3) in
  let url = Route.url multi (team, page) in
  Alcotest.(check string) "multi-param url" "/teams/acme-core/page/3" url;
  (match Route.match_path multi "/teams/acme-core/page/3?sort=asc" with
  | Some (t2, p2) ->
      Alcotest.(check bool) "team matches" true (Ids.Team_slug.equal team t2);
      Alcotest.(check bool) "page matches" true (Ids.Int32_count.equal page p2)
  | None -> Alcotest.fail "multi-param match_path failed");
  (* Starter routes are unique and match mounted Router.meta *)
  let all_starter =
    Starter_shared.Web_paths.all_meta @ Starter_shared.Api_paths.all_meta
  in
  let mounted_meta = Starter_app.Application.route_meta in
  let meta_sig (m : Route.Meta.t) =
    Printf.sprintf "%s:%s:%s:%s:%s" m.name
      (Route.Group.to_string m.group)
      (Route.Method.to_string m.meth)
      m.access m.pattern
  in
  Alcotest.(check (list string))
    "mounted Router.meta matches Web_paths.all_meta @ Api_paths.all_meta"
    (List.map meta_sig all_starter)
    (List.map meta_sig mounted_meta);
  Alcotest.(check bool)
    "at least 44 starter routes" true
    (List.length all_starter >= 44);
  Alcotest.(check bool)
    "starter routes unique" true
    (Result.is_ok (Route.Meta.validate_unique all_starter));
  (* Duplicate route name rejected *)
  let dup_name = all_starter @ [ List.hd all_starter ] in
  Alcotest.(check bool)
    "duplicate route name rejected" true
    (Result.is_error (Route.Meta.validate_unique dup_name));
  (* Duplicate camelCase TS identifier rejected *)
  let r_a : Route.Meta.t =
    {
      name = "posts.edit";
      group = Web;
      meth = GET;
      access = "authenticated";
      pattern = "/posts/:id/edit";
      params = [ { name = "id"; ts_type = "PostId" } ];
    }
  in
  let r_b : Route.Meta.t =
    {
      name = "posts_edit";
      group = Web;
      meth = POST;
      access = "authenticated";
      pattern = "/other";
      params = [];
    }
  in
  Alcotest.(check bool)
    "duplicate TS camelCase name rejected" true
    (Result.is_error (Route.Meta.validate_unique [ r_a; r_b ]));
  (* Duplicate normalized pattern rejected *)
  let r_c : Route.Meta.t =
    {
      name = "posts.other";
      group = Web;
      meth = GET;
      access = "authenticated";
      pattern = "/posts/:post_id/edit";
      params = [ { name = "post_id"; ts_type = "PostId" } ];
    }
  in
  Alcotest.(check bool)
    "duplicate normalized pattern rejected" true
    (Result.is_error (Route.Meta.validate_unique [ r_a; r_c ]))

let () =
  Alcotest.run "router_test"
    [
      ( "middleware_and_mount",
        [
          Alcotest.test_case "middleware order, scope, segment-safe mount, 405"
            `Quick test_middleware_scope_mount_and_405;
        ] );
      ( "access_indexed_dispatch",
        [
          Alcotest.test_case
            "Web and Api static Principal / Verified_principal injection" `Quick
            test_access_indexed_web_and_api_dispatch;
        ] );
      ( "route_meta_and_cli",
        [
          Alcotest.test_case
            "multi-param URL round-trip, validate_unique, and route:list" `Quick
            test_route_url_multi_param_and_validate_unique;
        ] );
    ]
