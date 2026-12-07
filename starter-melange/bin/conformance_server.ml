(* MIT License. Deterministic conformance server for live browser verification of starter-melange. *)

module Http = Camavel_http
module Session = Camavel_http.Session
module Csrf = Camavel_http.Csrf
module Inertia = Camavel_inertia
module Ids = Starter_shared.Ids

let ok_exn = function Ok v -> v | Error msg -> failwith msg

let seed_conformance_data (pool : Camavel_db.Pool.t) =
  let uid =
    ok_exn (Ids.User_id.of_string "01950000-0000-7000-8000-000000000501")
  in
  let pid =
    ok_exn (Ids.Post_id.of_string "01950000-0000-7000-8000-000000000601")
  in
  let team = ok_exn (Starter_app.Domain.Team_slug.parse "acme") in
  let exec_sql sql =
    let req =
      Caqti_request.Infix.((Caqti_type.unit ->. Caqti_type.unit) @@ sql)
    in
    Camavel_db.Query.On_pool.exec ~name:"conformance.cleanup" pool req ()
  in
  exec_sql "DELETE FROM jobs";
  exec_sql "DELETE FROM post_attachments";
  exec_sql "DELETE FROM posts";
  exec_sql "DELETE FROM sessions";
  exec_sql "DELETE FROM users";
  let hostile_title =
    "Hello </script><img src=x onerror=alert(1)>\xe2\x80\xa8line\xe2\x80\xa9end"
  in
  let create_input : Starter_app.Domain.Posts.create_input =
    {
      title = ok_exn (Starter_app.Domain.Posts.Post_title.parse hostile_title);
      slug = ok_exn (Starter_app.Domain.Posts.Post_slug.parse "hello-ocaml");
      subtitle =
        Some
          (ok_exn
             (Starter_app.Domain.Posts.Post_subtitle.parse "Initial subtitle"));
      body =
        ok_exn
          (Starter_app.Domain.Posts.Post_body.parse "Direct style over Eio.");
      publish_now = true;
    }
  in
  let _ =
    Camavel_db.Tx.transaction pool (fun tx ->
        ignore
          (Starter_app.Models.Accounts.create_user tx ~id:uid
             ~email:"ada@example.com" ~password_hash:"argon2id$conformance"
             ~email_verified_at:(Some "2026-12-05T10:00:00Z"));
        ignore
          (Starter_app.Models.Publishing.create_post_tx tx
             ~now_iso:"2026-12-05T10:00:00Z" ~id:pid ~team_slug:team
             ~author_id:uid create_input);
        Ok ())
  in
  (uid, pid)

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let port =
    match Sys.getenv_opt "PORT" with
    | Some s -> int_of_string (String.trim s)
    | None -> 18361
  in
  let db_url =
    match Sys.getenv_opt "DATABASE_URL" with
    | Some s -> String.trim s
    | None -> "postgresql://postgres:postgres@127.0.0.1:5432/camavel_test"
  in
  let public_dir =
    match Sys.getenv_opt "PUBLIC_DIR" with
    | Some s -> String.trim s
    | None -> "starter-melange/public"
  in
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let stop_p = Http.Server.install_signal_stop ~sw ~clock:stdenv#clock () in
  let base_cfg =
    Camavel.Config.make_test ~database_url:db_url
      ~asset_version:"conformance-v1" ()
  in
  let cfg =
    {
      base_cfg with
      host = "127.0.0.1";
      port;
      public_dir;
      allowed_origins = [ Printf.sprintf "http://127.0.0.1:%d" port ];
    }
  in
  Camavel.Env.with_live ~sw ~stdenv ~config:cfg (fun env ->
      let uid, pid = seed_conformance_data env.db in
      let principal : Session.Principal.t =
        {
          user_id = uid;
          email = "ada@example.com";
          email_verified_at = Some "2026-12-05T10:00:00Z";
        }
      in
      let assets =
        match
          Inertia.Vite.resolve ~entry_key:"resources/js/app.js" ~public_dir
            ~dev_vite_origin:None ()
        with
        | Ok a -> a
        | Error err -> failwith (Inertia.Vite.error_to_string err)
      in
      Camavel.Env.set_asset_version env assets.asset_version;
      let app_handler =
        Starter_app.Application.make_handler ~inertia_assets:assets
          ~entry_key:"resources/js/app.js" ~react_refresh:true env
      in
      let ssr_cfg_opt =
        match Sys.getenv_opt "CAMAVEL_INERTIA_SSR_URL" with
        | Some raw when String.trim raw <> "" -> (
            match Inertia.Ssr.parse_transport raw with
            | Ok transport ->
                Some
                  (Inertia.Ssr.make ~net:stdenv#net ~clock:stdenv#clock
                     ~transport ~timeout_ms:400 ~failure_threshold:2
                     ~cooldown_ms:10_000 ())
            | Error msg -> failwith ("Invalid CAMAVEL_INERTIA_SSR_URL: " ^ msg))
        | _ -> None
      in
      let v3_inertia_cfg ~encrypt_history ?ssr () =
        Inertia.Config.make ~react_refresh:true ~encrypt_history ?ssr
          ~asset_version:(fun () -> Camavel.Env.current_asset_version env)
          ~shared_props:(fun _req session ->
            let user_json =
              match Session.principal session with
              | None -> `Null
              | Some p ->
                  `Assoc
                    [
                      ("id", `String (Ids.User_id.to_string p.user_id));
                      ("email", `String p.email);
                      ( "email_verified_at",
                        match p.email_verified_at with
                        | Some ts -> `String ts
                        | None -> `Null );
                    ]
            in
            [ ("auth", `Assoc [ ("user", user_json) ]) ])
          assets
      in
      let v3_props_cfg = v3_inertia_cfg ~encrypt_history:false () in
      let encrypted_cfg = v3_inertia_cfg ~encrypt_history:true () in
      let ssr_page_cfg =
        v3_inertia_cfg ~encrypt_history:false ~ssr:ssr_cfg_opt ()
      in
      let posts_index_spec =
        Inertia.Page.make ~component:"Posts/Index"
          ~props:Starter_shared.Posts_contract.posts_index_props
      in
      let login_spec =
        Inertia.Page.make ~component:"Auth/Login"
          ~props:Starter_shared.Auth_contract.login_page_contract
      in
      let empty_index_props () : Starter_shared.Posts_contract.posts_index_props
          =
        {
          posts = [];
          total_count = Result.get_ok (Ids.Int32_count.of_int 0);
          create_url =
            Camavel_shared.Route.url Starter_shared.Web_paths.posts_create ();
          html_companion_url =
            Camavel_shared.Route.url Starter_shared.Web_paths.html_posts_index
              ();
        }
      in
      let load_session req =
        let cookie_value = Http.Request.cookie req env.sessions.cookie_name in
        env.sessions.load_or_create ~clock:env.clock ~cookie_value
      in
      let persist_session_onto session resp =
        if not (Session.needs_persist session) then resp
        else
          match env.sessions.persist ~clock:env.clock session with
          | Error _ -> resp
          | Ok cookie_val ->
              let session_cookie =
                if String.length cookie_val = 0 then
                  Session.clear_cookie_header
                    ~cookie_name:env.sessions.cookie_name ~secure:false
                else
                  Session.cookie_header ~cookie_name:env.sessions.cookie_name
                    ~max_age_s:env.sessions.ttl_s ~secure:false cookie_val
              in
              resp
              |> Http.Response.add_set_cookie session_cookie
              |> Http.Response.add_set_cookie
                   (Csrf.xsrf_cookie_header ~secure:false session)
      in
      let precog_db_writes = Atomic.make 0 in
      let version_counter = Atomic.make 1 in
      let wrapped_handler (req : Http.Request.t) =
        match (Http.Request.meth req, Http.Request.path req) with
        | GET, "/__test/login" -> (
            let session =
              env.sessions.load_or_create ~clock:env.clock ~cookie_value:None
            in
            Session.set_principal session (Some principal);
            match env.sessions.persist ~clock:env.clock session with
            | Error _ -> Http.Response.empty Http.Status.internal_server_error
            | Ok raw_cookie ->
                Http.Response.redirect ~status:Http.Status.found
                  (Camavel_shared.Route.url Starter_shared.Web_paths.posts_index
                     ())
                |> Http.Response.add_set_cookie
                     (Session.cookie_header
                        ~cookie_name:env.sessions.cookie_name
                        ~max_age_s:env.sessions.ttl_s ~secure:false raw_cookie)
                |> Http.Response.add_set_cookie
                     (Csrf.xsrf_cookie_header ~secure:false session))
        | POST, "/__test/bump-version" ->
            let next = Atomic.fetch_and_add version_counter 1 + 1 in
            let ver = Printf.sprintf "conformance-v%d" next in
            Camavel.Env.set_asset_version env ver;
            Http.Response.json Http.Status.ok
              (`Assoc [ ("version", `String ver) ])
        | GET, "/__test/post-state" -> (
            match Starter_app.Models.Publishing.find_post env.db pid with
            | None ->
                Http.Response.json Http.Status.not_found
                  (`Assoc [ ("error", `String "missing") ])
            | Some p ->
                let dto = Starter_app.Domain.Posts.to_dto p in
                Http.Response.json Http.Status.ok
                  (Http.Contract_yojson.encode
                     Starter_shared.Posts_contract.post_dto dto))
        | GET, "/__test/precognition/stats" ->
            Http.Response.json Http.Status.ok
              (`Assoc [ ("dbWrites", `Int (Atomic.get precog_db_writes)) ])
        | POST, "/__test/precognition/posts" ->
            let session = load_session req in
            let module V = Camavel.Validation in
            let module Fr = Camavel.Form_request in
            let validate_post (raw : Fr.Raw_input.t) =
              let open V.Syntax in
              let+ title =
                Result.bind
                  (Fr.Raw_input.field_opt raw "title")
                  (V.trimmed_non_empty ~field:"title")
              and+ slug =
                Result.bind (Fr.Raw_input.field_opt raw "slug") (fun opt ->
                    Result.bind
                      (V.trimmed_non_empty ~field:"slug" opt)
                      (V.slug ~field:"slug"))
              and+ body =
                Result.bind
                  (Fr.Raw_input.field_opt raw "body")
                  (V.trimmed_non_empty ~field:"body")
              in
              (title, slug, body)
            in
            let check_readonly (_title, slug, _body) =
              let req_sql =
                Caqti_request.Infix.(
                  (Caqti_type.string ->? Caqti_type.int)
                  @@ "SELECT 1 FROM posts WHERE slug = ? LIMIT 1")
              in
              match
                Camavel_db.Query.On_pool.find_opt ~name:"precog.slug_exists"
                  env.db req_sql slug
              with
              | Some _ -> V.error "slug" "Slug is already taken."
              | None -> Ok ()
            in
            Fr.precognition_or_run_raw ~session ~req ~validate:validate_post
              ~check_readonly
              ~on_submit:(fun _ ->
                ignore (Atomic.fetch_and_add precog_db_writes 1);
                Http.Response.json Http.Status.created
                  (`Assoc [ ("created", `Bool true) ]))
              ()
        | GET, "/__test/v3-props" ->
            let session = load_session req in
            let page_num =
              match Http.Request.query_param req "page" with
              | Some s -> Option.value ~default:1 (int_of_string_opt s)
              | None -> 1
            in
            let feed_json =
              if page_num >= 2 then
                `List
                  [
                    `Assoc [ ("id", `Int 2); ("label", `String "Beta") ];
                    `Assoc [ ("id", `Int 3); ("label", `String "Gamma") ];
                  ]
              else
                `List
                  [
                    `Assoc [ ("id", `Int 1); ("label", `String "Alpha") ];
                    `Assoc [ ("id", `Int 2); ("label", `String "Beta") ];
                  ]
            in
            let v3_props =
              [
                ( "analytics",
                  Inertia.Prop.defer ~group:"analytics" (fun () ->
                      Eio.Time.sleep stdenv#clock 0.03;
                      `Assoc [ ("views", `Int 1234) ]) );
                ( "feedItems",
                  Inertia.Prop.merge ~match_on:[ "id" ] (fun () -> feed_json) );
              ]
            in
            Inertia.render ~config:v3_props_cfg ~session ~req ~title:"V3 Props"
              ~props:v3_props posts_index_spec (empty_index_props ())
            |> persist_session_onto session
        | GET, "/__test/encrypted-secret" -> (
            let session = load_session req in
            match Session.principal session with
            | None ->
                Inertia.redirect ~req ~location:"/__test/encrypted-login"
                |> persist_session_onto session
            | Some _ ->
                Inertia.render ~config:encrypted_cfg ~session ~req
                  ~title:"Encrypted Workspace" posts_index_spec
                  (empty_index_props ())
                |> persist_session_onto session)
        | POST, "/__test/encrypted-logout" ->
            let session = load_session req in
            let mw =
              Inertia.clear_history_on_logout ~session_of_req:(fun _ ->
                  Some session)
            in
            let resp =
              mw
                (fun r ->
                  Session.invalidate session;
                  Inertia.redirect ~req:r ~location:"/__test/encrypted-login")
                req
            in
            persist_session_onto session resp
        | GET, "/__test/encrypted-login" ->
            let session = load_session req in
            let login_props : Starter_shared.Auth_contract.login_page_props =
              {
                action_url = "/login";
                register_url = "/register";
                forgot_password_url = "/forgot-password";
                intended_path = None;
                retry_after_seconds = None;
              }
            in
            Inertia.render ~config:encrypted_cfg ~session ~req ~title:"Sign in"
              login_spec login_props
            |> persist_session_onto session
        | GET, "/__test/ssr-page" ->
            let session = load_session req in
            let login_props : Starter_shared.Auth_contract.login_page_props =
              {
                action_url = "/login";
                register_url = "/register";
                forgot_password_url = "/forgot-password";
                intended_path = None;
                retry_after_seconds = None;
              }
            in
            Inertia.render ~config:ssr_page_cfg ~session ~req ~title:"SSR Login"
              login_spec login_props
            |> persist_session_onto session
        | _ -> app_handler req
      in
      let eio_env =
        object
          method net =
            (stdenv#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t)

          method clock =
            (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t)
        end
      in
      Http.Server.serve ~sw ~env:eio_env ~config:Http.Server.Config.default
        ~bind:(`Tcp ("127.0.0.1", port))
        ~stop:stop_p
        ~on_ready:(fun () ->
          Printf.printf "CONFORMANCE_READY http://127.0.0.1:%d post_id=%s\n%!"
            port
            (Ids.Post_id.to_string pid))
        wrapped_handler)
