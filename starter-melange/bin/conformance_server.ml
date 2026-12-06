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
