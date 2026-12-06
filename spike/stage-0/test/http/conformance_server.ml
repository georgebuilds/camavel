module Http = App.Framework.Http
module Session = App.Framework.Session
module Csrf = App.Framework.Csrf
module Db = App.Framework.Db

let ok_exn = function
  | Ok v -> v
  | Error msg -> failwith msg

let seed_conformance_data (env : App.Env.t) =
  let uid = ok_exn (Shared.Ids.User_id.of_string "01950000-0000-7000-8000-000000000501") in
  let pid = ok_exn (Shared.Ids.Post_id.of_string "01950000-0000-7000-8000-000000000601") in
  let team = ok_exn (Shared.Ids.Team_slug.of_string "acme") in
  let cleanup_jobs =
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit @@ "DELETE FROM jobs")
  in
  let cleanup_posts =
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit @@ "DELETE FROM posts")
  in
  let cleanup_sessions =
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit @@ "DELETE FROM sessions")
  in
  let cleanup_users =
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit @@ "DELETE FROM users")
  in
  Db.query_exec env.db cleanup_jobs ();
  Db.query_exec env.db cleanup_posts ();
  Db.query_exec env.db cleanup_sessions ();
  Db.query_exec env.db cleanup_users ();
  let hostile_title =
    "Hello </script><img src=x onerror=alert(1)>\xe2\x80\xa8line\xe2\x80\xa9end"
  in
  let _ =
    Db.transaction env.db (fun tx ->
      App.Models.Accounts.create_user tx ~id:uid ~email:"ada@example.com"
        ~password_hash:"argon2id$conformance"
        ~email_verified_at:(Some "2026-12-05T10:00:00Z");
      App.Models.Publishing.create_post_tx tx ~id:pid ~team_slug:team ~author_id:uid
        ~slug:"hello-ocaml" ~title:hostile_title ~subtitle:(Some "Initial subtitle")
        ~body:"Direct style over Eio." ~status:"published"
        ~published_at:(Some "2026-12-05T10:00:00Z");
      Ok ())
  in
  (uid, pid)

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let port =
    match Sys.getenv_opt "PORT" with
    | Some s -> int_of_string (String.trim s)
    | None -> 18360
  in
  let db_url =
    match Sys.getenv_opt "DATABASE_URL" with
    | Some s -> s
    | None -> "postgresql://postgres:postgres@127.0.0.1:5432/laravel_ml_dev"
  in
  let public_dir =
    match Sys.getenv_opt "PUBLIC_DIR" with
    | Some s -> s
    | None -> "public"
  in
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let clock = stdenv#clock in
  let stop_p, stop_u = Eio.Promise.create () in
  let sigterm_flag = Atomic.make false in
  let pipe_r, pipe_w = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock pipe_w;
  let on_sig _ =
    Atomic.set sigterm_flag true;
    try ignore (Unix.single_write_substring pipe_w "x" 0 1) with _ -> ()
  in
  Sys.set_signal Sys.sigterm (Sys.Signal_handle on_sig);
  Sys.set_signal Sys.sigint (Sys.Signal_handle on_sig);
  Eio.Fiber.fork_daemon ~sw (fun () ->
    let rec wait_term () =
      if Atomic.get sigterm_flag then ()
      else
        match
          Eio.Time.with_timeout clock 0.05 (fun () ->
            Eio_unix.await_readable pipe_r;
            Ok ())
        with
        | Ok () -> ()
        | Error `Timeout -> wait_term ()
    in
    wait_term ();
    if not (Eio.Promise.is_resolved stop_p) then
      Eio.Promise.resolve stop_u ();
    `Stop_daemon);
  let base_cfg = App.Config.make_test ~database_url:db_url ~public_dir () in
  let cfg =
    {
      base_cfg with
      host = "127.0.0.1";
      port;
      allowed_origins = [ Printf.sprintf "http://127.0.0.1:%d" port ];
      asset_version = "conformance-v1";
    }
  in
  App.Application.with_env ~sw ~stdenv ~config:cfg (fun env ->
    let uid, pid = seed_conformance_data env in
    let principal : Session.Principal.t =
      { user_id = uid; email = "ada@example.com"; email_verified_at = Some "2026-12-05T10:00:00Z" }
    in
    let app_handler = App.Application.make_handler env in
    let version_counter = Atomic.make 1 in
    let wrapped_handler (req : Http.Request.t) =
      match Http.Request.meth req, Http.Request.path req with
      | GET, "/__test/login" ->
          let session, raw_tok = Session.Store.load_or_create env.sessions ~cookie_token:None in
          Session.set_principal session (Some principal);
          Session.Store.persist env.sessions session ~raw_token:raw_tok;
          Http.Response.redirect ~status:Http.Status.found
            (Shared.Route.url Shared.Web_paths.posts_index ())
          |> Http.Response.add_header "Set-Cookie"
               (Session.cookie_header ~secure:false raw_tok)
          |> Http.Response.add_header "Set-Cookie"
               (Csrf.xsrf_cookie_header ~secure:false session)
      | POST, "/__test/bump-version" ->
          let next = Atomic.fetch_and_add version_counter 1 + 1 in
          let ver = Printf.sprintf "conformance-v%d" next in
          App.Env.set_asset_version env ver;
          Http.Response.json Http.Status.ok (`Assoc [ ("version", `String ver) ])
      | GET, "/__test/post-state" -> (
          match App.Models.Publishing.find_post env.db pid with
          | None -> Http.Response.json Http.Status.not_found (`Assoc [ ("error", `String "missing") ])
          | Some p ->
              let dto = App.Domain.Posts.to_dto p in
              Http.Response.json Http.Status.ok
                (App.Framework.Contract_yojson.encode Shared.Posts_contract.post_dto dto))
      | _ -> app_handler req
    in
    let eio_env =
      object
        method net = (stdenv#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t)
        method clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t)
      end
    in
    Http.serve ~sw ~env:eio_env ~config:Http.Server_config.default
      ~bind:(`Tcp ("127.0.0.1", port))
      ~stop:stop_p
      ~on_ready:(fun () ->
        Printf.printf "CONFORMANCE_READY http://127.0.0.1:%d post_id=%s\n%!" port
          (Shared.Ids.Post_id.to_string pid))
      wrapped_handler)
