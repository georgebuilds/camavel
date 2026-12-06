(* MIT License. Complete starter HTTP handler wiring sessions, CSRF, Inertia v3, HTMX, and API. *)

module Http_lib = Camavel_http
module Html = Camavel_html
module Inertia = Camavel_inertia
module Route = Camavel_shared.Route

let max_form_body_bytes = 65_536

let is_form_urlencoded req =
  match Http_lib.Request.header req "Content-Type" with
  | Some ct ->
      let low = String.lowercase_ascii ct in
      String.starts_with ~prefix:"application/x-www-form-urlencoded"
        (String.trim low)
  | None -> false

let parse_method_override raw =
  match String.uppercase_ascii (String.trim raw) with
  | "PATCH" -> Some Route.Method.PATCH
  | "PUT" -> Some Route.Method.PUT
  | "DELETE" -> Some Route.Method.DELETE
  | _ -> None

let has_path_traversal rel =
  String.contains rel '\\' || String.contains rel '\x00'
  || List.exists
       (fun seg -> String.equal seg ".." || String.equal seg "")
       (String.split_on_char '/' rel)

let content_type_for_path path =
  if String.ends_with ~suffix:".js" path || String.ends_with ~suffix:".mjs" path
  then "application/javascript; charset=utf-8"
  else if String.ends_with ~suffix:".css" path then "text/css; charset=utf-8"
  else if String.ends_with ~suffix:".json" path then
    "application/json; charset=utf-8"
  else if String.ends_with ~suffix:".svg" path then "image/svg+xml"
  else "application/octet-stream"

let serve_file_if_exists path =
  if Sys.file_exists path && not (Sys.is_directory path) then
    try
      let data = In_channel.with_open_bin path In_channel.input_all in
      Some
        (Http_lib.Response.make Http_lib.Status.ok
           ~headers:
             (Http_lib.Headers.of_list
                [ ("Content-Type", content_type_for_path path) ])
           (Http_lib.Body.String data))
    with Sys_error _ -> None
  else None

let try_serve_static ~(public_dir : string) req =
  if Http_lib.Request.meth req <> Route.Method.GET then None
  else
    let path = Http_lib.Request.path req in
    if String.starts_with ~prefix:"/build/" path then
      let rel = String.sub path 7 (String.length path - 7) in
      if has_path_traversal rel then None
      else
        serve_file_if_exists
          (Filename.concat (Filename.concat public_dir "build") rel)
    else if String.equal path "/assets/htmx.min.js" then
      let candidates =
        [
          Filename.concat public_dir "assets/htmx.min.js";
          "starter/public/assets/htmx.min.js";
          "public/assets/htmx.min.js";
        ]
      in
      List.find_map serve_file_if_exists candidates
    else if String.equal path "/assets/app.css" then
      let candidates =
        [
          Filename.concat public_dir "assets/app.css";
          Filename.concat (Filename.dirname public_dir) "resources/css/app.css";
          "starter/resources/css/app.css";
          "resources/css/app.css";
        ]
      in
      List.find_map serve_file_if_exists candidates
    else None

let shared_props_resolver _req session =
  let user_json =
    match Http_lib.Session.principal session with
    | None -> `Null
    | Some p ->
        `Assoc
          [
            ("id", `String (Camavel_shared.Ids.User_id.to_string p.user_id));
            ("email", `String p.email);
            ( "email_verified_at",
              match p.email_verified_at with
              | Some ts -> `String ts
              | None -> `Null );
          ]
  in
  [ ("auth", `Assoc [ ("user", user_json) ]) ]

let csrf_error_response req err =
  let code_str =
    match err with
    | `Missing_token -> "missing_csrf_token"
    | `Invalid_token -> "invalid_csrf_token"
    | `Origin_mismatch _ -> "origin_mismatch"
    | `Cross_site_fetch -> "cross_site_fetch"
  in
  let msg = Format.asprintf "%a" Http_lib.Csrf.pp_error err in
  Http_lib.Response.json Http_lib.Status.csrf_mismatch
    (`Assoc
       [
         ("error", `String code_str);
         ("message", `String msg);
         ("path", `String (Http_lib.Request.path req));
       ])

let resolve_assets (env : Camavel.Env.t) = function
  | Some assets -> assets
  | None -> (
      match
        Inertia.Vite.resolve ~public_dir:env.config.public_dir
          ~dev_vite_origin:env.config.dev_vite_origin ()
      with
      | Ok assets ->
          Camavel.Env.set_asset_version env assets.asset_version;
          assets
      | Error _ when env.config.app_env = Camavel.Config.App_env.Test ->
          Inertia.Vite.test_stub
            ~asset_version:(Camavel.Env.current_asset_version env)
            ()
      | Error err -> failwith (Inertia.Vite.error_to_string err))

let rebuild_request_with_method ~meth ~body req =
  let base =
    match Http_lib.Request.sw req with
    | sw ->
        Http_lib.Request.make_stream ~meth
          ~raw_target:(Http_lib.Request.raw_target req)
          ~headers:(Http_lib.Request.headers req)
          ~content_length:(Some (Int64.of_int (String.length body)))
          ~client_addr:(Http_lib.Request.client_addr req)
          ~sw
          ~body_source:(fun () ->
            (Eio.Flow.string_source body :> Eio.Flow.source_ty Eio.Resource.t))
    | exception Invalid_argument _ ->
        Http_lib.Request.make
          ~headers:(Http_lib.Headers.to_list (Http_lib.Request.headers req))
          ~body
          ~client_addr:(Http_lib.Request.client_addr req)
          ~meth
          ~target:(Http_lib.Request.raw_target req)
          ()
  in
  match Http_lib.Request.attr Http.Context.session_key req with
  | Some s -> Http_lib.Request.with_attr Http.Context.session_key s base
  | None -> base

let default_notify_password_reset (env : Camavel.Env.t) ~email ~reset_url =
  let text_body =
    Printf.sprintf
      "You requested a password reset for your %s account.\n\n\
       Reset your password using the link below (valid for 60 minutes):\n\
       %s\n\n\
       If you did not request a password reset, you can safely ignore this \
       message."
      env.config.app_name reset_url
  in
  let html_body =
    Printf.sprintf
      "<p>You requested a password reset for your %s account.</p><p><a \
       href=\"%s\">Reset your password</a></p>"
      env.config.app_name reset_url
  in
  let msg : Camavel.Mail.message =
    {
      from_ =
        { name = Some env.config.app_name; email = "noreply@camavel.local" };
      to_ = [ { name = None; email } ];
      cc = [];
      bcc = [];
      reply_to = None;
      subject = Printf.sprintf "Reset your %s password" env.config.app_name;
      html_body = Some html_body;
      text_body;
      headers = [];
      idempotency_key = None;
    }
  in
  ignore (env.mail.send msg)

let make_handler ?inertia_assets ?(default_team_slug = "acme") ?password_cost
    ?throttle_policy ?notify_password_reset (env : Camavel.Env.t) :
    Http_lib.Middleware.handler =
  let assets = resolve_assets env inertia_assets in
  let inertia =
    Inertia.Config.make
      ~asset_version:(fun () -> Camavel.Env.current_asset_version env)
      ~shared_props:shared_props_resolver assets
  in
  let team_slug =
    match Starter_shared.Ids.Team_slug.of_string default_team_slug with
    | Ok s -> s
    | Error msg -> failwith ("Invalid default_team_slug: " ^ msg)
  in
  let auth =
    Camavel.Auth.create ~env ~repo:Models.Accounts.auth_repository
      ?password_cost ?throttle_policy ()
  in
  let notify_password_reset =
    match notify_password_reset with
    | Some fn -> fn
    | None -> default_notify_password_reset env
  in
  let ctx : Http.Context.t =
    { env; inertia; default_team_slug = team_slug; auth; notify_password_reset }
  in
  let ttl_policy = Camavel.Config.session_ttl_policy env.config in
  let load_principal req =
    match Http_lib.Request.attr Http.Context.session_key req with
    | Some session -> Http_lib.Session.principal session
    | None -> None
  in
  let on_unauthenticated group req =
    match group with
    | Route.Group.Api ->
        Http_lib.Response.json Http_lib.Status.unauthorized
          (`Assoc [ ("error", `String "unauthenticated") ])
    | Route.Group.Web ->
        (if Http_lib.Request.meth req = Route.Method.GET then
           match Http_lib.Request.attr Http.Context.session_key req with
           | Some session ->
               let target =
                 Camavel.Auth.sanitize_intended_path ~default:""
                   (Some (Http_lib.Request.raw_target req))
               in
               if String.length target > 0 then
                 Http_lib.Session.put session ~key:"intended_url" target
           | None -> ());
        if Html.is_htmx req then
          Http_lib.Response.empty Http_lib.Status.ok
          |> Html.Hx.with_redirect
               (Route.url Starter_shared.Web_paths.login_show ())
        else
          Inertia.redirect ~req
            ~location:(Route.url Starter_shared.Web_paths.login_show ())
  in
  let on_unverified group _req =
    match group with
    | Route.Group.Api ->
        Http_lib.Response.json Http_lib.Status.forbidden
          (`Assoc [ ("error", `String "email_unverified") ])
    | Route.Group.Web ->
        Http_lib.Response.text Http_lib.Status.forbidden "Email not verified"
  in
  let web_csrf_mw next req =
    let session = Http.Context.session_exn req in
    if not (Route.Method.is_state_changing (Http_lib.Request.meth req)) then
      next req
    else
      let form_token =
        match Http_lib.Request.attr Http.Context.form_fields_key req with
        | Some fields -> (
            match List.assoc_opt Http_lib.Csrf.form_field_name fields with
            | Some (tok :: _) -> Some tok
            | _ -> None)
        | None -> None
      in
      match
        Http_lib.Csrf.verify ~allowed_origins:env.config.allowed_origins
          ~session ?form_token req
      with
      | Ok () -> next req
      | Error err -> csrf_error_response req err
  in
  let inertia_version_mw next req =
    match Inertia.check_version inertia req with
    | Some resp409 -> resp409
    | None -> next req
  in
  let entries =
    [
      Http_lib.Router.scope
        ~middleware:[ web_csrf_mw; inertia_version_mw ]
        Routes.Web.bindings;
      Http_lib.Router.scope Routes.Api.bindings;
    ]
  in
  let router_handler =
    Http_lib.Router.dispatch ~env:ctx
      ~default_max_body_bytes:env.config.max_body_bytes ~load_principal
      ~on_unauthenticated ~on_unverified entries
  in
  fun req ->
    match try_serve_static ~public_dir:env.config.public_dir req with
    | Some static_resp -> static_resp
    | None -> (
        let cookie_value =
          Http_lib.Request.cookie req env.sessions.cookie_name
        in
        let session =
          env.sessions.load_or_create ~clock:env.clock ~cookie_value
        in
        let req_with_session =
          Http_lib.Request.with_attr Http.Context.session_key session req
        in
        let prepared_res =
          if
            Route.Method.is_state_changing (Http_lib.Request.meth req)
            && is_form_urlencoded req
          then
            match
              Http_lib.Request.read_body ~max_bytes:max_form_body_bytes
                req_with_session
            with
            | Error (`Payload_too_large _) ->
                Error
                  (Http_lib.Response.content_too_large
                     ~max_bytes:max_form_body_bytes ())
            | Ok body ->
                let fields = Uri.query_of_encoded body in
                let req_meth =
                  if Http_lib.Request.meth req = Route.Method.POST then
                    match List.assoc_opt "_method" fields with
                    | Some (raw :: _) -> (
                        match parse_method_override raw with
                        | Some m ->
                            rebuild_request_with_method ~meth:m ~body
                              req_with_session
                        | None ->
                            rebuild_request_with_method ~meth:POST ~body
                              req_with_session)
                    | _ ->
                        rebuild_request_with_method ~meth:POST ~body
                          req_with_session
                  else
                    rebuild_request_with_method
                      ~meth:(Http_lib.Request.meth req)
                      ~body req_with_session
                in
                Ok
                  (Http_lib.Request.with_attr Http.Context.form_fields_key
                     fields req_meth)
          else Ok req_with_session
        in
        let resp =
          match prepared_res with
          | Error resp -> resp
          | Ok final_req -> router_handler final_req
        in
        let omit =
          Http_lib.Session.is_invalidated session
          && Option.is_none (Http_lib.Session.principal session)
          && Http_lib.Session.peek_flash session = []
          && Http_lib.Session.peek_errors session = []
        in
        match env.sessions.persist ~clock:env.clock session with
        | Error _ ->
            Http_lib.Response.text Http_lib.Status.internal_server_error
              "Failed to persist session"
        | Ok cookie_val ->
            let session_cookie =
              if omit || String.length cookie_val = 0 then
                Http_lib.Session.clear_cookie_header
                  ~cookie_name:env.sessions.cookie_name
                  ~secure:env.config.secure_cookies
              else
                let max_age_s =
                  if Http_lib.Session.remember_me session then
                    ttl_policy.remember_idle_ttl_s
                  else ttl_policy.idle_ttl_s
                in
                Http_lib.Session.cookie_header
                  ~cookie_name:env.sessions.cookie_name ~max_age_s
                  ~secure:env.config.secure_cookies cookie_val
            in
            resp
            |> Http_lib.Response.add_set_cookie session_cookie
            |> Http_lib.Response.add_set_cookie
                 (Http_lib.Csrf.xsrf_cookie_header
                    ~secure:env.config.secure_cookies session))
