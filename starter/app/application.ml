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

let serve_file_if_exists ?cache_control path =
  if Sys.file_exists path && not (Sys.is_directory path) then
    try
      let data = In_channel.with_open_bin path In_channel.input_all in
      let headers =
        ("Content-Type", content_type_for_path path)
        ::
        (match cache_control with
        | Some cc -> [ ("Cache-Control", cc) ]
        | None -> [])
      in
      Some
        (Http_lib.Response.make Http_lib.Status.ok
           ~headers:(Http_lib.Headers.of_list headers)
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
          ~cache_control:"public, max-age=31536000, immutable"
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
  let with_session =
    match Http_lib.Request.attr Http.Context.session_key req with
    | Some s -> Http_lib.Request.with_attr Http.Context.session_key s base
    | None -> base
  in
  match Http_lib.Request.attr Http_lib.Trusted_proxy.attr_key req with
  | Some resolved ->
      Http_lib.Request.with_attr Http_lib.Trusted_proxy.attr_key resolved
        with_session
  | None -> with_session

let reset_req_counter = Atomic.make 1

let default_notify_password_reset (env : Camavel.Env.t) ~email ~reset_url =
  let uri = Uri.of_string reset_url in
  let token_opt = Uri.get_query_param uri "token" in
  match token_opt with
  | Some reset_token_plain -> (
      let user_id =
        Result.get_ok
          (Starter_shared.Ids.User_id.of_string
             "019398d1-4a10-7000-8000-000000000000")
      in
      let expires_in_minutes =
        Result.get_ok (Starter_shared.Ids.Int32_count.of_int 60)
      in
      let request_id =
        Printf.sprintf "req_%d_%d" (Unix.getpid ())
          (Atomic.fetch_and_add reset_req_counter 1)
      in
      let payload : Mail.Password_reset_mail.payload =
        {
          user_id;
          recipient_email = email;
          reset_token_plain;
          expires_in_minutes;
          request_id;
        }
      in
      match
        Camavel.Mail.send_now ~config:env.config env.mail
          Mail.Password_reset_mail.mailable payload
      with
      | Ok _ -> ()
      | Error _ -> ())
  | None ->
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
        Html.document
          (Mail.Mail_layout.render_card ~app_name:env.config.app_name
             ~eyebrow:"Security notice" ~heading:"Reset your password"
             ~paragraphs:
               [
                 Html.p []
                   [
                     Html.text
                       (Printf.sprintf
                          "You requested a password reset for your %s account."
                          env.config.app_name);
                   ];
               ]
             ~cta_label:"Reset your password" ~cta_href:reset_url
             ~footer_note:
               "If you did not request a password reset, you can safely ignore \
                this message.")
      in
      let msg : Camavel.Mail.message =
        {
          from_ =
            {
              name = Some env.config.mail_from_name;
              email = env.config.mail_from_address;
            };
          to_ = [ { name = None; email } ];
          cc = [];
          bcc = [];
          reply_to = None;
          subject =
            Printf.sprintf "[%s] Reset your password" env.config.app_name;
          html_body = Some html_body;
          text_body;
          headers = [ ("X-Camavel-Mailable", "auth.password_reset") ];
          idempotency_key = None;
        }
      in
      ignore (env.mail.send msg)

let make_handler ?inertia_assets ?(default_team_slug = "acme") ?password_cost
    ?throttle_policy ?notify_password_reset ?on_error_log (env : Camavel.Env.t)
    : Http_lib.Middleware.handler =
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
          (`Assoc
             [
               ("error", `String "unauthenticated");
               ("message", `String "Authentication required.");
             ])
        |> Http_lib.Response.with_header "Cache-Control" "no-store, private"
    | Route.Group.Web ->
        (if
           Http_lib.Request.meth req = Route.Method.GET
           && Option.is_none
                (Http_lib.Request.header req "X-Inertia-Partial-Data")
         then
           match Http_lib.Request.attr Http.Context.session_key req with
           | Some session -> (
               match
                 Http_lib.Router.Web.sanitize_intended_target
                   (Http_lib.Request.raw_target req)
               with
               | Some target ->
                   Http_lib.Session.put session
                     ~key:Http_lib.Router.Web.intended_url_session_key target
               | None -> ())
           | None -> ());
        if Html.is_htmx req then
          Http_lib.Response.empty Http_lib.Status.ok
          |> Html.Hx.with_redirect
               (Route.url Starter_shared.Web_paths.login_show ())
          |> Http_lib.Response.with_header "Cache-Control" "no-store, private"
        else
          Inertia.redirect ~req
            ~location:(Route.url Starter_shared.Web_paths.login_show ())
          |> Http_lib.Response.add_vary "X-Inertia"
          |> Http_lib.Response.with_header "Cache-Control" "no-store, private"
  in
  let on_unverified group req =
    match group with
    | Route.Group.Api ->
        Http_lib.Response.json Http_lib.Status.forbidden
          (`Assoc
             [
               ("error", `String "email_unverified");
               ("message", `String "Email address verification is required.");
             ])
        |> Http_lib.Response.with_header "Cache-Control" "no-store, private"
    | Route.Group.Web -> Http_lib.Router.Web.default_unverified_response req
  in
  let web_csrf_mw next req =
    let session = Http.Context.session_exn req in
    if not (Route.Method.is_state_changing (Http_lib.Request.meth req)) then
      next req
    else
      let policy =
        Http_lib.Router.csrf_policy_for_request Routes.Web.bindings req
      in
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
          ~session ~policy ?form_token req
      with
      | Ok () -> next req
      | Error err -> Http_lib.Csrf.error_response req err
  in
  let api_csrf_mw next req =
    let session = Http.Context.session_exn req in
    if
      (not (Route.Method.is_state_changing (Http_lib.Request.meth req)))
      || Option.is_none (Http_lib.Session.principal session)
    then next req
    else
      let policy =
        Http_lib.Router.csrf_policy_for_request Routes.Api.bindings req
      in
      match
        Http_lib.Csrf.verify ~allowed_origins:env.config.allowed_origins
          ~session ~policy req
      with
      | Ok () -> next req
      | Error err -> Http_lib.Csrf.error_response req err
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
      Http_lib.Router.scope ~middleware:[ api_csrf_mw ] Routes.Api.bindings;
    ]
    @ Routes.Web.dev_entries ~config:env.config ~fs:env.fs
        ~load_session:Http.Context.session_exn ()
  in
  let router_handler =
    Http_lib.Router.dispatch ~env:ctx
      ~default_max_body_bytes:env.config.max_body_bytes ~load_principal
      ~on_unauthenticated ~on_unverified entries
  in
  let headers_policy =
    let force_https_assumed =
      Camavel.Config.App_env.equal env.config.app_env
        Camavel.Config.App_env.Production
      && String.starts_with ~prefix:"https://"
           (String.lowercase_ascii env.config.app_url)
    in
    Http_lib.Security.Headers_policy.default
      ?csp_override:env.config.csp_override
      ?dev_vite_origin:env.config.dev_vite_origin
      ~hsts_max_age_s:env.config.hsts_max_age_s ~force_https_assumed ()
  in
  let security_cfg : Http_lib.Security.config =
    {
      trusted_proxies = env.config.trusted_proxies;
      headers = headers_policy;
      default_max_body_bytes =
        max env.config.max_body_bytes
          Http.Requests.Upload_attachment.upload_limits.max_total_bytes;
      leak_guard = Camavel.Error_boundary.leak_guard_of_config env.config;
    }
  in
  let scrubber = Camavel.Error_boundary.make_scrubber env.config in
  let core_handler req =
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
                  (Http_lib.Response.content_too_large_for_request
                     ~max_bytes:max_form_body_bytes req_with_session)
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
        let is_secure_cookie =
          env.config.secure_cookies || Http_lib.Trusted_proxy.is_https req
        in
        match env.sessions.persist ~clock:env.clock session with
        | Error _ ->
            Http_lib.Response.text Http_lib.Status.internal_server_error
              "Failed to persist session"
        | Ok cookie_val ->
            let session_cookie =
              if omit || String.length cookie_val = 0 then
                Http_lib.Session.clear_cookie_header
                  ~cookie_name:env.sessions.cookie_name ~secure:is_secure_cookie
              else
                let max_age_s =
                  if Http_lib.Session.remember_me session then
                    ttl_policy.remember_idle_ttl_s
                  else ttl_policy.idle_ttl_s
                in
                Http_lib.Session.cookie_header
                  ~cookie_name:env.sessions.cookie_name ~max_age_s
                  ~secure:is_secure_cookie cookie_val
            in
            resp
            |> Http_lib.Response.add_set_cookie session_cookie
            |> Http_lib.Response.add_set_cookie
                 (Http_lib.Csrf.xsrf_cookie_header ~secure:is_secure_cookie
                    session))
  in
  let secured_inner = Http_lib.Security.middleware security_cfg core_handler in
  let bounded =
    Camavel.Error_boundary.wrap ~app_env:env.config.app_env ~clock:env.clock
      ~scrubber ?on_log:on_error_log secured_inner
  in
  Http_lib.Trusted_proxy.middleware env.config.trusted_proxies (fun req ->
      let resp = bounded req in
      Http_lib.Security.Headers_policy.apply headers_policy req resp)
