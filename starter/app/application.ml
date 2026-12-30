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

let make_static_servers ~(env : Camavel.Env.t) =
  let public_dir = env.config.public_dir in
  let public_static =
    Http_lib.Static.make ~fs:env.fs ~root:public_dir ~url_prefix:"/"
      ~cache_rules:
        [
          Http_lib.Static.Cache_rule.prefix "build/"
            "public, max-age=31536000, immutable";
        ]
      ~deny_dotfiles:true
      ~deny_path:(fun rel ->
        String.equal rel "build/manifest.json"
        || String.equal rel "build/.vite"
        || String.starts_with ~prefix:"build/.vite/" rel)
      ()
  in
  let htmx_fallbacks =
    List.map
      (fun root ->
        Http_lib.Static.make ~fs:env.fs ~root ~url_prefix:"/"
          ~deny_dotfiles:true ())
      [ "starter/public"; "public" ]
  in
  let css_fallbacks =
    List.map
      (fun root ->
        Http_lib.Static.make ~fs:env.fs ~root ~url_prefix:"/assets"
          ~deny_dotfiles:true ())
      [
        Filename.concat (Filename.dirname public_dir) "resources/css";
        "starter/resources/css";
        "resources/css";
      ]
  in
  fun req ->
    match Http_lib.Static.try_serve public_static req with
    | Some _ as hit -> hit
    | None ->
        let path = Http_lib.Request.path req in
        if String.equal path "/assets/htmx.min.js" then
          List.find_map
            (fun s -> Http_lib.Static.try_serve s req)
            htmx_fallbacks
        else if String.equal path "/assets/app.css" then
          List.find_map (fun s -> Http_lib.Static.try_serve s req) css_fallbacks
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

let resolve_assets ?entry_key (env : Camavel.Env.t) = function
  | Some assets -> assets
  | None -> (
      match
        Inertia.Vite.resolve ?entry_key ~public_dir:env.config.public_dir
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

let route_meta : Camavel_shared.Route.Meta.t list =
  Http_lib.Router.meta
    [
      Http_lib.Router.scope Routes.Web.bindings;
      Http_lib.Router.scope Routes.Api.bindings;
    ]

let reset_req_counter = Atomic.make 1

let default_notify_password_reset (env : Camavel.Env.t) ~user_id ~email
    ~reset_url =
  let uri = Uri.of_string reset_url in
  let token_opt = Uri.get_query_param uri "token" in
  match token_opt with
  | Some reset_token_plain -> (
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
      | Error err ->
          Printf.eprintf "[camavel] password reset mail delivery failed: %s\n%!"
            (Format.asprintf "%a" Camavel.Mail.pp_error err))
  | None -> (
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
      match env.mail.send msg with
      | Ok _ -> ()
      | Error err ->
          Printf.eprintf "[camavel] password reset mail delivery failed: %s\n%!"
            (Format.asprintf "%a" Camavel.Mail.pp_error err))

let make_handler ?inertia_assets ?entry_key ?(react_refresh = false)
    ?(default_team_slug = "acme") ?(posts_per_page = 20) ?password_cost
    ?throttle_policy ?notify_password_reset ?on_error_log ?web_rate_limits
    ?api_rate_limits ?billing (env : Camavel.Env.t) :
    Http_lib.Middleware.handler =
  let assets = resolve_assets ?entry_key env inertia_assets in
  let inertia =
    Inertia.Config.make ~react_refresh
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
      ?password_cost ?throttle_policy
      ~on_password_reset:(fun tx ~user_id ->
        let now =
          Option.value ~default:Ptime.epoch
            (Ptime.of_float_s (Eio.Time.now env.clock))
        in
        Camavel_sanctum.Store.revoke_for_password_reset tx ~now ~user_id)
      ()
    |> Camavel.Auth.with_password_rehash Models.Accounts.rehash
  in
  let notify_password_reset =
    match notify_password_reset with
    | Some fn -> fn
    | None -> default_notify_password_reset env
  in
  let ctx : Http.Context.t =
    {
      env;
      inertia;
      default_team_slug = team_slug;
      posts_per_page = max 1 posts_per_page;
      auth;
      billing;
      notify_password_reset;
    }
  in
  let ttl_policy = Camavel.Config.session_ttl_policy env.config in
  let load_principal = Routes.Api.load_principal in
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
      | Error `Missing_token when Routes.Web.verifies_multipart_csrf req ->
          (* The upload handler verifies the multipart field after authorization. *)
          next req
      | Error err -> Http_lib.Csrf.error_response req err
  in
  let api_csrf_mw next req =
    if Routes.Api.has_credential req then next req
    else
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
  let web_rate_limit_rules =
    match web_rate_limits with
    | Some rules -> rules
    | None -> Routes.Web.default_rate_limits ~proxies:env.config.trusted_proxies
  in
  let api_rate_limit_rules =
    match api_rate_limits with
    | Some rules -> rules
    | None -> Routes.Api.default_rate_limits ~proxies:env.config.trusted_proxies
  in
  let web_rate_limit_mw =
    Http_lib.Rate_limit.middleware_many ~store:env.rate_limiter
      web_rate_limit_rules
  in
  let api_rate_limit_mw =
    Http_lib.Rate_limit.middleware_many ~store:env.rate_limiter
      api_rate_limit_rules
  in
  let entries =
    [
      Http_lib.Router.scope
        ~middleware:[ web_rate_limit_mw; web_csrf_mw; inertia_version_mw ]
        Routes.Web.bindings;
    ]
    @ Routes.Api.entries ~env ~rate:api_rate_limit_mw ~csrf:api_csrf_mw
    @ Routes.Web.dev_entries ~config:env.config ~fs:env.fs
        ~load_session:Http.Context.session_exn ()
  in
  let default_body_cap = min env.config.max_body_bytes max_form_body_bytes in
  let router_handler =
    Http_lib.Router.dispatch ~env:ctx ~default_max_body_bytes:default_body_cap
      ~load_principal ~on_unauthenticated ~on_unverified entries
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
      default_max_body_bytes = default_body_cap;
      leak_guard = Camavel.Error_boundary.leak_guard_of_config env.config;
    }
  in
  let scrubber = Camavel.Error_boundary.make_scrubber env.config in
  let form_and_router_handler req =
    if
      Route.Method.is_state_changing (Http_lib.Request.meth req)
      && is_form_urlencoded req
    then
      match Http_lib.Request.read_body ~max_bytes:max_form_body_bytes req with
      | Error (`Payload_too_large _) ->
          Http_lib.Response.content_too_large_for_request
            ~max_bytes:max_form_body_bytes req
      | Ok body ->
          let fields = Uri.query_of_encoded body in
          let req_meth =
            if Http_lib.Request.meth req = Route.Method.POST then
              match List.assoc_opt "_method" fields with
              | Some (raw :: _) -> (
                  match parse_method_override raw with
                  | Some m -> Http_lib.Request.with_method m req
                  | None -> req)
              | _ -> req
            else req
          in
          router_handler
            (Http_lib.Request.with_attr Http.Context.form_fields_key fields
               req_meth)
    else router_handler req
  in
  let sessioned_handler =
    Http_lib.Session_store.Middleware.wrap ~store:env.sessions ~clock:env.clock
      ~secure_cookies:env.config.secure_cookies ~policy:ttl_policy
      ~skip_persist:Routes.Api.skip_session_persist form_and_router_handler
    |> Routes.Api.track_session_persistence
  in
  let health_cfg =
    Camavel.Health.default_config ~service_name:env.config.app_name
      ~readyz_timeout_s:env.config.readyz_timeout_s
      ?metrics_bearer_token:env.config.metrics_bearer_token ()
  in
  let try_serve_static = make_static_servers ~env in
  let chaos_enabled = Chaos_probes.is_enabled Sys.getenv_opt in
  let static_or_sessioned req =
    match Chaos_probes.maybe_handle_http ~enabled:chaos_enabled ~env req with
    | Some chaos_resp -> chaos_resp
    | None -> (
        match try_serve_static req with
        | Some static_resp -> static_resp
        | None -> sessioned_handler req)
  in
  let probe_handler =
    Camavel.Health.middleware ~pool:env.db ?shutdown:env.shutdown
      ~telemetry:env.telemetry ~config:health_cfg static_or_sessioned
  in
  let core_handler req =
    if
      Camavel.Config.App_env.equal env.config.app_env
        Camavel.Config.App_env.Development
      && String.equal (Http_lib.Request.path req) "/healthz"
    then (
      (match Http_lib.Request.query_param req "work_ms" with
      | Some raw -> (
          match int_of_string_opt (String.trim raw) with
          | Some ms when ms > 0 ->
              let bounded = min ms 500 in
              Eio.Time.sleep env.clock (float_of_int bounded /. 1000.0)
          | _ -> ())
      | None -> ());
      probe_handler req
      |> Http_lib.Response.with_header "X-Camavel-Gen"
           Http.Controllers.Posts.dev_revision)
    else probe_handler req
  in
  let secured_inner = Http_lib.Security.middleware security_cfg core_handler in
  let bounded =
    Camavel.Error_boundary.wrap ~app_env:env.config.app_env ~clock:env.clock
      ~scrubber ~telemetry:env.telemetry ?on_log:on_error_log secured_inner
  in
  let with_security_headers req =
    let resp = bounded req in
    Http_lib.Security.Headers_policy.apply headers_policy req resp
  in
  let observed =
    Camavel.Telemetry.http_middleware env.telemetry with_security_headers
  in
  Http_lib.Trusted_proxy.middleware env.config.trusted_proxies observed
