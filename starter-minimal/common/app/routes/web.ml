module R = Camavel_http.Router
module W = Starter_shared.Web_paths
module H = Http.Controllers.Home
module A = Http.Controllers.Auth

let max_auth_body_bytes = 16_384

let bindings =
  [
    R.public W.home H.show;
    R.public W.register_show A.register_show;
    R.public ~max_body_bytes:max_auth_body_bytes W.register_store
      A.register_store;
    R.public W.login_show A.login_show;
    R.public ~max_body_bytes:max_auth_body_bytes W.login_store A.login_store;
    R.authenticated W.logout A.logout;
    R.public W.forgot_password_show A.forgot_password_show;
    R.public ~max_body_bytes:max_auth_body_bytes W.forgot_password_store
      A.forgot_password_store;
    R.public W.reset_password_show A.reset_password_show;
    R.public ~max_body_bytes:max_auth_body_bytes W.reset_password_store
      A.reset_password_store;
    R.public W.html_register_show A.html_register_show;
    R.public ~max_body_bytes:max_auth_body_bytes W.html_register_store
      A.html_register_store;
    R.public W.html_login_show A.html_login_show;
    R.public ~max_body_bytes:max_auth_body_bytes W.html_login_store
      A.html_login_store;
    R.authenticated W.html_logout A.html_logout;
    R.public W.html_forgot_password_show A.html_forgot_password_show;
    R.public ~max_body_bytes:max_auth_body_bytes W.html_forgot_password_store
      A.html_forgot_password_store;
    R.public W.html_reset_password_show A.html_reset_password_show;
    R.public ~max_body_bytes:max_auth_body_bytes W.html_reset_password_store
      A.html_reset_password_store;
  ]

let default_rate_limits ~proxies =
  [
    Camavel_http.Rate_limit.Rule.per_minute ~name:"starter.web" ~limit:120
      ~key_by:(Camavel_http.Rate_limit.Key_by.user_or_ip ~proxies ());
  ]

let dev_entries ~config ~fs ?load_session () =
  Camavel.Mail.Dev_inspector.router_entries ~config ~fs ?load_session ()

let verifies_multipart_csrf _ = false
