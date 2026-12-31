(* MIT License. Web route bindings for Helpdesk Tickets, Auth, and starter Posts. *)

module R = Camavel_http.Router
module W = Helpdesk_shared.Web_paths
module T = Http.Controllers.Tickets
module Tatt = Http.Controllers.Ticket_attachments
module C = Http.Controllers.Posts
module A = Http.Controllers.Auth
module Att = Http.Controllers.Post_attachments

let max_post_body_bytes = 65_536
let max_auth_body_bytes = 16_384

let max_attachment_body_bytes =
  Http.Requests.Upload_attachment.upload_limits.max_total_bytes

let max_ticket_attachment_bytes =
  Http.Requests.Upload_ticket_attachment.upload_limits.max_total_bytes

let bindings =
  [
    R.authenticated W.tickets_index T.index;
    R.authenticated W.tickets_create T.create;
    R.authenticated ~max_body_bytes:max_post_body_bytes W.tickets_store T.store;
    R.authenticated W.tickets_show T.show;
    R.authenticated ~max_body_bytes:max_post_body_bytes W.tickets_triage
      T.triage;
    R.authenticated ~max_body_bytes:max_ticket_attachment_bytes
      W.ticket_attachments_store Tatt.store_web;
    R.authenticated W.ticket_attachments_download Tatt.download;
    R.authenticated W.posts_index C.index;
    R.authenticated W.posts_create C.create;
    R.authenticated ~max_body_bytes:max_post_body_bytes W.posts_store C.store;
    R.authenticated W.posts_edit C.edit;
    R.authenticated ~max_body_bytes:max_post_body_bytes W.posts_update C.update;
    R.authenticated W.posts_delete C.delete;
    R.verified ~max_body_bytes:max_post_body_bytes W.posts_publish C.publish;
    R.authenticated ~max_body_bytes:max_attachment_body_bytes
      W.post_attachments_store Att.store_web;
    R.authenticated W.post_attachments_download Att.download;
    R.authenticated W.post_attachments_delete Att.delete_web;
    R.authenticated W.html_posts_index C.html_index;
    R.authenticated ~max_body_bytes:max_post_body_bytes W.html_posts_store
      C.html_store;
    R.authenticated W.html_posts_edit C.html_edit;
    R.authenticated ~max_body_bytes:max_post_body_bytes W.html_posts_update
      C.html_update;
    R.authenticated ~max_body_bytes:max_attachment_body_bytes
      W.html_post_attachments_store Att.store_html;
    R.authenticated W.html_post_attachments_delete Att.delete_html;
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
    Camavel_http.Rate_limit.Rule.per_minute ~name:"helpdesk.web" ~limit:120
      ~key_by:(Camavel_http.Rate_limit.Key_by.user_or_ip ~proxies ());
  ]

let dev_entries ~config ~fs ?load_session () =
  Camavel.Mail.Dev_inspector.router_entries ~config ~fs ?load_session ()

let verifies_multipart_csrf req =
  Camavel_http.Request.meth req = POST
  && Option.is_some
       (Camavel_shared.Route.match_path W.html_post_attachments_store
          (Camavel_http.Request.path req))
