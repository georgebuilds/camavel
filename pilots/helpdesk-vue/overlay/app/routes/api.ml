(* MIT License. JSON API route bindings for Helpdesk Tickets and starter Posts. *)

module R = Camavel_http.Router
module A = Helpdesk_shared.Api_paths
module T = Http.Controllers.Tickets
module Tatt = Http.Controllers.Ticket_attachments
module C = Http.Controllers.Posts
module Att = Http.Controllers.Post_attachments

let max_api_body_bytes = 65_536

let max_attachment_body_bytes =
  Http.Requests.Upload_attachment.upload_limits.max_total_bytes

let max_ticket_attachment_bytes =
  Http.Requests.Upload_ticket_attachment.upload_limits.max_total_bytes

let health_config (ctx : Http.Context.t) =
  Camavel.Health.default_config ~service_name:ctx.env.config.app_name
    ~readyz_timeout_s:ctx.env.config.readyz_timeout_s
    ?metrics_bearer_token:ctx.env.config.metrics_bearer_token ()

let bindings =
  [
    R.authenticated A.api_tickets_index T.index_api;
    R.authenticated A.api_tickets_show T.show_api;
    R.authenticated ~max_body_bytes:max_api_body_bytes A.api_tickets_triage
      T.triage_api;
    R.authenticated ~max_body_bytes:max_ticket_attachment_bytes
      A.api_ticket_attachments_store Tatt.store_api;
    R.authenticated A.api_ticket_attachments_download Tatt.download;
    R.authenticated A.api_posts_index C.index_api;
    R.authenticated A.api_posts_show C.show_api;
    R.authenticated ~max_body_bytes:max_api_body_bytes A.api_posts_update
      C.update_api;
    R.verified ~max_body_bytes:max_api_body_bytes A.api_posts_publish
      C.publish_api;
    R.authenticated A.api_post_attachments_index Att.index_api;
    R.authenticated ~max_body_bytes:max_attachment_body_bytes
      A.api_post_attachments_store Att.store_api;
    R.authenticated A.api_post_attachments_download Att.download;
    R.authenticated A.api_post_attachments_delete Att.delete_api;
    R.public A.healthz (fun (ctx : Http.Context.t) () req ->
        Camavel.Health.healthz_response ~telemetry:ctx.env.telemetry
          ~config:(health_config ctx) req);
    R.public A.readyz (fun (ctx : Http.Context.t) () req ->
        Camavel.Health.readyz_response ~pool:ctx.env.db
          ?shutdown:ctx.env.shutdown ~telemetry:ctx.env.telemetry
          ~config:(health_config ctx) req);
  ]

let default_rate_limits ~proxies =
  [
    Camavel_http.Rate_limit.Rule.per_minute ~name:"helpdesk.api" ~limit:120
      ~key_by:(Camavel_http.Rate_limit.Key_by.user_or_ip ~proxies ());
  ]
