(* MIT License. JSON API route bindings for starter Posts. *)

module R = Camavel_http.Router
module A = Starter_shared.Api_paths
module C = Http.Controllers.Posts
module Att = Http.Controllers.Post_attachments

let max_api_body_bytes = 65_536

let max_attachment_body_bytes =
  Http.Requests.Upload_attachment.upload_limits.max_total_bytes

let bindings =
  [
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
  ]

let default_rate_limits ~proxies =
  [
    Camavel_http.Rate_limit.Rule.per_minute ~name:"starter.api" ~limit:120
      ~key_by:(Camavel_http.Rate_limit.Key_by.user_or_ip ~proxies ());
  ]
