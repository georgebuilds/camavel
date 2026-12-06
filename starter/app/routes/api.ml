(* MIT License. JSON API route bindings for starter Posts. *)

module R = Camavel_http.Router
module A = Starter_shared.Api_paths
module C = Http.Controllers.Posts

let max_api_body_bytes = 65_536

let bindings =
  [
    R.authenticated A.api_posts_show C.show_api;
    R.authenticated ~max_body_bytes:max_api_body_bytes A.api_posts_update
      C.update_api;
    R.verified ~max_body_bytes:max_api_body_bytes A.api_posts_publish
      C.publish_api;
  ]
