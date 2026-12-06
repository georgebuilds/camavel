(* MIT License. JSON API route bindings for starter Posts. *)

module R = Camavel_http.Router
module A = Starter_shared.Api_paths
module C = Http.Controllers.Posts

let bindings =
  [
    R.authenticated A.api_posts_show C.show_api;
    R.authenticated A.api_posts_update C.update_api;
  ]
