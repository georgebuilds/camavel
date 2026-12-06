(* MIT License. Web route bindings for starter Posts CRUD and HTMX companion. *)

module R = Camavel_http.Router
module W = Starter_shared.Web_paths
module C = Http.Controllers.Posts

let max_post_body_bytes = 65_536

let bindings =
  [
    R.public W.healthz C.healthz;
    R.public W.login_show C.login_show;
    R.authenticated W.posts_index C.index;
    (* Literal /posts/create sits ahead of parameterized /posts/:post_id routes *)
    R.authenticated W.posts_create C.create;
    R.authenticated ~max_body_bytes:max_post_body_bytes W.posts_store C.store;
    R.authenticated W.posts_edit C.edit;
    R.authenticated ~max_body_bytes:max_post_body_bytes W.posts_update C.update;
    R.authenticated W.html_posts_index C.html_index;
    R.authenticated ~max_body_bytes:max_post_body_bytes W.html_posts_store
      C.html_store;
    R.authenticated W.html_posts_edit C.html_edit;
    R.authenticated ~max_body_bytes:max_post_body_bytes W.html_posts_update
      C.html_update;
  ]
