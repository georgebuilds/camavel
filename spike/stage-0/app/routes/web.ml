module Router = Framework.Http.Router
module Posts = Http.Controllers.Posts

let bindings : Posts.context Router.binding list =
  [
    Router.authenticated Shared.Web_paths.posts_index Posts.index;
    Router.authenticated Shared.Web_paths.posts_edit Posts.edit;
    Router.authenticated ~max_body_bytes:65_536 Shared.Web_paths.posts_update Posts.update;
    Router.public Shared.Web_paths.login_show Posts.login_show;
    Router.public ~max_body_bytes:(20 * 1024 * 1024) Shared.Web_paths.upload_bench
      Posts.upload_bench;
    Router.public Shared.Web_paths.healthz Posts.healthz;
  ]
