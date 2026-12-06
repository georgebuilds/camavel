module Router = Framework.Http.Router
module Posts = Http.Controllers.Posts

let bindings : Posts.context Router.binding list =
  [ Router.authenticated Shared.Api_paths.api_posts_show Posts.show_api ]
