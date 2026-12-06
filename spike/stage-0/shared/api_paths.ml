open Route

let post_id_param = Param.id ~name:"post_id" (module Ids.Post_id)

let api_posts_show =
  Route.make ~name:"api.posts.show" ~group:Group.Api ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "api" / "posts" /: post_id_param)

let all_meta = [ Route.meta api_posts_show ]
