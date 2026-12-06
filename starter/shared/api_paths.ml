open Camavel_shared.Route

let post_id_param = Param.id ~name:"post_id" (module Ids.Post_id)

let api_posts_index =
  make ~name:"api.posts.index" ~group:Group.Api ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "api" / "posts")

let api_posts_show =
  make ~name:"api.posts.show" ~group:Group.Api ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "api" / "posts" /: post_id_param)

let api_posts_update =
  make ~name:"api.posts.update" ~group:Group.Api ~meth:Method.PATCH
    ~access:Auth.Authenticated
    Path.(s "api" / "posts" /: post_id_param)

let api_posts_publish =
  make ~name:"api.posts.publish" ~group:Group.Api ~meth:Method.POST
    ~access:Auth.Verified
    Path.(s "api" / "posts" /: post_id_param / "publish")

let all_meta =
  [
    meta api_posts_index;
    meta api_posts_show;
    meta api_posts_update;
    meta api_posts_publish;
  ]
