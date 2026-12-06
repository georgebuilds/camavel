open Route

let post_id_param = Param.id ~name:"post_id" (module Ids.Post_id)

let posts_index =
  Route.make ~name:"posts.index" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated (Path.s "posts")

let posts_edit =
  Route.make ~name:"posts.edit" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "posts" /: post_id_param / "edit")

let posts_update =
  Route.make ~name:"posts.update" ~group:Group.Web ~meth:Method.PATCH
    ~access:Auth.Authenticated
    Path.(s "posts" /: post_id_param)

let posts_edit_html =
  Route.make ~name:"posts.edit_html" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "html" / "posts" /: post_id_param / "edit")

let login_show =
  Route.make ~name:"login.show" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Public (Path.s "login")

let upload_bench =
  Route.make ~name:"bench.upload" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Public (Path.s "bench" |> fun p -> Path.(p / "upload"))

let healthz =
  Route.make ~name:"healthz" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Public (Path.s "healthz")

let all_meta =
  [
    Route.meta posts_index;
    Route.meta posts_edit;
    Route.meta posts_update;
    Route.meta posts_edit_html;
    Route.meta login_show;
    Route.meta upload_bench;
    Route.meta healthz;
  ]
