open Camavel_shared.Route

let post_id_param = Param.id ~name:"post_id" (module Ids.Post_id)

let posts_index =
  make ~name:"posts.index" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated (Path.s "posts")

let posts_create =
  make ~name:"posts.create" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "posts" / "create")

let posts_store =
  make ~name:"posts.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated (Path.s "posts")

let posts_edit =
  make ~name:"posts.edit" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "posts" /: post_id_param / "edit")

let posts_update =
  make ~name:"posts.update" ~group:Group.Web ~meth:Method.PATCH
    ~access:Auth.Authenticated
    Path.(s "posts" /: post_id_param)

let posts_delete =
  make ~name:"posts.delete" ~group:Group.Web ~meth:Method.DELETE
    ~access:Auth.Authenticated
    Path.(s "posts" /: post_id_param)

let posts_publish =
  make ~name:"posts.publish" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Verified
    Path.(s "posts" /: post_id_param / "publish")

let html_posts_index =
  make ~name:"html.posts.index" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "html" / "posts")

let html_posts_store =
  make ~name:"html.posts.store" ~group:Group.Web ~meth:Method.POST
    ~access:Auth.Authenticated
    Path.(s "html" / "posts")

let html_posts_edit =
  make ~name:"html.posts.edit" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "html" / "posts" /: post_id_param / "edit")

let html_posts_update =
  make ~name:"html.posts.update" ~group:Group.Web ~meth:Method.PATCH
    ~access:Auth.Authenticated
    Path.(s "html" / "posts" /: post_id_param)

let posts_html_index = html_posts_index
let posts_html_edit = html_posts_edit

let login_show =
  make ~name:"login.show" ~group:Group.Web ~meth:Method.GET ~access:Auth.Public
    (Path.s "login")

let healthz =
  make ~name:"healthz" ~group:Group.Web ~meth:Method.GET ~access:Auth.Public
    (Path.s "healthz")

let all_meta =
  [
    meta posts_index;
    meta posts_create;
    meta posts_store;
    meta posts_edit;
    meta posts_update;
    meta posts_delete;
    meta posts_publish;
    meta html_posts_index;
    meta html_posts_store;
    meta html_posts_edit;
    meta html_posts_update;
    meta login_show;
    meta healthz;
  ]
