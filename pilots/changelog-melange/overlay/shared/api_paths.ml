open Camavel_shared.Route

let release_id_param =
  Param.id ~name:"release_id" (module Releases_contract.Release_id)

let post_id_param = Param.id ~name:"post_id" (module Ids.Post_id)

let attachment_id_param =
  Param.id ~name:"attachment_id" (module Ids.Attachment_id)

let api_releases_index =
  make ~name:"api.releases.index" ~group:Group.Api ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "api" / "releases")

let api_releases_show =
  make ~name:"api.releases.show" ~group:Group.Api ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "api" / "releases" /: release_id_param)

let api_releases_update =
  make ~name:"api.releases.update" ~group:Group.Api ~meth:Method.PATCH
    ~access:Auth.Authenticated
    Path.(s "api" / "releases" /: release_id_param)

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

let api_post_attachments_index =
  make ~name:"api.post_attachments.index" ~group:Group.Api ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "api" / "posts" /: post_id_param / "attachments")

let api_post_attachments_store =
  make ~name:"api.post_attachments.store" ~group:Group.Api ~meth:Method.POST
    ~access:Auth.Authenticated
    Path.(s "api" / "posts" /: post_id_param / "attachments")

let api_post_attachments_download =
  make ~name:"api.post_attachments.download" ~group:Group.Api ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(
      s "api" / "posts" /: post_id_param / "attachments" /+: attachment_id_param
      / "download")

let api_post_attachments_delete =
  make ~name:"api.post_attachments.delete" ~group:Group.Api ~meth:Method.DELETE
    ~access:Auth.Authenticated
    Path.(
      s "api" / "posts" /: post_id_param / "attachments" /+: attachment_id_param)

let healthz =
  make ~name:"healthz" ~group:Group.Api ~meth:Method.GET ~access:Auth.Public
    (Path.s "healthz")

let readyz =
  make ~name:"readyz" ~group:Group.Api ~meth:Method.GET ~access:Auth.Public
    (Path.s "readyz")

let all_meta =
  [
    meta api_releases_index;
    meta api_releases_show;
    meta api_releases_update;
    meta api_posts_index;
    meta api_posts_show;
    meta api_posts_update;
    meta api_posts_publish;
    meta api_post_attachments_index;
    meta api_post_attachments_store;
    meta api_post_attachments_download;
    meta api_post_attachments_delete;
    meta healthz;
    meta readyz;
  ]
