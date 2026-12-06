type context = {
  env : Env.t;
  session : Framework.Session.t;
}

val show_summary : Shared.Ids.Post_id.t -> string
val edit_url : Shared.Ids.Post_id.t -> string

val posts_index_page : Shared.Posts_contract.posts_index_props Framework.Inertia.Page.spec
val posts_edit_page : Shared.Posts_contract.posts_edit_props Framework.Inertia.Page.spec

val index :
  context ->
  Framework.Session.Principal.t ->
  unit ->
  Framework.Http.Request.t ->
  Framework.Http.Response.t

val edit :
  context ->
  Framework.Session.Principal.t ->
  Shared.Ids.Post_id.t ->
  Framework.Http.Request.t ->
  Framework.Http.Response.t

val update :
  context ->
  Framework.Session.Principal.t ->
  Shared.Ids.Post_id.t ->
  Framework.Http.Request.t ->
  Framework.Http.Response.t

val show_api :
  context ->
  Framework.Session.Principal.t ->
  Shared.Ids.Post_id.t ->
  Framework.Http.Request.t ->
  Framework.Http.Response.t

val login_show :
  context ->
  unit ->
  Framework.Http.Request.t ->
  Framework.Http.Response.t

val upload_bench :
  context ->
  unit ->
  Framework.Http.Request.t ->
  Framework.Http.Response.t

val healthz :
  context ->
  unit ->
  Framework.Http.Request.t ->
  Framework.Http.Response.t
