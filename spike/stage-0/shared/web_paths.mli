open Route

val posts_index : (unit, Auth.authenticated) Route.t
val posts_edit : (Ids.Post_id.t, Auth.authenticated) Route.t
val posts_update : (Ids.Post_id.t, Auth.authenticated) Route.t
val posts_edit_html : (Ids.Post_id.t, Auth.authenticated) Route.t
val login_show : (unit, Auth.public) Route.t
val upload_bench : (unit, Auth.public) Route.t
val healthz : (unit, Auth.public) Route.t
val all_meta : Meta.t list
