open Camavel_shared.Route

val posts_index : (unit, Auth.authenticated) t
val posts_create : (unit, Auth.authenticated) t
val posts_store : (unit, Auth.authenticated) t
val posts_edit : (Ids.Post_id.t, Auth.authenticated) t
val posts_update : (Ids.Post_id.t, Auth.authenticated) t
val posts_delete : (Ids.Post_id.t, Auth.authenticated) t
val posts_publish : (Ids.Post_id.t, Auth.verified) t
val html_posts_index : (unit, Auth.authenticated) t
val html_posts_store : (unit, Auth.authenticated) t
val html_posts_edit : (Ids.Post_id.t, Auth.authenticated) t
val html_posts_update : (Ids.Post_id.t, Auth.authenticated) t
val posts_html_index : (unit, Auth.authenticated) t
val posts_html_edit : (Ids.Post_id.t, Auth.authenticated) t
val login_show : (unit, Auth.public) t
val healthz : (unit, Auth.public) t
val all_meta : Meta.t list
