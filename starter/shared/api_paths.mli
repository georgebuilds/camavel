open Camavel_shared.Route

val api_posts_index : (unit, Auth.authenticated) t
val api_posts_show : (Ids.Post_id.t, Auth.authenticated) t
val api_posts_update : (Ids.Post_id.t, Auth.authenticated) t
val api_posts_publish : (Ids.Post_id.t, Auth.verified) t
val all_meta : Meta.t list
