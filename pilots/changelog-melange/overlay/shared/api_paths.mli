open Camavel_shared.Route

val api_releases_index : (unit, Auth.authenticated) t
val api_releases_show : (Releases_contract.Release_id.t, Auth.authenticated) t
val api_releases_update : (Releases_contract.Release_id.t, Auth.authenticated) t
val api_posts_index : (unit, Auth.authenticated) t
val api_posts_show : (Ids.Post_id.t, Auth.authenticated) t
val api_posts_update : (Ids.Post_id.t, Auth.authenticated) t
val api_posts_publish : (Ids.Post_id.t, Auth.verified) t
val api_post_attachments_index : (Ids.Post_id.t, Auth.authenticated) t
val api_post_attachments_store : (Ids.Post_id.t, Auth.authenticated) t

val api_post_attachments_download :
  (Ids.Post_id.t * Ids.Attachment_id.t, Auth.authenticated) t

val api_post_attachments_delete :
  (Ids.Post_id.t * Ids.Attachment_id.t, Auth.authenticated) t

val healthz : (unit, Auth.public) t
val readyz : (unit, Auth.public) t
val all_meta : Meta.t list
