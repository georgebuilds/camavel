open Camavel_shared.Route

val posts_index : (unit, Auth.authenticated) t
val posts_create : (unit, Auth.authenticated) t
val posts_store : (unit, Auth.authenticated) t
val posts_edit : (Ids.Post_id.t, Auth.authenticated) t
val posts_update : (Ids.Post_id.t, Auth.authenticated) t
val posts_delete : (Ids.Post_id.t, Auth.authenticated) t
val posts_publish : (Ids.Post_id.t, Auth.verified) t
val post_attachments_store : (Ids.Post_id.t, Auth.authenticated) t

val post_attachments_download :
  (Ids.Post_id.t * Ids.Attachment_id.t, Auth.authenticated) t

val post_attachments_delete :
  (Ids.Post_id.t * Ids.Attachment_id.t, Auth.authenticated) t

val html_posts_index : (unit, Auth.authenticated) t
val html_posts_store : (unit, Auth.authenticated) t
val html_posts_edit : (Ids.Post_id.t, Auth.authenticated) t
val html_posts_update : (Ids.Post_id.t, Auth.authenticated) t
val html_post_attachments_store : (Ids.Post_id.t, Auth.authenticated) t

val html_post_attachments_delete :
  (Ids.Post_id.t * Ids.Attachment_id.t, Auth.authenticated) t

val posts_html_index : (unit, Auth.authenticated) t
val posts_html_edit : (Ids.Post_id.t, Auth.authenticated) t
val register_show : (unit, Auth.public) t
val register_store : (unit, Auth.public) t
val login_show : (unit, Auth.public) t
val login_store : (unit, Auth.public) t
val logout : (unit, Auth.authenticated) t
val forgot_password_show : (unit, Auth.public) t
val forgot_password_store : (unit, Auth.public) t
val reset_password_show : (unit, Auth.public) t
val reset_password_store : (unit, Auth.public) t
val html_register_show : (unit, Auth.public) t
val html_register_store : (unit, Auth.public) t
val html_login_show : (unit, Auth.public) t
val html_login_store : (unit, Auth.public) t
val html_logout : (unit, Auth.authenticated) t
val html_forgot_password_show : (unit, Auth.public) t
val html_forgot_password_store : (unit, Auth.public) t
val html_reset_password_show : (unit, Auth.public) t
val html_reset_password_store : (unit, Auth.public) t
val billing_settings : (unit, Auth.authenticated) t
val billing_checkout : (unit, Auth.authenticated) t
val billing_portal : (unit, Auth.authenticated) t
val billing_swap : (unit, Auth.authenticated) t
val billing_quantity : (unit, Auth.authenticated) t
val billing_cancel : (unit, Auth.authenticated) t
val billing_resume : (unit, Auth.authenticated) t
val billing_invoice_hosted : (unit, Auth.authenticated) t
val html_billing_settings : (unit, Auth.authenticated) t
val stripe_webhook : (unit, Auth.public) t
val healthz : (unit, Auth.public) t
val all_meta : Meta.t list
