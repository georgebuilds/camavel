open Camavel_shared.Route

val api_tickets_index : (unit, Auth.authenticated) t
val api_tickets_show : (Tickets_contract.Ticket_id.t, Auth.authenticated) t
val api_tickets_triage : (Tickets_contract.Ticket_id.t, Auth.authenticated) t

val api_ticket_attachments_store :
  (Tickets_contract.Ticket_id.t, Auth.authenticated) t

val api_ticket_attachments_download :
  ( Tickets_contract.Ticket_id.t * Tickets_contract.Ticket_attachment_id.t,
    Auth.authenticated )
  t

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
