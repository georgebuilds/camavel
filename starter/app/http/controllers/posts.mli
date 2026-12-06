(* MIT License. Posts CRUD controllers across Inertia v3, HTML/HTMX, and JSON API. *)

val dev_revision : string

val index :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val create :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val store :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val edit :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Starter_shared.Ids.Post_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val update :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Starter_shared.Ids.Post_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val publish :
  Context.t ->
  Camavel_http.Session.Verified_principal.t ->
  Starter_shared.Ids.Post_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val delete :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Starter_shared.Ids.Post_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val html_index :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val html_store :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val html_edit :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Starter_shared.Ids.Post_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val html_update :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Starter_shared.Ids.Post_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val index_api :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val show_api :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Starter_shared.Ids.Post_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val update_api :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Starter_shared.Ids.Post_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val publish_api :
  Context.t ->
  Camavel_http.Session.Verified_principal.t ->
  Starter_shared.Ids.Post_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val healthz :
  Context.t -> unit -> Camavel_http.Request.t -> Camavel_http.Response.t
