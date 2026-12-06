(* MIT License. Streaming attachment upload, listing, deletion, and hardened RFC 5987 download controllers. *)

open Camavel_http
open Starter_shared

val persist_promoted_attachment :
  ?on_after_insert:(Camavel_db.Tx.t -> unit) ->
  env:Camavel.Env.t ->
  principal:Session.Principal.t ->
  active_team:Ids.Team_slug.t ->
  post_id:Ids.Post_id.t ->
  storage_key:Camavel.Storage.Key.t ->
  validated:Requests.Upload_attachment.validated ->
  unit ->
  ( Models.Attachments.record,
    [ `Not_found
    | `Forbidden of Camavel.Gate.Error.t
    | `Validation of Field_errors.t ] )
  result
(** Executes the inside-transaction parent-row lock ([FOR UPDATE] on
    PostgreSQL), policy re-check, 20-attachment cap check, and metadata insert,
    compensating outside [Camavel_db.Tx.t] with [Eio.Cancel.protect] to delete
    [storage_key] whenever the transaction returns [Error _], raises a database
    error, or is cancelled. *)

val delete_attachment_with_post_commit_unlink :
  ?on_after_delete:(Camavel_db.Tx.t -> unit) ->
  env:Camavel.Env.t ->
  principal:Session.Principal.t ->
  active_team:Ids.Team_slug.t ->
  post_id:Ids.Post_id.t ->
  attachment_id:Ids.Attachment_id.t ->
  unit ->
  (unit, [ `Not_found | `Forbidden of Camavel.Gate.Error.t ]) result
(** Commits the database row deletion inside [Camavel_db.Tx.transaction] and
    unlinks the storage object strictly after commit so rolled-back deletes
    preserve blobs on disk. *)

val store_web :
  Context.t -> Session.Principal.t -> Ids.Post_id.t -> Request.t -> Response.t

val store_html :
  Context.t -> Session.Principal.t -> Ids.Post_id.t -> Request.t -> Response.t

val store_api :
  Context.t -> Session.Principal.t -> Ids.Post_id.t -> Request.t -> Response.t

val index_api :
  Context.t -> Session.Principal.t -> Ids.Post_id.t -> Request.t -> Response.t

val download :
  Context.t ->
  Session.Principal.t ->
  Ids.Post_id.t * Ids.Attachment_id.t ->
  Request.t ->
  Response.t

val delete_web :
  Context.t ->
  Session.Principal.t ->
  Ids.Post_id.t * Ids.Attachment_id.t ->
  Request.t ->
  Response.t

val delete_html :
  Context.t ->
  Session.Principal.t ->
  Ids.Post_id.t * Ids.Attachment_id.t ->
  Request.t ->
  Response.t

val delete_api :
  Context.t ->
  Session.Principal.t ->
  Ids.Post_id.t * Ids.Attachment_id.t ->
  Request.t ->
  Response.t
