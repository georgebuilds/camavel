(* MIT License. Transactional Publishing domain service with inside-Tx policy re-verification. *)

type mutation_error =
  [ `Not_found
  | `Forbidden of Camavel.Gate.Error.t
  | `Cannot_clear_required
  | `Version_conflict of Models.Publishing.version_conflict
  | `Duplicate_slug ]

val update_post :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  db:Camavel_db.Pool.t ->
  principal:Camavel_http.Session.Principal.t ->
  post_id:Starter_shared.Ids.Post_id.t ->
  Domain.Posts.validated_patch ->
  (Domain.Posts.post, mutation_error) result
(** Opens [Camavel_db.Tx.transaction], loads the target post, re-evaluates
    [Camavel.Gate.authorize (Policies.Post_policy.update ~principal post)] on
    the fresh row before executing [UPDATE ... WHERE id = ? AND version = ?],
    enqueues [Jobs.Notify_post_published] atomically on success, and rolls back
    without side effects on [Error (`Forbidden _)]. *)

val publish_post :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  db:Camavel_db.Pool.t ->
  verified:Camavel_http.Session.Verified_principal.t ->
  post_id:Starter_shared.Ids.Post_id.t ->
  ( Domain.Posts.post,
    [ `Not_found | `Forbidden of Camavel.Gate.Error.t ] )
  result
(** Requires [Verified_principal.t], re-evaluates [Post_policy.publish] inside
    [Camavel_db.Tx.transaction], transitions draft status to published, and
    atomically enqueues [Jobs.Notify_post_published] on the same [Tx.t]. *)

val delete_post :
  db:Camavel_db.Pool.t ->
  principal:Camavel_http.Session.Principal.t ->
  post_id:Starter_shared.Ids.Post_id.t ->
  (unit, [ `Not_found | `Forbidden of Camavel.Gate.Error.t ]) result
(** Re-evaluates [Post_policy.delete] inside [Camavel_db.Tx.transaction] before
    executing [DELETE FROM posts WHERE id = ?]. *)

val delete_post_with_storage :
  storage:Camavel.Storage.t ->
  db:Camavel_db.Pool.t ->
  principal:Camavel_http.Session.Principal.t ->
  post_id:Starter_shared.Ids.Post_id.t ->
  (unit, [ `Not_found | `Forbidden of Camavel.Gate.Error.t ]) result
(** Re-evaluates [Post_policy.delete] inside [Camavel_db.Tx.transaction],
    captures child attachment storage keys before executing
    [DELETE FROM posts WHERE id = ?], and unlinks those blobs from [storage]
    strictly after the database transaction commits. *)
