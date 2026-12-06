(* MIT License. Starter Publishing model with 3-state Patch_sql updates and optimistic locking. *)

type post = Domain.Posts.post

type version_conflict = {
  expected_version : Starter_shared.Ids.Int32_count.t;
  actual_version : Starter_shared.Ids.Int32_count.t;
  latest : Domain.Posts.post;
}

type update_error =
  [ `Not_found of Camavel_db.Error.not_found
  | `Duplicate_slug
  | `Cannot_clear_required
  | `Version_conflict of version_conflict ]

module Scopes : sig
  val by_team : Starter_shared.Ids.Team_slug.t -> Camavel_db.Query.Scope.t
  val published_only : Camavel_db.Query.Scope.t

  val by_author :
    Starter_shared.Ids.User_id.t ->
    Camavel_db.Dialect.t ->
    Camavel_db.Query.Scope.t

  val newest_first : Camavel_db.Query.Scope.t
end

val find_post : Camavel_db.Pool.t -> Starter_shared.Ids.Post_id.t -> post option

val find_post_tx :
  Camavel_db.Tx.t -> Starter_shared.Ids.Post_id.t -> post option

val find_post_for_update_tx :
  Camavel_db.Tx.t -> Starter_shared.Ids.Post_id.t -> post option
(** Loads the post row inside [tx], acquiring a PostgreSQL [FOR UPDATE] row lock
    (SQLite serializes writers via [BEGIN IMMEDIATE]). *)

val find_post_or_fail :
  Camavel_db.Pool.t ->
  Starter_shared.Ids.Post_id.t ->
  (post, [> `Not_found of Camavel_db.Error.not_found ]) result

val list_posts_by_team :
  ?limit:int -> Camavel_db.Pool.t -> Starter_shared.Ids.Team_slug.t -> post list

val find_by_team_and_slug_tx :
  Camavel_db.Tx.t ->
  team_slug:Starter_shared.Ids.Team_slug.t ->
  slug:string ->
  post option

val list_posts_offset :
  ?scope:Camavel_db.Query.Scope.t ->
  page:int ->
  per_page:int ->
  Camavel_db.Pool.t ->
  post Camavel_db.Query.Page.offset

val list_posts_keyset :
  ?scope:Camavel_db.Query.Scope.t ->
  ?after:Camavel_db.Query.Page.Cursor.t ->
  per_page:int ->
  Camavel_db.Pool.t ->
  post Camavel_db.Query.Page.keyset

val load_authors :
  Camavel_db.Pool.t -> post list -> (post * Accounts.user option) list
(** Uses [Camavel_db.Query.Batch_loader.load_many] over [Accounts.load_by_ids]
    so loading authors for N posts executes at most 1 SQL query (0 when N = 0).
*)

val create_post_tx :
  Camavel_db.Tx.t ->
  now_iso:string ->
  id:Starter_shared.Ids.Post_id.t ->
  team_slug:Domain.Team_slug.t ->
  author_id:Starter_shared.Ids.User_id.t ->
  Domain.Posts.create_input ->
  (Domain.Posts.post, Camavel.Validation.Field_errors.t) result
(** Runs inside [Camavel.Validation.savepoint_on_unique_field] matching
    [posts_team_slug_key] / [["posts.team_slug"; "posts.slug"]] -> field
    ["slug"]. *)

val update_post_tx :
  Camavel_db.Tx.t ->
  now_iso:string ->
  post_id:Starter_shared.Ids.Post_id.t ->
  Domain.Posts.validated_patch ->
  (Domain.Posts.post, update_error) result
(** Executes the atomic [WHERE id = $1 AND version = $2 RETURNING ...] update
    wrapped in [Camavel_db.Tx.savepoint_on_unique]. When [RETURNING] yields 0
    rows, queries [find_post_tx]: returns [Error (`Not_found _)] if deleted or
    [Error (`Version_conflict { expected_version; actual_version; latest })]
    carrying the fresh database row so conflict responses include [latest]. *)

val publish_post_tx :
  Camavel_db.Tx.t ->
  now_iso:string ->
  post_id:Starter_shared.Ids.Post_id.t ->
  Domain.Posts.post option
(** Transitions a post to [status = 'published'] with [published_at] populated
    and increments [version]. *)

val delete_post_tx :
  Camavel_db.Tx.t -> post_id:Starter_shared.Ids.Post_id.t -> unit
(** Deletes the post row with [id = post_id] inside the caller's transaction. *)

val ensure_registered : unit -> unit
