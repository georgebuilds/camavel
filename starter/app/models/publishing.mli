type post = {
  id : Starter_shared.Ids.Post_id.t;
  team_slug : Starter_shared.Ids.Team_slug.t;
  author_id : Starter_shared.Ids.User_id.t;
  slug : string;
  title : string;
  subtitle : string option;
  body : string;
  status : [ `Draft | `Published of string ];
  version : int32;
  created_at : string;
  updated_at : string;
}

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

val find_post_or_fail :
  Camavel_db.Pool.t ->
  Starter_shared.Ids.Post_id.t ->
  (post, [> `Not_found of Camavel_db.Error.not_found ]) result

val list_posts_by_team :
  Camavel_db.Pool.t -> Starter_shared.Ids.Team_slug.t -> post list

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
  id:Starter_shared.Ids.Post_id.t ->
  team_slug:Starter_shared.Ids.Team_slug.t ->
  author_id:Starter_shared.Ids.User_id.t ->
  slug:string ->
  title:string ->
  subtitle:string option ->
  body:string ->
  status:[ `Draft | `Published of string ] ->
  (post, [ `Duplicate_slug ]) result

val update_post_tx :
  Camavel_db.Tx.t ->
  post_id:Starter_shared.Ids.Post_id.t ->
  expected_version:int32 ->
  slug:string ->
  title:string ->
  subtitle:string option ->
  body:string ->
  ( post,
    [ `Not_found of Camavel_db.Error.not_found
    | `Version_conflict
    | `Duplicate_slug ] )
  result

val ensure_registered : unit -> unit
