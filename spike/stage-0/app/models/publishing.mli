val list_posts : Framework.Db.Pool.t -> Domain.Posts.post list
val count_posts : Framework.Db.Tx.t -> int
val find_post : Framework.Db.Pool.t -> Shared.Ids.Post_id.t -> Domain.Posts.post option
val find_post_tx : Framework.Db.Tx.t -> Shared.Ids.Post_id.t -> Domain.Posts.post option

val create_post_tx :
  Framework.Db.Tx.t ->
  id:Shared.Ids.Post_id.t ->
  team_slug:Shared.Ids.Team_slug.t ->
  author_id:Shared.Ids.User_id.t ->
  slug:string ->
  title:string ->
  subtitle:string option ->
  body:string ->
  status:string ->
  published_at:string option ->
  unit

val update_post_tx :
  Framework.Db.Tx.t ->
  post_id:Shared.Ids.Post_id.t ->
  expected_version:Shared.Ids.Int32_count.t ->
  title:string ->
  subtitle:string option ->
  body:string ->
  (Domain.Posts.post, [ `Not_found | `Version_conflict | `Duplicate_slug ]) result
