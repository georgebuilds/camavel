(* MIT License. Starter Attachments model with Caqti 3 queries and Batch_loader. *)

open Starter_shared

type visibility = Policies.Attachment_policy.visibility = Private | Team

val visibility_to_string : visibility -> string
val visibility_of_string : string -> (visibility, string) result

type record = {
  id : Ids.Attachment_id.t;
  post_id : Ids.Post_id.t;
  storage_key : Camavel.Storage.Key.t;
  original_filename : string;
  mime_type : string;
  byte_size : int64;
  sha256_hex : string;
  visibility : visibility;
  uploaded_by : Ids.User_id.t option;
  created_at : string;
}

type new_attachment = {
  id : Ids.Attachment_id.t;
  post_id : Ids.Post_id.t;
  storage_key : Camavel.Storage.Key.t;
  original_filename : string;
  mime_type : string;
  byte_size : int64;
  sha256_hex : string;
  visibility : visibility;
  uploaded_by : Ids.User_id.t;
}

val max_attachments_per_post : int
(** Equal to [20]. *)

val new_attachment_id : unit -> Ids.Attachment_id.t
val list_for_post : Camavel_db.Pool.t -> Ids.Post_id.t -> record list
val list_for_post_tx : Camavel_db.Tx.t -> Ids.Post_id.t -> record list

val batch_load_for_posts_tx :
  Camavel_db.Tx.t ->
  Domain.Posts.post list ->
  (Domain.Posts.post * record list) list
(** Uses [Camavel_db.Query.Batch_loader.load_has_many] over
    [WHERE post_id IN (...)] ordered by [created_at ASC, id ASC] so post
    collections load attachments in 1 query rather than N+1 queries. *)

val find_for_post_or_fail_tx :
  Camavel_db.Tx.t ->
  post_id:Ids.Post_id.t ->
  attachment_id:Ids.Attachment_id.t ->
  (record, [> `Not_found of Camavel_db.Error.not_found ]) result

val count_for_post_tx : Camavel_db.Tx.t -> Ids.Post_id.t -> int
val insert_tx : Camavel_db.Tx.t -> new_attachment -> record

val delete_returning_key_tx :
  Camavel_db.Tx.t ->
  post_id:Ids.Post_id.t ->
  attachment_id:Ids.Attachment_id.t ->
  (Camavel.Storage.Key.t, [> `Not_found of Camavel_db.Error.not_found ]) result

val list_keys_for_post_tx :
  Camavel_db.Tx.t -> Ids.Post_id.t -> Camavel.Storage.Key.t list

val to_dto : record -> Posts_contract.attachment_dto
val ensure_registered : unit -> unit
