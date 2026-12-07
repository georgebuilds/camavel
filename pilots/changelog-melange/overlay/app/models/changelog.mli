open Changelog_shared

type channel = {
  id : Releases_contract.Channel_id.t;
  slug : string;
  name : string;
}

type channel_membership = {
  channel : channel;
  user_id : Camavel_shared.Ids.User_id.t;
  role : Releases_contract.channel_role;
}

type version_conflict = {
  expected_version : Camavel_shared.Ids.Int32_count.t;
  actual_version : Camavel_shared.Ids.Int32_count.t;
  latest : Releases_contract.release_dto;
}

type update_error =
  [ `Not_found of Camavel_db.Error.not_found
  | `Cannot_clear_required
  | `Version_conflict of version_conflict ]

val new_channel_id :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  unit ->
  Releases_contract.Channel_id.t

val new_release_id :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  unit ->
  Releases_contract.Release_id.t

val create_channel_tx :
  Camavel_db.Tx.t ->
  id:Releases_contract.Channel_id.t ->
  slug:string ->
  name:string ->
  channel

val add_membership_tx :
  Camavel_db.Tx.t ->
  channel_id:Releases_contract.Channel_id.t ->
  user_id:Camavel_shared.Ids.User_id.t ->
  role:Releases_contract.channel_role ->
  unit

val find_primary_membership :
  Camavel_db.Pool.t -> Camavel_shared.Ids.User_id.t -> channel_membership option

val find_membership_for_channel :
  Camavel_db.Pool.t ->
  channel_id:Releases_contract.Channel_id.t ->
  user_id:Camavel_shared.Ids.User_id.t ->
  channel_membership option

val list_releases_for_channel :
  Camavel_db.Pool.t ->
  Releases_contract.Channel_id.t ->
  Releases_contract.release_dto list

val find_release :
  Camavel_db.Pool.t ->
  Releases_contract.Release_id.t ->
  Releases_contract.release_dto option

val find_release_tx :
  Camavel_db.Tx.t ->
  Releases_contract.Release_id.t ->
  Releases_contract.release_dto option

val create_release_tx :
  Camavel_db.Tx.t ->
  id:Releases_contract.Release_id.t ->
  channel_id:Releases_contract.Channel_id.t ->
  author_id:Camavel_shared.Ids.User_id.t ->
  ?view_count:int64 ->
  Releases_contract.create_release_input ->
  (Releases_contract.release_dto, Camavel_http.Field_errors.t) result

val update_release_tx :
  Camavel_db.Tx.t ->
  now_iso:string ->
  release_id:Releases_contract.Release_id.t ->
  Releases_contract.update_release_input ->
  (Releases_contract.release_dto, update_error) result

val ensure_registered : unit -> unit
