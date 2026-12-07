(* Compiled in (modes :standard melange) with zero PPX; imported directly by
   native controllers and Melange .mlx React components without TS codegen. *)
open Camavel_shared
module Channel_id : Ids.BRANDED_ID
module Release_id : Ids.BRANDED_ID

type release_state = Draft | Published
type channel_role = Editor | Maintainer

val release_state_to_string : release_state -> string
val release_state_of_string : string -> (release_state, string) result
val channel_role_to_string : channel_role -> string
val channel_role_of_string : string -> (channel_role, string) result

type release_dto = {
  id : Release_id.t;
  channel_id : Channel_id.t;
  channel_slug : string;
  semver_tag : string;
  title : string;
  breaking_notes : string option;
  highlights_md : string;
  state : release_state;
  view_count : int64;
  version : Ids.Int32_count.t;
  published_at : string option;
}

type create_release_input = {
  channel_slug : string;
  semver_tag : string;
  title : string;
  highlights_md : string;
  breaking_notes : string option;
}

type update_release_input = {
  title : string Patch.t;
  highlights_md : string Patch.t;
  breaking_notes : string Patch.t;
  state : release_state Patch.t;
  version : Ids.Int32_count.t;
}

type releases_index_props = {
  channel_name : string;
  releases : release_dto list;
  create_url : string;
}

type releases_create_props = {
  channel_slug : string;
  channel_name : string;
  store_url : string;
  index_url : string;
}

type releases_edit_props = {
  release : release_dto;
  update_url : string;
  conflict_latest : release_dto option;
}

val release_state : release_state Contract.t
val release_dto : release_dto Contract.t
val create_release_input : create_release_input Contract.t
val update_release_input : update_release_input Contract.t
val releases_index_props : releases_index_props Contract.t
val releases_create_props : releases_create_props Contract.t
val releases_edit_props : releases_edit_props Contract.t
val all : Contract.any list
