module Contract = Camavel_shared.Contract
module Patch = Camavel_shared.Patch

module Hex_color : sig
  type t

  val of_string : string -> (t, string) result
  val to_string : t -> string
  val equal : t -> t -> bool
end

type post_status_dto = Draft | Published of { published_at : string }

type post_dto = {
  id : Ids.Post_id.t;
  team_slug : Ids.Team_slug.t;
  slug : string;
  title : string;
  subtitle : string option;
  body : string;
  status : post_status_dto;
  version : Ids.Int32_count.t;
  revision_seq : int64;
  updated_at : string;
}

type posts_index_props = {
  posts : post_dto list;
  total_count : Ids.Int32_count.t;
  create_url : string;
  html_companion_url : string;
}

type posts_create_props = { team_slug : Ids.Team_slug.t; store_url : string }
type posts_edit_props = { post : post_dto; update_url : string }

type create_post_input = {
  title : string;
  slug : string;
  subtitle : string option;
  body : string;
  publish_now : bool;
}

type update_post_input = {
  title : string Patch.t;
  slug : string Patch.t;
  subtitle : string Patch.t;
  body : string Patch.t;
  version : Ids.Int32_count.t;
}

val hex_color : Hex_color.t Contract.t
val post_status_dto : post_status_dto Contract.t
val post_dto : post_dto Contract.t
val posts_index_props : posts_index_props Contract.t
val posts_create_props : posts_create_props Contract.t
val posts_edit_props : posts_edit_props Contract.t
val create_post_input : create_post_input Contract.t
val update_post_input : update_post_input Contract.t
val all : Contract.any list
