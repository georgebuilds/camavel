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

type attachment_visibility_dto = Private | Team

type attachment_dto = {
  id : Ids.Attachment_id.t;
  post_id : Ids.Post_id.t;
  original_filename : string;
  mime_type : string;
  byte_size : int64;
  sha256_hex : string;
  visibility : attachment_visibility_dto;
  uploaded_by : Ids.User_id.t option;
  download_url : string;
  delete_url : string;
  created_at : string;
}

type posts_index_props = {
  posts : post_dto list;
  total_count : Ids.Int32_count.t;
  create_url : string;
  html_companion_url : string;
}

type posts_create_props = { team_slug : Ids.Team_slug.t; store_url : string }

type posts_edit_props = {
  post : post_dto;
  attachments : attachment_dto list;
  update_url : string;
  upload_attachment_url : string;
}

type post_attachments_list_dto = {
  post_id : Ids.Post_id.t;
  attachments : attachment_dto list;
}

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
val attachment_visibility_dto : attachment_visibility_dto Contract.t
val attachment_dto : attachment_dto Contract.t
val post_attachments_list_dto : post_attachments_list_dto Contract.t
val posts_index_props : posts_index_props Contract.t
val posts_create_props : posts_create_props Contract.t
val posts_edit_props : posts_edit_props Contract.t
val create_post_input : create_post_input Contract.t
val update_post_input : update_post_input Contract.t
val all : Contract.any list
