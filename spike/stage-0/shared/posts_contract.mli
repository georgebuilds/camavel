type post_status_dto =
  | Draft
  | Published of { published_at : string }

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

module Post_dto : sig
  type t = post_dto
end

type posts_index_props = {
  posts : post_dto list;
  total_count : Ids.Int32_count.t;
}

type posts_edit_props = {
  post : post_dto;
  update_url : string;
}

type update_post_input = {
  title : string Patch.t;
  subtitle : string Patch.t;
  body : string Patch.t;
  version : Ids.Int32_count.t;
}

val post_status_dto : post_status_dto Contract.t
val post_dto : post_dto Contract.t
val posts_index_props : posts_index_props Contract.t
val posts_edit_props : posts_edit_props Contract.t
val update_post_input : update_post_input Contract.t
