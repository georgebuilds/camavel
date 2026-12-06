module Post_title : sig
  type t

  val of_string : string -> (t, string) result
  val to_string : t -> string
  val equal : t -> t -> bool
end

module Post_subtitle : sig
  type t

  val of_string : string -> (t, string) result
  val to_string : t -> string
  val equal : t -> t -> bool
end

module Post_body : sig
  type t

  val of_string : string -> (t, string) result
  val to_string : t -> string
  val equal : t -> t -> bool
end

module Post_status : sig
  type t =
    | Draft
    | Published of string

  val of_db : status:string -> published_at:string option -> (t, string) result
  val to_dto : t -> Shared.Posts_contract.post_status_dto
end

type post = {
  id : Shared.Ids.Post_id.t;
  team_slug : Shared.Ids.Team_slug.t;
  author_id : Shared.Ids.User_id.t;
  slug : string;
  title : Post_title.t;
  subtitle : Post_subtitle.t option;
  body : Post_body.t;
  status : Post_status.t;
  version : Shared.Ids.Int32_count.t;
  updated_at : string;
}

type validated_patch = {
  title : Post_title.t Shared.Patch.t;
  subtitle : Post_subtitle.t Shared.Patch.t;
  body : Post_body.t Shared.Patch.t;
  expected_version : Shared.Ids.Int32_count.t;
}

val revision_seq_of_version : Shared.Ids.Int32_count.t -> int64
val to_dto : post -> Shared.Posts_contract.post_dto

val apply_patch :
  post ->
  validated_patch ->
  (post, [ `Cannot_clear_required | `Version_conflict ]) result
