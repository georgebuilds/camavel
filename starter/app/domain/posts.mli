(* MIT License. Abstract domain smart constructors, Patch application, and DTO mapping for starter Posts. *)

module Post_title : sig
  type t

  val max_chars : int
  val parse : string -> (t, string) result
  val of_string : string -> (t, string) result
  val validate : ?field:string -> string option -> t Camavel.Validation.t
  val to_string : t -> string
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

module Post_subtitle : sig
  type t

  val max_chars : int

  val parse : string -> (t, string) result
  (** Trims input; returns
      [Error "Subtitle cannot be empty when set; use Clear to remove it."] when
      empty and [Error "Subtitle must be at most 180 characters."] when
      [utf8_char_count > 180]. *)

  val of_string : string -> (t, string) result

  val validate_optional :
    ?field:string -> string option -> t option Camavel.Validation.t

  val validate_patch :
    ?field:string ->
    string Camavel_shared.Patch.t ->
    t Camavel_shared.Patch.t Camavel.Validation.t

  val to_string : t -> string
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

module Post_slug : sig
  type t

  val max_chars : int
  val parse : string -> (t, string) result
  val of_string : string -> (t, string) result
  val validate : ?field:string -> string option -> t Camavel.Validation.t
  val to_string : t -> string
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

module Post_body : sig
  type t

  val max_bytes : int
  val parse : string -> (t, string) result
  val of_string : string -> (t, string) result
  val validate : ?field:string -> string option -> t Camavel.Validation.t
  val to_string : t -> string
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

module Post_status : sig
  type t = Draft | Published of string

  val of_db : status:string -> published_at:string option -> (t, string) result
  val to_dto : t -> Starter_shared.Posts_contract.post_status_dto
end

type post = {
  id : Starter_shared.Ids.Post_id.t;
  team_slug : Team_slug.t;
  author_id : Starter_shared.Ids.User_id.t;
  slug : Post_slug.t;
  title : Post_title.t;
  subtitle : Post_subtitle.t option;
  body : Post_body.t;
  status : Post_status.t;
  version : Starter_shared.Ids.Int32_count.t;
  updated_at : string;
}

type create_input = {
  title : Post_title.t;
  slug : Post_slug.t;
  subtitle : Post_subtitle.t option;
  body : Post_body.t;
  publish_now : bool;
}

type validated_patch = {
  title : Post_title.t Camavel_shared.Patch.t;
  slug : Post_slug.t Camavel_shared.Patch.t;
  subtitle : Post_subtitle.t Camavel_shared.Patch.t;
  body : Post_body.t Camavel_shared.Patch.t;
  expected_version : Starter_shared.Ids.Int32_count.t;
}

val revision_seq_of_version : Starter_shared.Ids.Int32_count.t -> int64

val new_post_id :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  unit ->
  Starter_shared.Ids.Post_id.t

val now_rfc3339_utc : float -> string
val to_dto : post -> Starter_shared.Posts_contract.post_dto

val apply_patch :
  post ->
  validated_patch ->
  (post, [ `Cannot_clear_required | `Version_conflict ]) result
