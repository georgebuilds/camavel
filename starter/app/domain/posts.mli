(* MIT License. Domain smart constructors and DTO mapping for starter Posts. *)

module Post_title : sig
  type t

  val of_string : string -> (t, string) result
  val to_string : t -> string
end

module Post_slug : sig
  type t

  val of_string : string -> (t, string) result
  val to_string : t -> string
end

module Post_subtitle : sig
  type t

  val of_string : string -> (t, string) result
  val to_string : t -> string
end

module Post_body : sig
  type t

  val of_string : string -> (t, string) result
  val to_string : t -> string
end

val revision_seq_of_version : int32 -> int64
val new_post_id : unit -> Starter_shared.Ids.Post_id.t
val now_rfc3339_utc : float -> string
val to_dto : Models.Publishing.post -> Starter_shared.Posts_contract.post_dto
