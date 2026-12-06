module Field_errors : sig
  module String_map : Map.S with type key = string

  type t = string list String_map.t

  val empty : t
  val get : string -> t -> string list
  val for_field : string -> t -> string list
  val first : string -> t -> string option
  val is_empty : t -> bool
  val add : string -> string -> t -> t
  val merge : t -> t -> t
  val to_assoc : t -> (string * string list) list
  val all : t -> (string * string list) list
end

type 'a t = ('a, Field_errors.t) result

val ok : 'a -> 'a t
val error : string -> string -> _ t

module Syntax : sig
  val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
  val ( and+ ) : 'a t -> 'b t -> ('a * 'b) t
end
