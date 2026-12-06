module Field_errors = Camavel_http.Field_errors

type 'a t = ('a, Field_errors.t) result

val ok : 'a -> 'a t
val error : string -> string -> _ t
val of_field_errors : Field_errors.t -> _ t
val of_result : field:string -> ('a, string) result -> 'a t
val and_then : 'a t -> ('a -> 'b t) -> 'b t
val required_string : field:string -> ?trim:bool -> string option -> string t
val optional_string : ?trim:bool -> string option -> string option t
val int_range : field:string -> min:int -> max:int -> string -> int t
val float_positive : field:string -> string -> float t
val bool_string : field:string -> string -> bool t
val one_of : field:string -> (string * 'a) list -> string -> 'a t
val all : 'a t list -> 'a list t

module Syntax : sig
  val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
  val ( and+ ) : 'a t -> 'b t -> ('a * 'b) t
end
