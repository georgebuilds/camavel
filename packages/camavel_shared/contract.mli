(** Pure reified contract descriptor primitives for shared native and Melange
    schemas. *)

type 'a t

val string : string t
val bool : bool t
val int32_count : Ids.Int32_count.t t
val named : string -> 'a t -> 'a t
val schema_name : 'a t -> string option
