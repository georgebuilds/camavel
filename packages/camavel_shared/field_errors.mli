(** Structured per-field validation error bags exchanged between server
    validation, Inertia error bags, and HTML form helpers. *)

(** {1 Types and operations} *)

type t = (string * string list) list

val empty : t
val is_empty : t -> bool
val singleton : field:string -> string -> t
val merge : t -> t -> t
val for_field : t -> field:string -> string list
