(** Case-insensitive HTTP header collection with multi-value lookup, mutation,
    and cookie helpers. *)

(** {1 Types and operations} *)

type t

val empty : t
val of_list : (string * string) list -> t
val to_list : t -> (string * string) list
val get : t -> string -> string option
val get_all : t -> string -> string list
val set : t -> string -> string -> t
val add : t -> string -> string -> t
val remove : t -> string -> t
val add_vary : t -> string -> t
