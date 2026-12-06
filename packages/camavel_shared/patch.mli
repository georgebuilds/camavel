(** Three-state patch values ([Keep], [Clear], and [Set]) for partial updates
    shared identically across OCaml, TypeScript, and Melange. *)

(** {1 Types and operations} *)

type 'a t = Keep | Clear | Set of 'a

val map : ('a -> 'b) -> 'a t -> 'b t
val equal : ('a -> 'a -> bool) -> 'a t -> 'a t -> bool
val is_keep : _ t -> bool
val fold : keep:'r -> clear:'r -> set:('a -> 'r) -> 'a t -> 'r
val validate : ('a -> ('b, 'e) result) -> 'a t -> ('b t, 'e) result

val validate_required :
  on_clear:'e -> ('a -> ('b, 'e) result) -> 'a t -> ('b t, 'e) result

val apply : current:'a option -> 'a t -> 'a option

val apply_required :
  current:'a -> 'a t -> ('a, [ `Cannot_clear_required ]) result

val pp : (Format.formatter -> 'a -> unit) -> Format.formatter -> 'a t -> unit
