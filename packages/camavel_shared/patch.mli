type 'a t = Keep | Clear | Set of 'a

val map : ('a -> 'b) -> 'a t -> 'b t
val equal : ('a -> 'a -> bool) -> 'a t -> 'a t -> bool
val is_keep : _ t -> bool
val apply : current:'a option -> 'a t -> 'a option

val apply_required :
  current:'a -> 'a t -> ('a, [ `Cannot_clear_required ]) result
