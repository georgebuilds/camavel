type 'a t = Keep | Clear | Set of 'a

let map f = function Keep -> Keep | Clear -> Clear | Set v -> Set (f v)

let equal eq a b =
  match (a, b) with
  | Keep, Keep -> true
  | Clear, Clear -> true
  | Set x, Set y -> eq x y
  | _ -> false

let is_keep = function Keep -> true | Clear | Set _ -> false

let apply ~current = function
  | Keep -> current
  | Clear -> None
  | Set v -> Some v

let apply_required ~current = function
  | Keep -> Ok current
  | Clear -> Error `Cannot_clear_required
  | Set v -> Ok v
