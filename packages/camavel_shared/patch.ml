type 'a t = Keep | Clear | Set of 'a

let map f = function Keep -> Keep | Clear -> Clear | Set v -> Set (f v)

let equal eq a b =
  match (a, b) with
  | Keep, Keep -> true
  | Clear, Clear -> true
  | Set x, Set y -> eq x y
  | _ -> false

let is_keep = function Keep -> true | Clear | Set _ -> false

let fold ~keep ~clear ~set = function
  | Keep -> keep
  | Clear -> clear
  | Set v -> set v

let validate f = function
  | Keep -> Ok Keep
  | Clear -> Ok Clear
  | Set v -> ( match f v with Ok v' -> Ok (Set v') | Error _ as e -> e)

let validate_required ~on_clear f = function
  | Keep -> Ok Keep
  | Clear -> Error on_clear
  | Set v -> ( match f v with Ok v' -> Ok (Set v') | Error _ as e -> e)

let apply ~current = function
  | Keep -> current
  | Clear -> None
  | Set v -> Some v

let apply_required ~current = function
  | Keep -> Ok current
  | Clear -> Error `Cannot_clear_required
  | Set v -> Ok v

let pp pp_v fmt = function
  | Keep -> Format.pp_print_string fmt "Keep"
  | Clear -> Format.pp_print_string fmt "Clear"
  | Set v -> Format.fprintf fmt "Set (%a)" pp_v v
