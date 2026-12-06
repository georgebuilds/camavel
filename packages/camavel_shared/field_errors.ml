type t = (string * string list) list

let empty = []
let is_empty = function [] -> true | _ :: _ -> false
let singleton ~field msg = [ (field, [ msg ]) ]

let add_entry acc (field, msgs) =
  let rec loop found = function
    | [] -> if found then [] else [ (field, msgs) ]
    | (k, existing) :: tl ->
        if String.equal k field then (k, existing @ msgs) :: loop true tl
        else (k, existing) :: loop found tl
  in
  loop false acc

let merge left right = List.fold_left add_entry left right

let for_field errs ~field =
  match List.assoc_opt field errs with Some msgs -> msgs | None -> []
