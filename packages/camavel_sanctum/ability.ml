(* MIT License. Ability requirements and exact-name matching. *)

type requirement = All of string list | Any of string list

let names = function All names | Any names -> names

let satisfies ~abilities requirement =
  let has name = List.exists (String.equal name) abilities in
  match requirement with
  | All names when names <> [] -> List.for_all has names
  | Any names when names <> [] -> List.exists has names
  | All _ | Any _ -> false

let pp_requirement fmt = function
  | All names -> Format.fprintf fmt "All [%s]" (String.concat "; " names)
  | Any names -> Format.fprintf fmt "Any [%s]" (String.concat "; " names)

let requirement_to_string = function
  | All names -> String.concat " " names
  | Any names -> String.concat ", " names
