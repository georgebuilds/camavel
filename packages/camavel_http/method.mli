type t = Camavel_shared.Route.Method.t =
  | GET
  | POST
  | PUT
  | PATCH
  | DELETE
  | HEAD
  | OPTIONS
  | QUERY

val to_string : t -> string
val of_string : string -> t option
val is_state_changing : t -> bool
