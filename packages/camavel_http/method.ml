type t = Camavel_shared.Route.Method.t =
  | GET
  | POST
  | PUT
  | PATCH
  | DELETE
  | HEAD
  | OPTIONS
  | QUERY

let to_string = Camavel_shared.Route.Method.to_string
let of_string = Camavel_shared.Route.Method.of_string
let is_state_changing = Camavel_shared.Route.Method.is_state_changing
