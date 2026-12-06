type t = Camavel_shared.Route.Method.t

val to_string : t -> string
val of_string : string -> (t, string) result
