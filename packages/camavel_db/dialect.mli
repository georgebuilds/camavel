type t = Postgres | Sqlite

val of_uri : Uri.t -> (t, string) result
val to_string : t -> string
val equal : t -> t -> bool
