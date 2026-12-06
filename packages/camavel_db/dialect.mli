type t = Postgres | Sqlite

val to_string : t -> string
val of_string : string -> (t, string) result
val of_uri : Uri.t -> (t, string) result
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
