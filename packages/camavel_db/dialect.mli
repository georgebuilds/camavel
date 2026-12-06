(** Database dialect enumeration ([Postgres] and [Sqlite]) and URI detection
    helpers. *)

(** {1 Types and operations} *)

type t = Postgres | Sqlite

val to_string : t -> string
val of_string : string -> (t, string) result
val of_uri : Uri.t -> (t, string) result

val of_uri_exn : Uri.t -> t
(** Maps ["postgresql"] / ["postgres"] to [Postgres] and ["sqlite3"] /
    ["sqlite"] to [Sqlite]. Raises [Invalid_argument] on missing or unsupported
    schemes. *)

val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
