type t = { status : int; headers : (string * string) list; body : string }

val text : ?status:int -> ?headers:(string * string) list -> string -> t
val json : ?status:int -> ?headers:(string * string) list -> Yojson.Safe.t -> t
val status : t -> int
val headers : t -> (string * string) list
val body : t -> string
