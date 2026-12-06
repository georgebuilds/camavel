type t = { status : Status.t; headers : Headers.t; body : Body.t }

val make : ?headers:Headers.t -> Status.t -> Body.t -> t
val empty : ?headers:Headers.t -> Status.t -> t
val text : ?headers:Headers.t -> Status.t -> string -> t
val html : ?headers:Headers.t -> Status.t -> string -> t
val json : ?headers:Headers.t -> Status.t -> Yojson.Safe.t -> t
val redirect : ?status:Status.t -> string -> t
val status : t -> Status.t
val headers : t -> Headers.t
val header : t -> string -> string option
val body : t -> Body.t
val body_string : t -> string
val with_header : string -> string -> t -> t
val add_header : string -> string -> t -> t
val add_vary : string -> t -> t
