type t

val make :
  ?headers:(string * string) list ->
  ?body:string ->
  ?client_addr:string ->
  meth:Method.t ->
  target:string ->
  unit ->
  t

val make_test :
  ?sw:Eio.Switch.t ->
  ?client_addr:string ->
  ?headers:(string * string) list ->
  ?body:string ->
  Method.t ->
  string ->
  t

val meth : t -> Method.t
val target : t -> string
val raw_target : t -> string
val path : t -> string
val query : t -> (string * string list) list
val query_param : t -> string -> string option
val headers : t -> Headers.t
val header : t -> string -> string option
val cookie : t -> string -> string option
val content_length : t -> int64 option
val client_addr : t -> string
val body : t -> string
