type t = {
  meth : Method.t;
  target : string;
  headers : (string * string) list;
  body : string;
}

val make :
  ?headers:(string * string) list ->
  ?body:string ->
  meth:Method.t ->
  target:string ->
  unit ->
  t

val meth : t -> Method.t
val target : t -> string
val headers : t -> (string * string) list
val body : t -> string
