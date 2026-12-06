(** Direct-style HTTP handler and middleware composition combinators. *)

(** {1 Types and operations} *)

type handler = Request.t -> Response.t
type t = handler -> handler

val identity : t
val compose : t -> t -> t
val pipeline : t list -> handler -> handler
val with_body_cap : max_bytes:int -> t
val with_default_headers : (string * string) list -> t
