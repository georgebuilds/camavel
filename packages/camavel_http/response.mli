(** HTTP response constructors for text, JSON, HTML, redirects, downloads, and
    streaming bodies. *)

(** {1 Types and operations} *)

type t = { status : Status.t; headers : Headers.t; body : Body.t }

val make : ?headers:Headers.t -> Status.t -> Body.t -> t
val empty : ?headers:Headers.t -> Status.t -> t
val text : ?headers:Headers.t -> Status.t -> string -> t
val html : ?headers:Headers.t -> Status.t -> string -> t
val json : ?headers:Headers.t -> Status.t -> Yojson.Safe.t -> t

val stream :
  ?headers:Headers.t ->
  ?length:int64 ->
  Status.t ->
  (Eio.Flow.sink_ty Eio.Resource.t -> unit) ->
  t

val redirect : ?status:Status.t -> string -> t
val content_too_large : ?max_bytes:int -> unit -> t
val content_too_large_for_request : ?max_bytes:int -> Request.t -> t
val status : t -> Status.t
val headers : t -> Headers.t
val header : t -> string -> string option
val body : t -> Body.t
val body_string : t -> string
val with_header : string -> string -> t -> t
val add_header : string -> string -> t -> t
val add_vary : string -> t -> t
val add_set_cookie : string -> t -> t

type upgrade_handler =
  sw:Eio.Switch.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  stop:unit Eio.Promise.t ->
  input:Eio.Buf_read.t ->
  output:Eio.Buf_write.t ->
  unit

val upgrade : headers:Headers.t -> upgrade_handler -> t
(** Returns a [Response.t] with [status = Status.switching_protocols] ([101])
    and [body = Body.Empty], attaching [upgrade_handler] in a mutex-guarded
    [Ephemeron.K1] table propagated automatically by {!with_header},
    {!add_header}, {!add_vary}, and {!add_set_cookie}. *)

val has_upgrade : t -> bool

(**/**)

module Internal : sig
  val take_upgrade : t -> upgrade_handler option
end
