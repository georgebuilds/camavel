(** Immutable HTTP request abstraction with typed fiber-safe attribute bags,
    body caps, query parsing, and cookie accessors. *)

(** {1 Types and operations} *)

exception Payload_too_large of { max_bytes : int; observed_bytes : int }

module Attr : sig
  type 'a key

  val create_key : name:string -> unit -> 'a key
  val name : _ key -> string
end

type t

val make :
  ?headers:(string * string) list ->
  ?body:string ->
  ?client_addr:string ->
  ?is_secure:bool ->
  meth:Method.t ->
  target:string ->
  unit ->
  t

val make_stream :
  meth:Method.t ->
  raw_target:string ->
  headers:Headers.t ->
  content_length:int64 option ->
  client_addr:string ->
  sw:Eio.Switch.t ->
  body_source:(unit -> Eio.Flow.source_ty Eio.Resource.t) ->
  t

val make_test :
  ?sw:Eio.Switch.t ->
  ?client_addr:string ->
  ?is_secure:bool ->
  ?headers:(string * string) list ->
  ?body:string ->
  Method.t ->
  string ->
  t

val meth : t -> Method.t
val with_method : Method.t -> t -> t
val target : t -> string
val raw_target : t -> string
val path : t -> string
val mount_prefix : t -> string
val with_mounted_path : prefix:string -> path:string -> t -> t
val query : t -> (string * string list) list
val query_param : t -> string -> string option
val headers : t -> Headers.t
val header : t -> string -> string option

val prefers_json : t -> bool
(** Canonical JSON content-negotiation predicate: returns [true] when the
    request targets ["/api"] or ["/api/*"], carries [X-Inertia: true], includes
    ["application/json"] in [Accept], or sends a JSON [Content-Type]. *)

val cookie : t -> string -> string option
val content_length : t -> int64 option
val client_addr : t -> string
val with_client_addr : string -> t -> t

val is_secure : t -> bool
(** [true] when the HTTP connection was accepted over an in-app TLS transport
    (such as [Camavel_driver_tls.Server]), [false] for plain TCP or Unix
    sockets. *)

val with_is_secure : bool -> t -> t
val sw : t -> Eio.Switch.t
val attr : 'a Attr.key -> t -> 'a option
val with_attr : 'a Attr.key -> 'a -> t -> t
val max_body_bytes : t -> int option
val with_max_body_bytes : int -> t -> t
val override_max_body_bytes : int -> t -> t

val body_stream : max_bytes:int -> t -> Eio.Flow.source_ty Eio.Resource.t
(** Wraps the request body source in a byte-counting [Eio.Flow.source]. Raises
    [Payload_too_large] immediately when [Content-Length] exceeds the effective
    body cap or as soon as streamed chunk bytes exceed it without buffering. *)

val read_body :
  max_bytes:int -> t -> (string, [ `Payload_too_large of int ]) result

val body : t -> string
