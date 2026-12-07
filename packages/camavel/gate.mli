(** Pure synchronous authorization gate combinators and HTTP 403 forbidden
    exception translators. *)

(** {1 Types and operations} *)

type decision = Allow | Deny of string

module Error : sig
  type t = private { reason : string }

  val make : string -> t
  val reason : t -> string
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

exception Forbidden of Error.t

val allow : decision
(** Equal to [Allow]. *)

val deny : string -> decision
(** Constructs [Deny reason], normalizing an empty or whitespace-only string to
    ["This action is unauthorized."]. *)

val allow_if : bool -> reason:string -> decision
(** Returns [Allow] when the condition holds and [deny reason] otherwise. *)

val deny_if : bool -> reason:string -> decision
(** Returns [deny reason] when the condition holds and [Allow] otherwise. *)

val is_allowed : decision -> bool
val is_denied : decision -> bool

val all : decision list -> decision
(** Evaluates decisions left-to-right, returning the first [Deny reason] or
    [Allow] when every element is [Allow]. *)

val any : reason:string -> decision list -> decision
(** Returns [Allow] when at least one element is [Allow]; otherwise returns the
    first [Deny] in the list, or [deny reason] when the list is empty. *)

val authorize : decision -> (unit, Error.t) result
(** Pure result translator: maps [Allow] to [Ok ()] and [Deny reason] to
    [Error (Error.make reason)]. Does not perform any I/O or raise any
    exceptions. *)

val authorize_exn : decision -> unit
(** Maps [Allow] to [()] and raises [Forbidden (Error.make reason)] on
    [Deny reason]. Caught by [Camavel.Error_boundary.wrap] to emit HTTP [403].
*)

val to_response :
  ?code:string -> Camavel_http.Request.t -> Error.t -> Camavel_http.Response.t
(** Renders HTTP [403 Forbidden] with [Cache-Control: no-store, private]:
    - Returns JSON [{"error": code, "message": Error.reason err}] (default
      [code = "forbidden"]) when the request targets [/api/*] or carries
      [Accept: application/json] without [X-Inertia: true].
    - Returns an escaped [Camavel_html] 403 document (with [Vary: X-Inertia] so
      Inertia and HTMX clients render deterministic forbidden feedback) on
      browser routes. *)

val to_realtime_decision : decision -> [ `Allow | `Deny of string ]

val authorize_channel :
  (principal:Camavel_http.Session.Principal.t ->
  channel:string ->
  request:Camavel_http.Request.t ->
  decision) ->
  principal:Camavel_http.Session.Principal.t ->
  channel:string ->
  request:Camavel_http.Request.t ->
  [ `Allow | `Deny of string ]
(** Bridges synchronous [Gate.decision] policies into [Camavel_http.Realtime]
    channel authorization callbacks without creating a circular dependency from
    [camavel_http] to [camavel]. *)

val equal_decision : decision -> decision -> bool
val pp_decision : Format.formatter -> decision -> unit
