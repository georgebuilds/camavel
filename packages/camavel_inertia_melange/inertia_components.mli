(** Typed Inertia v3 [Head] and [Link] [reason-react] components. *)

(** {1 Modules and types} *)

module Head : sig
  val make : ?title:string -> ?children:React.element -> unit -> React.element
  [@@react.component]
end

module Link : sig
  val make :
    href:string ->
    ?method_:Camavel_shared.Route.Method.t ->
    ?as_:string ->
    ?replace:bool ->
    ?preserve_scroll:bool ->
    ?preserve_state:bool ->
    ?only:string list ->
    ?headers:(string * string) list ->
    ?class_name:string ->
    ?testid:string ->
    children:React.element ->
    unit ->
    React.element
  [@@react.component]

  val route_href : ('params, _) Camavel_shared.Route.t -> 'params -> string
  (** Convenience alias for [Camavel_shared.Route.url]. *)
end
