type 'env entry

val public :
  ?max_body_bytes:int ->
  ?middleware:Middleware.t list ->
  ('params, Camavel_shared.Route.Auth.public) Camavel_shared.Route.t ->
  ('env -> 'params -> Request.t -> Response.t) ->
  'env entry

val authenticated :
  ?max_body_bytes:int ->
  ?middleware:Middleware.t list ->
  ('params, Camavel_shared.Route.Auth.authenticated) Camavel_shared.Route.t ->
  ('env -> Session.Principal.t -> 'params -> Request.t -> Response.t) ->
  'env entry

val verified :
  ?max_body_bytes:int ->
  ?middleware:Middleware.t list ->
  ('params, Camavel_shared.Route.Auth.verified) Camavel_shared.Route.t ->
  ('env -> Session.Verified_principal.t -> 'params -> Request.t -> Response.t) ->
  'env entry

val scope :
  ?prefix:string ->
  ?middleware:Middleware.t list ->
  'env entry list ->
  'env entry
(** Groups route entries under shared middleware and an optional path prefix. *)

val mount :
  prefix:string ->
  ?middleware:Middleware.t list ->
  Middleware.handler ->
  'env entry
(** Mounts a sub-handler under a segment-aligned prefix (e.g. ["/_dev"] or
    ["/sub"]), rewriting [Request.path] to the stripped remainder while
    preserving [Request.raw_target]. *)

val meta : 'env entry list -> Camavel_shared.Route.Meta.t list
(** Extracts deterministic [Route.Meta.t] items for all bound routes in order.
*)

val dispatch :
  env:'env ->
  ?default_max_body_bytes:int ->
  load_principal:(Request.t -> Session.Principal.t option) ->
  on_unauthenticated:(Camavel_shared.Route.Group.t -> Request.t -> Response.t) ->
  on_unverified:(Camavel_shared.Route.Group.t -> Request.t -> Response.t) ->
  'env entry list ->
  Middleware.handler

module Web : sig
  val dispatch :
    env:'env ->
    ?default_max_body_bytes:int ->
    ?middleware:Middleware.t list ->
    login_url:string ->
    load_principal:(Request.t -> Session.Principal.t option) ->
    'env entry list ->
    Middleware.handler
  (** Dispatches browser routes: redirects unauthenticated requests to
      [login_url] ([302] on safe methods, [303] on state-changing methods) and
      returns [403] on unverified principals. *)
end

module Api : sig
  val dispatch :
    env:'env ->
    ?default_max_body_bytes:int ->
    ?middleware:Middleware.t list ->
    load_principal:(Request.t -> Session.Principal.t option) ->
    'env entry list ->
    Middleware.handler
  (** Dispatches JSON API routes: returns [401 {"error":"unauthenticated"}] when
      no principal is present and [403 {"error":"email_unverified"}] when the
      principal's email is unverified. *)
end
