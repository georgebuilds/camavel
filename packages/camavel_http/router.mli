(** Access-indexed GADT HTTP router enforcing public, authenticated, and
    verified guards across web and API routes. *)

(** {1 Types and operations} *)

type 'env entry

val public :
  ?max_body_bytes:int ->
  ?csrf_policy:Csrf.policy ->
  ?middleware:Middleware.t list ->
  ('params, Camavel_shared.Route.Auth.public) Camavel_shared.Route.t ->
  ('env -> 'params -> Request.t -> Response.t) ->
  'env entry

val authenticated :
  ?max_body_bytes:int ->
  ?csrf_policy:Csrf.policy ->
  ?middleware:Middleware.t list ->
  ('params, Camavel_shared.Route.Auth.authenticated) Camavel_shared.Route.t ->
  ('env -> Session.Principal.t -> 'params -> Request.t -> Response.t) ->
  'env entry

val verified :
  ?max_body_bytes:int ->
  ?csrf_policy:Csrf.policy ->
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

val csrf_policy_for_request : 'env entry list -> Request.t -> Csrf.policy
(** Returns the configured [Csrf.policy] for the first route matching the
    request's path and method, defaulting to [Csrf.Enforce]. *)

val dispatch :
  env:'env ->
  ?default_max_body_bytes:int ->
  load_principal:(Request.t -> Session.Principal.t option) ->
  on_unauthenticated:(Camavel_shared.Route.Group.t -> Request.t -> Response.t) ->
  on_unverified:(Camavel_shared.Route.Group.t -> Request.t -> Response.t) ->
  'env entry list ->
  Middleware.handler

module Web : sig
  val intended_url_session_key : string
  (** Equal to ["auth.intended_url"]. Consumed by post-login redirects. *)

  val sanitize_intended_target : string -> string option
  (** Accepts strictly same-origin relative paths starting with a single ['/']
      (rejecting ["//..."], ['\\'], control bytes, ["/login"], ["/logout"],
      ["/register"], ["/forgot-password"], ["/reset-password"], and ["/_dev/"]).
  *)

  val pop_intended_url : Session.t -> fallback:string -> string
  (** Atomically reads and removes [intended_url_session_key], re-validating
      through [sanitize_intended_target] and returning [fallback] when absent.
  *)

  val default_unverified_response :
    ?verification_url:string -> Request.t -> Response.t
  (** Returns HTTP [403 Forbidden] with
      [X-Camavel-Auth-Reason: email_unverified], [Vary: X-Inertia], and
      [Cache-Control: no-store, private], rendering an escaped
      verification-prompt HTML or JSON body linking to [verification_url]
      (default ["/email/verify"]). *)

  val dispatch :
    env:'env ->
    ?default_max_body_bytes:int ->
    ?middleware:Middleware.t list ->
    ?session_of_request:(Request.t -> Session.t option) ->
    ?on_unverified:(Request.t -> Response.t) ->
    login_url:string ->
    load_principal:(Request.t -> Session.Principal.t option) ->
    'env entry list ->
    Middleware.handler
  (** Enforces static [Auth.level] witnesses for browser and Inertia routes:
      - Unauthenticated [Auth.authenticated] or [Auth.verified] visit: records
        [sanitize_intended_target (Request.raw_target req)] in [Session.t] on
        [GET] requests (when [X-Inertia-Partial-Data] is absent), then redirects
        to [login_url] with [302 Found] / [303 See Other] and [Vary: X-Inertia].
      - Authenticated [Auth.verified] visit whose [Principal.email_verified_at]
        is [None]: invokes [on_unverified] (defaulting to
        [default_unverified_response], HTTP [403]). *)
end

module Api : sig
  val dispatch :
    env:'env ->
    ?default_max_body_bytes:int ->
    ?middleware:Middleware.t list ->
    load_principal:(Request.t -> Session.Principal.t option) ->
    'env entry list ->
    Middleware.handler
  (** Enforces static [Auth.level] witnesses for JSON API routes:
      - Unauthenticated visit: HTTP [401 Unauthorized] JSON
        [{"error": "unauthenticated", "message": "Authentication required."}].
      - Unverified [Auth.verified] visit: HTTP [403 Forbidden] JSON
        [{"error": "email_unverified", "message": "Email address verification is
         required."}]. *)
end
