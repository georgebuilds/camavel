(** Compile-time fail-closed billing entitlement scopes.

    Mirrors [Camavel_sanctum.Middleware]: {!type:entitled} has no public
    constructor other than {!val:requires}, and {!val:billing_scope} accepts
    only entitled entries. Mounting a bare [Camavel_http.Router.entry] inside
    {!val:billing_scope} fails at compile time. *)

(** {1 Types and guards} *)

type 'env entitled
(** A route entry carrying the billing {!Entitlement.requirement} checked before
    reaching the handler. *)

val requires :
  Entitlement.requirement -> 'env Camavel_http.Router.entry -> 'env entitled
(** Attaches a billing entitlement requirement to one route entry. *)

val default_unauthenticated_response :
  Camavel_http.Request.t -> Camavel_http.Response.t
(** Returns HTTP [401 Unauthorized] JSON with
    [Cache-Control: no-store, private]. *)

val default_unentitled_response :
  Entitlement.requirement -> Camavel_http.Request.t -> Camavel_http.Response.t
(** Returns HTTP [403 Forbidden] JSON with [Cache-Control: no-store, private].
*)

val redirect_to_upgrade :
  path:string ->
  Entitlement.requirement ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t
(** Responds with [303 See Other] to [path] (sanitized via
    [Camavel_http.Router.Web.sanitize_intended_target], falling back to
    ["/settings/billing"]) for browser requests, or [403 Forbidden] JSON when
    [Camavel_http.Request.prefers_json req] is [true]. *)

(** {1 Scopes} *)

val billing_scope :
  ?prefix:string ->
  ?middleware:Camavel_http.Middleware.t list ->
  service:Stripe.service ->
  ?load_principal:
    (Camavel_http.Request.t -> Camavel_http.Session.Principal.t option) ->
  owner_of_principal:(Camavel_http.Session.Principal.t -> Billable.owner) ->
  ?on_unauthenticated:(Camavel_http.Request.t -> Camavel_http.Response.t) ->
  ?on_unentitled:
    (Entitlement.requirement ->
    Camavel_http.Request.t ->
    Camavel_http.Response.t) ->
  'env entitled list ->
  'env Camavel_http.Router.entry
(** Wraps every entitled entry in [middleware] followed by fail-closed
    entitlement verification against [service]'s pool and clock.

    When [load_principal] is omitted, reads the authenticated principal from
    [Camavel_http.Session_store.Middleware.get_session]. When no principal is
    present, responds with [on_unauthenticated] (defaulting to
    {!default_unauthenticated_response}) without executing the downstream
    handler. *)

val billing_scope_for_pool :
  ?prefix:string ->
  ?middleware:Camavel_http.Middleware.t list ->
  pool:Camavel_db.Pool.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?load_principal:
    (Camavel_http.Request.t -> Camavel_http.Session.Principal.t option) ->
  owner_of_principal:(Camavel_http.Session.Principal.t -> Billable.owner) ->
  ?on_unauthenticated:(Camavel_http.Request.t -> Camavel_http.Response.t) ->
  ?on_unentitled:
    (Entitlement.requirement ->
    Camavel_http.Request.t ->
    Camavel_http.Response.t) ->
  'env entitled list ->
  'env Camavel_http.Router.entry
(** Like {!billing_scope}, accepting [pool] and [clock] directly without a
    {!Stripe.service} handle. *)
