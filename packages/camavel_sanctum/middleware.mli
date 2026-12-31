(** Bearer authentication, the guarded token scope, and exact ability
    enforcement.

    The scope is fail closed by construction: {!type:guarded} has no public
    constructor other than {!val:requires}, and {!val:token_scope} accepts only
    guarded entries. A route cannot enter a token scope without declaring the
    abilities a token must hold for it. *)

(** {1 Authenticating middleware} *)

val authenticate :
  ?prefix:string ->
  pool:Camavel_db.Pool.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  principal_of_user_id:
    (Camavel_shared.Ids.User_id.t -> Camavel_http.Session.Principal.t option) ->
  unit ->
  Camavel_http.Middleware.t
(** Builds the middleware that turns one well-formed, live bearer token into a
    {!module:Camavel_sanctum.Credential} attribute and attaches the token
    owner's [Camavel_http.Session.Principal.t]. A request without a bearer
    header passes through unchanged. A malformed, repeated, unknown, expired,
    revoked, or wrong-secret token receives the same [401 invalid_token] answer,
    without a database query when the token does not parse, and never falls back
    to a presented cookie.

    Refused attempts with a known token are recorded in the database. This
    middleware does not limit how often, so prefer
    {!val:Camavel_sanctum.Middleware.authenticate_with_failure_limit} on public
    routes.

    [principal_of_user_id] resolves the owner's current email and verification
    state, so an application can reuse its account repository instead of the
    package guessing a users table shape. [prefix] defaults to
    {!val:Camavel_sanctum.Token.default_prefix}. *)

val authenticate_with_failure_limit :
  ?prefix:string ->
  pool:Camavel_db.Pool.t ->
  app_key:Camavel.Secret.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  find_token:(string -> Store.token option) ->
  principal_of_user_id:
    (Camavel_shared.Ids.User_id.t -> Camavel_http.Session.Principal.t option) ->
  unit ->
  Camavel_http.Middleware.t
(** Authenticates with the [auth_rate_buckets] table and the default
    {!val:Rate.failure_rule}. Install after trusted-proxy middleware and use
    [Store.find_by_lookup_id pool] as [find_token] for standard token storage.
    Exhausted clients receive [429 rate_limited] with [Retry-After] before
    [find_token] runs. Failed bearer authentication charges the bucket.
    Successful authentication and requests without bearer credentials leave it
    unchanged. Concurrent attempts admitted before exhaustion may finish. *)

val bearer_request : Camavel_http.Request.t -> bool
(** [true] when the request carries a bearer [Authorization] header, including a
    malformed or repeated one. Used to leave a cookie that accompanies a bearer
    request untouched. Another scheme, or no header, is [false]. *)

(** {1 Token scopes} *)

type 'env guarded
(** A route entry with the abilities a token must hold to reach it. *)

val requires :
  Ability.requirement -> 'env Camavel_http.Router.entry -> 'env guarded
(** Attaches an ability requirement to one route. Only guarded entries may enter
    {!val:token_scope}. *)

val token_scope :
  ?prefix:string ->
  ?middleware:Camavel_http.Middleware.t list ->
  authenticate:Camavel_http.Middleware.t ->
  'env guarded list ->
  'env Camavel_http.Router.entry
(** Wraps every guarded entry in the authenticating middleware followed by the
    caller's scope middleware and the ability check. [middleware] runs after
    authentication (so a rate limiter and CSRF policy can see the credential)
    and before the ability check. A session request passes the ability check
    unchanged, so cookie behaviour on those routes is unchanged. *)
