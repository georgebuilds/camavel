(** Sanctum-style personal access tokens for Camavel.

    [camavel_sanctum] is an official optional package. It adds bearer-token
    authentication, abilities, expiry, and token management to an application
    that depends on it, without changing [Camavel_http.Session.Principal.t] or
    any handler signature in the core framework.

    {!module:Token} and {!module:Bearer} generate and parse tokens.
    {!module:Store} owns the dual-dialect token and event tables.
    {!module:Credential} and {!module:Middleware} authenticate a bearer request
    through the router's existing [load_principal] seam. {!module:Ability}
    matches declared requirements exactly. {!module:Prune} manages retention for
    token rows and audit events. *)

(** {1 Modules} *)

module Token = Token
module Bearer = Bearer
module Store = Store
module Prune = Prune
module Ability = Ability
module Credential = Credential
module Middleware = Middleware
module Rate = Rate

(** {1 Fail-closed token scopes} *)

type 'env guarded = 'env Middleware.guarded

val requires :
  Ability.requirement -> 'env Camavel_http.Router.entry -> 'env guarded
(** Attaches an ability requirement to one route. *)

val token_scope :
  ?prefix:string ->
  ?middleware:Camavel_http.Middleware.t list ->
  authenticate:Camavel_http.Middleware.t ->
  'env guarded list ->
  'env Camavel_http.Router.entry
(** Wraps guarded routes in authentication and exact ability enforcement. A bare
    [Router.entry] does not typecheck here, so a route cannot enter a token
    scope without declaring what a token needs. *)
