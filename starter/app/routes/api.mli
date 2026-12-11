(* MIT License. JSON API route bindings for starter Posts. *)

val bindings : Http.Context.t Camavel_http.Router.entry list
(** Every API entry in route-declaration order, including token-scoped routes,
    for route metadata, contracts, and CSRF policy lookup. *)

val cookie_bindings : Http.Context.t Camavel_http.Router.entry list
(** API entries that keep the cookie session and CSRF policy. *)

val token_entries : Http.Context.t Camavel_sanctum.Middleware.guarded list
(** API entries that accept bearer tokens, each with its required ability. *)

val load_principal :
  Camavel_http.Request.t -> Camavel_http.Session.Principal.t option
(** Reads a bearer credential first and falls back to the cookie session. *)

val has_credential : Camavel_http.Request.t -> bool
(** [true] when the authenticating middleware attached a token credential. *)

val track_session_persistence : Camavel_http.Middleware.t
(** Sets up request-local tracking before the session middleware runs. *)

val skip_session_persist : Camavel_http.Request.t -> bool
(** Suppresses session persistence for a bearer request matched by the token
    scope. *)

val entries :
  env:Camavel.Env.t ->
  rate:Camavel_http.Middleware.t ->
  csrf:Camavel_http.Middleware.t ->
  Http.Context.t Camavel_http.Router.entry list
(** Runtime API middleware composition: cookie routes keep CSRF, token routes
    check the per-client failure budget before bearer authentication, then rate
    limit authenticated tokens by lookup id. *)

val default_rate_limits :
  proxies:Camavel_http.Trusted_proxy.t -> Camavel_http.Rate_limit.Rule.t list
