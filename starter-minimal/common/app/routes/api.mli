val bindings : Http.Context.t Camavel_http.Router.entry list

val default_rate_limits :
  proxies:Camavel_http.Trusted_proxy.t -> Camavel_http.Rate_limit.Rule.t list

val load_principal :
  Camavel_http.Request.t -> Camavel_http.Session.Principal.t option

val has_credential : Camavel_http.Request.t -> bool
val track_session_persistence : Camavel_http.Middleware.t
val skip_session_persist : Camavel_http.Request.t -> bool

val entries :
  env:Camavel.Env.t ->
  rate:Camavel_http.Middleware.t ->
  csrf:Camavel_http.Middleware.t ->
  Http.Context.t Camavel_http.Router.entry list
