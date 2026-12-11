(** Rate-limit key selection for bearer requests. *)

val key_by :
  ?proxies:Camavel_http.Trusted_proxy.t ->
  unit ->
  Camavel_http.Rate_limit.key_extractor
(** Keys a request that carries an authenticated credential by its public lookup
    id ([token:<lookup_id>]), so one token has its own budget and two clients
    behind one address do not share one. A cookie or unauthenticated request
    falls back to [Camavel_http.Rate_limit.Key_by.user_or_ip], preserving
    today's behaviour.

    The extractor must run after the authenticating middleware: inside
    {!val:Camavel_sanctum.Middleware.token_scope}, pass the rate limiter in
    [?middleware], which executes after authentication. *)

val failure_rule : Camavel.Auth.Throttle.rule
(** Default bearer authentication budget of 20 failures per client address in a
    five-minute fixed window. *)
