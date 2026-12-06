(* MIT License. JSON API route bindings for starter Posts. *)

val bindings : Http.Context.t Camavel_http.Router.entry list

val default_rate_limits :
  proxies:Camavel_http.Trusted_proxy.t -> Camavel_http.Rate_limit.Rule.t list
