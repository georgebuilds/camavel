(* MIT License. Web route bindings for starter Posts CRUD and HTMX companion. *)

val bindings : Http.Context.t Camavel_http.Router.entry list

val default_rate_limits :
  proxies:Camavel_http.Trusted_proxy.t -> Camavel_http.Rate_limit.Rule.t list

val dev_entries :
  config:Camavel.Config.t ->
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  ?load_session:(Camavel_http.Request.t -> Camavel_http.Session.t) ->
  unit ->
  Http.Context.t Camavel_http.Router.entry list

val verifies_multipart_csrf : Camavel_http.Request.t -> bool
