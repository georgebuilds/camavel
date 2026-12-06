(* MIT License. Complete starter HTTP handler wiring sessions, CSRF, auth, Inertia v3, HTMX, and API. *)

val make_handler :
  ?inertia_assets:Camavel_inertia.Vite.resolved_assets ->
  ?default_team_slug:string ->
  ?password_cost:Camavel.Auth.Password.cost ->
  ?throttle_policy:Camavel.Auth.Throttle.policy ->
  ?notify_password_reset:(email:string -> reset_url:string -> unit) ->
  ?on_error_log:(Camavel.Error_boundary.scrubbed_log_entry -> unit) ->
  Camavel.Env.t ->
  Camavel_http.Middleware.handler
