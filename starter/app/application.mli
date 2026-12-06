(* MIT License. Complete starter HTTP handler wiring sessions, CSRF, Inertia v3, HTMX, and API. *)

val make_handler :
  ?inertia_assets:Camavel_inertia.Vite.resolved_assets ->
  ?default_team_slug:string ->
  Camavel.Env.t ->
  Camavel_http.Middleware.handler
