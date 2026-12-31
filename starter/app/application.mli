(* MIT License. Complete starter HTTP handler wiring sessions, CSRF, auth, Inertia v3, HTMX, and API. *)

val route_meta : Camavel_shared.Route.Meta.t list
(** Mounted route metadata derived directly from [Camavel_http.Router.meta] over
    [Routes.Web.bindings] and [Routes.Api.bindings]. Single source of truth for
    [route:list] and [contract:generate]. *)

val make_handler :
  ?inertia_assets:Camavel_inertia.Vite.resolved_assets ->
  ?entry_key:string ->
  ?react_refresh:bool ->
  ?default_team_slug:string ->
  ?posts_per_page:int ->
  ?password_cost:Camavel.Auth.Password.cost ->
  ?throttle_policy:Camavel.Auth.Throttle.policy ->
  ?notify_password_reset:
    (tx:Camavel_db.Tx.t ->
    user_id:Starter_shared.Ids.User_id.t ->
    email:string ->
    reset_url:string ->
    unit) ->
  ?on_error_log:(Camavel.Error_boundary.scrubbed_log_entry -> unit) ->
  ?web_rate_limits:Camavel_http.Rate_limit.Rule.t list ->
  ?api_rate_limits:Camavel_http.Rate_limit.Rule.t list ->
  ?billing:Camavel_facture.Stripe.service ->
  Camavel.Env.t ->
  Camavel_http.Middleware.handler
