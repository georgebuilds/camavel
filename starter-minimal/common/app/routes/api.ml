module R = Camavel_http.Router
module A = Starter_shared.Api_paths

let health_config (ctx : Http.Context.t) =
  Camavel.Health.default_config ~service_name:ctx.env.config.app_name
    ~readyz_timeout_s:ctx.env.config.readyz_timeout_s
    ?metrics_bearer_token:ctx.env.config.metrics_bearer_token ()

let bindings =
  [
    R.public A.healthz (fun (ctx : Http.Context.t) () req ->
        Camavel.Health.healthz_response ~telemetry:ctx.env.telemetry
          ~config:(health_config ctx) req);
    R.public A.readyz (fun (ctx : Http.Context.t) () req ->
        Camavel.Health.readyz_response ~pool:ctx.env.db
          ?shutdown:ctx.env.shutdown ~telemetry:ctx.env.telemetry
          ~config:(health_config ctx) req);
  ]

let default_rate_limits ~proxies =
  [
    Camavel_http.Rate_limit.Rule.per_minute ~name:"starter.api" ~limit:120
      ~key_by:(Camavel_http.Rate_limit.Key_by.user_or_ip ~proxies ());
  ]

let load_principal req =
  match Camavel_http.Request.attr Http.Context.session_key req with
  | Some session -> Camavel_http.Session.principal session
  | None -> None

let has_credential _req = false
let track_session_persistence next = next
let skip_session_persist _req = false
let entries ~env:_ ~rate ~csrf = [ R.scope ~middleware:[ rate; csrf ] bindings ]
