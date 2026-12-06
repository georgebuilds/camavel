(** Liveness ([/healthz]) and readiness ([/readyz]) probe evaluation checking
    database connectivity and graceful shutdown state. *)

(** {1 Types and operations} *)

type readiness_status =
  | Ready of { db_latency_ms : float }
  | Draining
  | Db_unhealthy of { scrubbed_reason : string }

type config = {
  service_name : string;
  version : string;
  readyz_timeout_s : float;
  metrics_bearer_token : Secret.t option;
}

val default_config :
  ?service_name:string ->
  ?version:string ->
  ?readyz_timeout_s:float ->
  ?metrics_bearer_token:Secret.t ->
  unit ->
  config

val check_readiness :
  pool:Camavel_db.Pool.t ->
  ?shutdown:Shutdown.t ->
  redactor:Telemetry.Redactor.t ->
  timeout_s:float ->
  unit ->
  readiness_status
(** Evaluates readiness in strict order: 1. If
    [Option.fold ~none:false ~some:Shutdown.is_draining shutdown] or
    [Camavel_db.Pool.is_draining pool] is [true], returns [Draining] in O(1)
    without touching the database pool. 2. Runs
    [Camavel_db.Pool.ping ~timeout_s pool]. If [Error raw], scrubs [raw] via
    [redactor] and returns [Db_unhealthy { scrubbed_reason }] (or [Draining] if
    a shutdown signal arrived mid-ping). 3. Re-checks [Shutdown.is_draining]
    after the ping completes; returns [Draining] if a signal arrived mid-ping,
    or [Ready { db_latency_ms }]. *)

val healthz_response :
  telemetry:Telemetry.t ->
  config:config ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t
(** Returns HTTP [200 OK] JSON
    [{"schemaVersion": 1, "status": "ok", "service": ..., "version": ...,
     "uptimeSeconds": ...}] with
    [Cache-Control: no-store, no-cache, must-revalidate]. Supports [GET] and
    [HEAD]. Does not access the database or session store. *)

val readyz_response :
  pool:Camavel_db.Pool.t ->
  ?shutdown:Shutdown.t ->
  telemetry:Telemetry.t ->
  config:config ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t
(** Evaluates [check_readiness]:
    - [Ready { db_latency_ms }] -> HTTP [200 OK] JSON
      [{"schemaVersion": 1, "status": "ok", "checks": {"shutdown": "running",
       "database": "ok"}, "dbLatencyMs": ...}].
    - [Draining] -> HTTP [503 Service Unavailable] with [Connection: close] and
      JSON
      [{"schemaVersion": 1, "status": "draining", "checks": {"shutdown":
       "draining", "database": "skipped"}}].
    - [Db_unhealthy { scrubbed_reason }] -> logs a structured [warn] event
      ([component = "health.readyz"], [event = "health.readyz.db_unhealthy"])
      carrying [scrubbed_reason] and [correlationId], and returns HTTP
      [503 Service Unavailable] JSON
      [{"schemaVersion": 1, "status": "db_unhealthy", "checks": {"shutdown":
       "running", "database": "unhealthy"}}]. *)

val metrics_response :
  pool:Camavel_db.Pool.t ->
  telemetry:Telemetry.t ->
  config:config ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t
(** Returns [404 Not Found] when [config.metrics_bearer_token] is [None]. When
    [Some expected], parses [Authorization: Bearer <tok>], wraps [<tok>] via
    [Secret.of_nonempty_token], and verifies [Secret.equal expected candidate]
    in constant time (returning [401 Unauthorized] with
    [WWW-Authenticate: Bearer] on missing or invalid credentials). On success,
    emits JSON when [Accept: application/json] or [?format=json] is requested,
    and Prometheus [text/plain; version=0.0.4; charset=utf-8] otherwise. *)

val middleware :
  pool:Camavel_db.Pool.t ->
  ?shutdown:Shutdown.t ->
  telemetry:Telemetry.t ->
  config:config ->
  Camavel_http.Middleware.t
(** Short-circuits [GET]/[HEAD] ["/healthz"], [GET]/[HEAD] ["/readyz"], and
    [GET] ["/metrics"] ahead of session loading and CSRF checks while sitting
    inside [Telemetry.http_middleware] and [Error_boundary.wrap]. *)
