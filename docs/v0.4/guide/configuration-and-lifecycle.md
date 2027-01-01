---
title: Configuration and lifecycle
description: "Applicative startup configuration decoding, Secret.t and Database_url.t redaction, Camavel.Env.t capabilities, LIFO resource cleanup, request deadlines, and graceful SIGTERM draining."
---

# Configuration and lifecycle

Camavel validates all configuration at startup in a single applicative pass, wraps secrets in opaque types that cannot accidentally serialize to logs or JSON, and manages process startup and shutdown through structured Eio scopes.

## Applicative startup configuration (`Camavel.Config`)

Rather than failing on the first missing environment variable, `Camavel.Config.decode` uses applicative syntax (`let+` and `and+` from `Camavel.Config.Source.Syntax`) to accumulate every missing or malformed key into a structured `Boot_error.t` list before exiting with code `3`.

Process environment variables take precedence over `.env`. An explicit empty value in the process environment shadows `.env` instead of silently falling through to a stale file value.

```ocaml check
let decode_sample_config () =
  let src =
    Camavel.Config.Source.of_assoc
      [
        ("APP_ENV", "test");
        ("APP_NAME", "Acme Publishing");
        ("APP_KEY", "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef");
        ("DATABASE_URL", "sqlite3::memory:");
        ("PORT", "8080");
      ]
  in
  match Camavel.Config.decode src with
  | Ok cfg -> Ok (cfg.app_name, cfg.port, Camavel.Config.fingerprint cfg)
  | Error issues -> Error (Camavel.Config.Boot_error.to_human_string issues)
```

`Camavel.Config.fingerprint` computes a deterministic 64-hex SHA-256 digest over non-secret configuration fields (`app_env`, `host`, `port`, database dialect and non-secret target, timeouts, and origins) so operators and tests can detect configuration changes without exposing credentials.

## Secret redaction (`Camavel.Secret` and `Camavel_db.Database_url`)

Two opaque types prevent accidental credential leaks:

- `Camavel.Secret.t` holds keys such as `APP_KEY` (minimum 32 decoded bytes, accepted as `base64:...`, 64+ hex characters, or raw bytes). Formatting it with `Camavel.Secret.pp` or `to_redacted_string` prints `<REDACTED>`. Reading raw bytes requires an explicit `Camavel.Secret.expose_for_crypto` call, which is easy to grep in security audits.
- `Camavel_db.Database_url.t` parses `postgresql://` and `sqlite3://` URIs while redacting embedded usernames and passwords in `pp` and `to_redacted_string`. Passing credentials to Caqti requires `expose_uri_for_driver`.

Because `Camavel.Secret.t` is abstract, passing `Camavel_shared.Contract.string` where a `Camavel.Secret.t Camavel_shared.Contract.t` is expected fails at compile time.

## Production honesty guards

When `APP_ENV=production`:

- `DATABASE_URL` must point to PostgreSQL unless you explicitly acknowledge single-node SQLite limitations by setting `CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION=true`. CI verifies PostgreSQL 16 and 19.
- `APP_SECURE_COOKIES` defaults to `true` and cannot be disabled unless `APP_URL` uses `http://localhost` or `http://127.0.0.1`.

See [Environment variables](/v0.4/reference/configuration) for the full table of keys and defaults.

## Explicit runtime environment (`Camavel.Env.t`)

Application handlers receive an explicit `Camavel.Env.t` value carrying Eio capabilities (`clock`, `fs`, `net`, `executor_pool`), the database pool (`db`), session storage, and pluggable closure records (`mail`, `storage`, `cache`). Because `Env.t` is a plain OCaml record rather than a global singleton, unit tests construct deterministic environments via `Camavel_test.Env_mock` without mutating process state.

## LIFO resource management (`Camavel.Application`)

`Camavel.Application.with_resource` registers resources inside a managed startup/teardown builder. When the application shuts down (or if a later resource raises during startup), already-initialized resources run their teardown callbacks in strict Last-In, First-Out (LIFO) order:

```ocaml check
let build_managed_app ~sw () =
  let events = ref [] in
  let app =
    Camavel.Application.empty ~app_name:"acme"
    |> Camavel.Application.with_resource ~label:"cache"
         ~acquire:(fun ~sw:_ ->
           events := "acquire:cache" :: !events;
           "cache-handle")
         ~release:(fun _ -> events := "release:cache" :: !events)
    |> Camavel.Application.with_resource ~label:"worker"
         ~acquire:(fun ~sw:_ ->
           events := "acquire:worker" :: !events;
           "worker-handle")
         ~release:(fun _ -> events := "release:worker" :: !events)
  in
  Camavel.Application.with_managed_resources ~sw app (fun () ->
      events := "serve" :: !events);
  List.rev !events
```

## Request deadlines, body caps, observability, and graceful `SIGTERM` drain

- **Request deadlines (`REQUEST_DEADLINE_SECONDS`, default `30.0`):** `Camavel_http.Deadline` bounds per-request execution using Eio timeouts.
- **Header and idle timeouts (`HEADER_READ_TIMEOUT_SECONDS`, `IDLE_KEEPALIVE_TIMEOUT_SECONDS`):** Protect against slowloris and stuck keep-alive sockets. The idle timeout also closes a connection when the client does not accept any response data for that long. A slow client that keeps reading is not affected.
- **Streaming body cap (`MAX_BODY_BYTES`, default `1048576`):** `Camavel_http.Request.read_body ~max_bytes` enforces byte ceilings while streaming and returns `413 Content Too Large` early.
- **Structured observability and correlation IDs (`Camavel.Telemetry`, `Camavel_db.Trace_context`):** `Telemetry.http_middleware` validates incoming `X-Request-Id` (`1..128` safe ASCII bytes) and W3C v`00` `traceparent` headers (minting a CSPRNG 128-bit lowercase hex ID when absent or malformed), binds `Trace_context.t` in `Eio.Fiber.key`, echoes `X-Request-Id` on every response, and propagates `"_camavel_meta"` through `Camavel_db.Jobs.enqueue` so background workers restore the originating `correlationId` and `traceId` while stripping `"_camavel_meta"` before upcasters and domain decoding. `Telemetry.Log` emits recursively redacted single-line NDJSON records, `Telemetry.Hooks` dispatches lock-free W3C spans (`on_http_request`, `on_db_query`, `on_job_lifecycle`), and `Telemetry.Metrics` exports Prometheus `0.0.4` text or `schemaVersion: 1` JSON (protected by constant-time `Secret.equal` bearer auth on `GET /metrics` when `METRICS_BEARER_TOKEN` is configured).
- **Liveness, readiness, and two-phase `SIGTERM` drain (`Camavel.Health`, `Camavel.Shutdown`):** `Health.middleware` short-circuits `GET`/`HEAD /healthz` and `GET`/`HEAD /readyz` ahead of session middleware so probes do not write `sessions` rows or emit `Set-Cookie`. `GET /healthz` returns fast `200 OK` process liveness without touching the database, while `GET /readyz` checks `Shutdown.is_draining` and runs bounded `Camavel_db.Pool.ping` (`SELECT 1`, bounded by `READYZ_TIMEOUT_SECONDS`). Upon `SIGTERM`, `Shutdown.is_draining` flips immediately so `/readyz` returns `503 {"status":"draining"}` with `Connection: close` during `SHUTDOWN_READINESS_GRACE_SECONDS` before `Camavel_http.Server.serve` halts accepts, drains in-flight requests within `SHUTDOWN_DRAIN_SECONDS`, and drains `Camavel_db.Pool`.

```ocaml check
let configure_telemetry_and_probes (env : Camavel.Env.t)
    (inner : Camavel_http.Middleware.handler) =
  let health_cfg =
    Camavel.Health.default_config ~service_name:env.config.app_name
      ~readyz_timeout_s:env.config.readyz_timeout_s
      ?metrics_bearer_token:env.config.metrics_bearer_token ()
  in
  let with_probes =
    Camavel.Health.middleware ~pool:env.db ?shutdown:env.shutdown
      ~telemetry:env.telemetry ~config:health_cfg inner
  in
  Camavel.Telemetry.http_middleware env.telemetry with_probes
```
