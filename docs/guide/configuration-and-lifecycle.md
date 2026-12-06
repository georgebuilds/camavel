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

- `DATABASE_URL` must point to PostgreSQL 16 unless you explicitly acknowledge single-node SQLite limitations by setting `CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION=true`.
- `APP_SECURE_COOKIES` defaults to `true` and cannot be disabled unless `APP_URL` uses `http://localhost` or `http://127.0.0.1`.

See [Environment variables](/reference/configuration) for the full table of keys and defaults.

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

## Request deadlines, body caps, and graceful `SIGTERM` drain

- **Request deadlines (`REQUEST_DEADLINE_SECONDS`, default `30.0`):** `Camavel_http.Deadline` bounds per-request execution using Eio timeouts.
- **Header and idle timeouts (`HEADER_READ_TIMEOUT_SECONDS`, `IDLE_KEEPALIVE_TIMEOUT_SECONDS`):** Protect against slowloris and stuck keep-alive sockets.
- **Streaming body cap (`MAX_BODY_BYTES`, default `1048576`):** `Camavel_http.Request.read_body ~max_bytes` enforces byte ceilings while streaming and returns `413 Content Too Large` early.
- **Graceful shutdown (`Camavel.Shutdown`, `SHUTDOWN_DRAIN_SECONDS`, default `5.0`):** Pairs a signal handler with a macOS-safe self-pipe wakeup loop so `SIGTERM` stops accepting new connections, marks responses with `Connection: close`, drains in-flight requests, and drains `Camavel_db.Pool` before exit.
