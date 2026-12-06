---
title: Environment variables
description: "Complete reference of Camavel core and starter environment variables, defaults, validation rules, and production fail-closed guards."
---

# Environment variables

`Camavel.Config.load` reads optional `.env` values, overlays process environment variables (giving process variables strict precedence, including explicit empty strings), and validates every key in one applicative pass. Any invalid or missing key reports all issues together and exits with code `3`.

## Core framework variables (`Camavel.Config`)

| Variable | Required | Default | Validation and notes |
| --- | --- | --- | --- |
| `APP_ENV` | No | `development` | `development` (`dev`, `local`), `test` (`testing`), or `production` (`prod`). |
| `APP_NAME` | No | `Camavel` | Non-empty trimmed string. |
| `APP_URL` | No | `http://<HOST>:<PORT>` | Valid `http://` or `https://` URL without embedded userinfo credentials. |
| `APP_KEY` | Yes | None | At least 32 decoded bytes (`base64:...`, 64+ hex chars, or raw bytes). Wrapped in `Camavel.Secret.t` (`<REDACTED>`). |
| `HOST` | No | `127.0.0.1` | Non-empty bind host. |
| `PORT` | No | `8000` | Integer between `1` and `65535`. |
| `DB_CONNECTION` | No | Inferred from `DATABASE_URL` | `sqlite` or `postgres`. Must match `DATABASE_URL` dialect when both are set. |
| `DATABASE_URL` | In production / when `DB_CONNECTION=postgres` | `sqlite3://storage/camavel_dev.sqlite3` (`development`) or `sqlite3::memory:` (`test`) | `postgresql://...` or `sqlite3://...`. Wrapped in redacted `Camavel_db.Database_url.t`. |
| `CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION` | No | `false` | Boolean (`true`, `false`, `1`, `0`). Production rejects SQLite unless explicitly set to `true`. |
| `DB_POOL_MAX_SIZE` | No | `10` (PostgreSQL) / `4` (SQLite) | Integer between `1` and `256`. |
| `APP_SECURE_COOKIES` | No | `true` in `production`, `false` otherwise | Production rejects `false` unless `APP_URL` is `http://localhost` or `http://127.0.0.1`. |
| `SESSION_DRIVER` | No | `database` | `database`, `cookie`, or `memory`. Defaults to `database` for server-side revocation on sign-out and password reset. |
| `SESSION_COOKIE_NAME` | No | `camavel_session` | Valid RFC 6265 cookie token. |
| `SESSION_IDLE_TTL_SECONDS` | No | `7200` (falls back to `SESSION_TTL_SECONDS`) | Positive integer (seconds) for sliding idle expiration. |
| `SESSION_ABSOLUTE_TTL_SECONDS` | No | `86400` | Positive integer (seconds) for non-sliding absolute session expiration. |
| `SESSION_REMEMBER_TTL_SECONDS` | No | `2592000` | Positive integer (seconds) for remembered session lifetime. |
| `SESSION_TTL_SECONDS` | No | `7200` | Legacy alias used when `SESSION_IDLE_TTL_SECONDS` is unset. |
| `ALLOWED_ORIGINS` | No | Derived from `APP_URL` (+ local dev origins) | Comma-separated `scheme://host[:port]` origins without path, query, or fragment. |
| `ASSET_VERSION` | No | `dev` | Non-empty asset version fallback when a Vite manifest is absent. |
| `CAMAVEL_VITE_ORIGIN` | No | Unset (`None`) | Origin (`http://127.0.0.1:18350`) injected by `camavel dev` for Vite 6 HMR. |
| `PUBLIC_DIR` | No | `public` | Non-empty static assets directory. |
| `STORAGE_LOCAL_ROOT` | No | `storage/app` | Non-empty local storage root. |
| `MAIL_CAPTURE_DIR` | No | `storage/mail-capture` | Non-empty local development mail capture directory. |
| `MAIL_FROM_ADDRESS` | No | `noreply@camavel.local` | Validated RFC 5322 sender address (rejects control bytes and newlines). Included in `Config.fingerprint`. |
| `MAIL_FROM_NAME` | No | `APP_NAME` | Trimmed sender display name (`<= 255` bytes, rejects control bytes and newlines). Included in `Config.fingerprint`. |
| `REQUEST_DEADLINE_SECONDS` | No | `30.0` | Positive finite float (per-request timeout). |
| `HEADER_READ_TIMEOUT_SECONDS` | No | `5.0` | Positive finite float (slowloris protection). |
| `IDLE_KEEPALIVE_TIMEOUT_SECONDS` | No | `30.0` | Positive finite float (keep-alive idle timeout). |
| `MAX_BODY_BYTES` | No | `1048576` (1 MiB) | Positive integer (streaming body cap returning `413`). |
| `SHUTDOWN_DRAIN_SECONDS` | No | `5.0` | Positive finite float (`SIGTERM` graceful drain window). |
| `EXECUTOR_POOL_DOMAINS` | No | `max 1 (min 4 (cores - 1))` | Integer between `1` and `64` worker domains for CPU-bound work. |
| `TRUSTED_PROXIES` | No | `""` (`Trusted_proxy.none`) | Comma-separated IPv4/IPv6 CIDRs, bare IPs, or `"unix"`. Invalid tokens accumulate in `Boot_error.t`; normalized sorted CIDRs are included in `Config.fingerprint`. |
| `HSTS_MAX_AGE_SECONDS` | No | `31536000` in `production`, `0` otherwise | Non-negative integer. Emits `Strict-Transport-Security` when `> 0` and the effective request scheme is HTTPS. |
| `CONTENT_SECURITY_POLICY` | No | Strict `'self'` production policy | Optional non-empty single-line CSP override (CR/LF characters rejected at boot). |

## Starter application variables (`starter/app/config.ml`)

| Variable | Default | Description |
| --- | --- | --- |
| `DEFAULT_TEAM_SLUG` | `acme` | Default team scope used by starter publishing routes and seeders. |
| `POSTS_PER_PAGE` | `20` | Default pagination size for `/posts`. |

## Supervisor and test variables

- `CAMAVEL_LISTEN_FD` and `CAMAVEL_READY_FD`: Set internally by `camavel dev` when handing off an inherited listening socket and readiness pipe to bytecode workers.
- `TEST_DATABASE_URL`: Optional PostgreSQL 16 URI used by `Camavel_test.Db_harness` during `dune runtest`.
