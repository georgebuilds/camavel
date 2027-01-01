---
title: Environment variables
description: "Complete reference of Camavel core and starter environment variables, defaults, validation rules, Config.fingerprint behavior, redaction, and production fail-closed guards."
---

# Environment variables

`Camavel.Config.load` reads optional `.env` values, overlays process environment variables (giving process variables strict precedence, including explicit empty strings), and validates every key in one applicative pass. Any invalid or missing key reports all issues together and exits with code `3`.

`Camavel.Config.fingerprint` computes a deterministic 64-hex SHA-256 digest over canonical non-secret configuration JSON (`schemaVersion: 1`) while excluding raw `APP_KEY`, `METRICS_BEARER_TOKEN`, and `DATABASE_URL` credentials. `Camavel.Config.pp` prints `<REDACTED>` for sensitive values.

## Core framework variables (`Camavel.Config`)

| Variable | Required | Default | Validation, redaction, and runtime notes |
| --- | --- | --- | --- |
| `APP_ENV` | No | `development` | `development` (`dev`, `local`), `test` (`testing`), or `production` (`prod`). `production` disables `/_dev/mail` (`404`), enables generic `Error_boundary` `500` responses, sets `APP_SECURE_COOKIES=true`, and blocks SQLite unless `CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION=true`. In `Config.fingerprint`. |
| `APP_NAME` | No | `Camavel` | Non-empty trimmed string. In `Config.fingerprint`. |
| `APP_URL` | No | `http://<HOST>:<PORT>` | Valid `http://` or `https://` URL without embedded userinfo credentials. Anchors password-reset links via `Mail_layout.join_base_url` so untrusted `Host` headers are ignored. In `Config.fingerprint`. |
| `APP_KEY` | Yes | None | At least 32 decoded bytes (`base64:...`, 64+ hex chars, or raw bytes). Wrapped in `Camavel.Secret.t` (`<REDACTED>`); excluded from `Config.fingerprint`. Derives HKDF subkeys for AEAD cookies, CSRF, and `auth_rate_buckets` HMAC keys. |
| `HOST` | No | `127.0.0.1` | Validated IPv4/IPv6 bind host or `localhost` (invalid bind hosts fail closed at startup with `invalid_bind_host`). Falls back to `APP_HOST` when `HOST` is unset. In `Config.fingerprint`. |
| `PORT` | No | `8000` | Integer between `1` and `65535`. Falls back to `APP_PORT` when `PORT` is unset. In `Config.fingerprint`. |
| `DB_CONNECTION` | No | Inferred from `DATABASE_URL` | `sqlite` or `postgres`. Must match `DATABASE_URL` dialect when both are set. |
| `DATABASE_URL` | In production / when `DB_CONNECTION=postgres` | `sqlite3://storage/camavel_dev.sqlite3` (`development`) or `sqlite3::memory:` (`test`) | `postgresql://...` or `sqlite3://...`. Wrapped in redacted `Camavel_db.Database_url.t` (password `<REDACTED>`, excluded from `Config.fingerprint`). |
| `CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION` | No | `false` | Boolean (`true`, `false`, `1`, `0`). Production rejects SQLite unless explicitly set to `true`. In `Config.fingerprint`. |
| `DB_POOL_MAX_SIZE` | No | `10` (PostgreSQL) / `4` (SQLite) | Integer between `1` and `256`. In `Config.fingerprint`. |
| `APP_SECURE_COOKIES` | No | `true` in `production`, `false` otherwise | Production rejects `false` unless `APP_URL` is `http://localhost` or `http://127.0.0.1`. Falls back to `SECURE_COOKIES` when `APP_SECURE_COOKIES` is unset. In `Config.fingerprint`. |
| `SESSION_DRIVER` | No | `database` | `database`, `cookie`, or `memory` (`Session_store.driver_kind_of_string`). Defaults to `database` for immediate logout and password-reset revocation. In `Config.fingerprint`. |
| `SESSION_COOKIE_NAME` | No | `camavel_session` | Valid RFC 6265 cookie token. In `Config.fingerprint`. |
| `SESSION_IDLE_TTL_SECONDS` | No | `7200` (2h; falls back to `SESSION_TTL_SECONDS`) | Positive integer (seconds) for sliding idle expiration. In `Config.fingerprint`. |
| `SESSION_ABSOLUTE_TTL_SECONDS` | No | `86400` (24h) | Positive integer (seconds) for non-sliding absolute session expiration from `created_at`. In `Config.fingerprint`. |
| `SESSION_REMEMBER_TTL_SECONDS` | No | `2592000` (30d) | Positive integer (seconds) for remembered session lifetime (`remember_me`, matching `Session_store.default_ttl_policy` 30-day idle and absolute lifetimes). In `Config.fingerprint`. |
| `SESSION_TTL_SECONDS` | No | `7200` | Legacy alias used when `SESSION_IDLE_TTL_SECONDS` is unset. |
| `ALLOWED_ORIGINS` | No | Derived from `APP_URL` (+ local dev origins) | Comma-separated `scheme://host[:port]` origins without path, query, or fragment. Checked by `Camavel_http.Csrf`. In `Config.fingerprint`. |
| `ASSET_VERSION` | No | `dev` | Non-empty asset version fallback when a Vite manifest is absent. In `Config.fingerprint`. |
| `CAMAVEL_VITE_ORIGIN` | No | Unset (`None`) | Origin (`http://127.0.0.1:18350`) injected by `camavel dev` for Vite 8 HMR. In `Config.fingerprint`. |
| `PUBLIC_DIR` | No | `public` | Non-empty static assets directory. In `Config.fingerprint`. |
| `STORAGE_LOCAL_ROOT` | No | `storage/app` | Non-empty local storage root confining `Camavel.Storage.Local` and `.tmp/` upload staging. In `Config.fingerprint`. |
| `MAIL_CAPTURE_DIR` | No | `storage/mail-capture` | Non-empty local development mail capture directory read by `/_dev/mail` in non-production modes. In `Config.fingerprint`. |
| `MAIL_FROM_ADDRESS` | No | `noreply@camavel.local` | Validated RFC 5322 sender address (rejects CR/LF and control bytes at boot). In `Config.fingerprint`. |
| `MAIL_FROM_NAME` | No | `APP_NAME` | Trimmed sender display name (`<= 255` bytes, rejects CR/LF and control bytes at boot). In `Config.fingerprint`. |
| `REQUEST_DEADLINE_SECONDS` | No | `30.0` | Positive finite float (per-request timeout returning `408`). In `Config.fingerprint`. |
| `HEADER_READ_TIMEOUT_SECONDS` | No | `5.0` | Positive finite float (slowloris protection). In `Config.fingerprint`. |
| `IDLE_KEEPALIVE_TIMEOUT_SECONDS` | No | `30.0` | Positive finite float. Closes idle keep-alive connections and connections whose client stops accepting response data. In `Config.fingerprint`. |
| `MAX_BODY_BYTES` | No | `1048576` (1 MiB) | Positive integer (default streaming body cap returning `413`; routes such as attachment uploads configure explicit per-route limits via `Router` and `Multipart.limits`). In `Config.fingerprint`. |
| `SHUTDOWN_DRAIN_SECONDS` | No | `5.0` | Positive finite float (`SIGTERM` graceful drain window). In `Config.fingerprint`. |
| `EXECUTOR_POOL_DOMAINS` | No | `max 1 (min 4 (cores - 1))` | Integer between `1` and `64` worker domains for CPU-bound Argon2id hashing. In `Config.fingerprint`. |
| `TRUSTED_PROXIES` | No | `""` (`Trusted_proxy.none`) | Comma-separated IPv4/IPv6 CIDRs, bare IPs, or `"unix"` parsed by `Camavel_http.Trusted_proxy`. Normalized sorted CIDRs are included in `Config.fingerprint`. |
| `HSTS_MAX_AGE_SECONDS` | No | `31536000` in `production`, `0` otherwise | Non-negative integer. Emits `Strict-Transport-Security` when `> 0` and `Trusted_proxy.is_https` holds. In `Config.fingerprint`. |
| `CONTENT_SECURITY_POLICY` | No | Strict `'self'` production policy | Optional non-empty single-line CSP override (CR/LF rejected at boot). In `Config.fingerprint`. |
| `CACHE_DRIVER` | No | `database` in `development`/`production`, `memory` in `test` | `database` (`Camavel.Cache.Sql` over `cache_entries`, `Shared_multi_instance`) or `memory` (`Camavel.Cache.Memory`, `Process_local`). In `Config.fingerprint`. |
| `CACHE_KEY_PREFIX` | No | Slugified `APP_NAME` (e.g. `camavel`) | 1..64 bytes free of control characters; prepended as `<prefix>:<key>` by `Camavel.Cache`. In `Config.fingerprint`. |
| `CACHE_L1_MAX_ENTRIES` | No | `4096` | Integer between `16` and `1048576` bounding the process-local `env.local_cache` LRU capacity. In `Config.fingerprint`. |
| `RATE_LIMIT_DRIVER` | No | `database` in `development`/`production`, `memory` in `test` | `database` (`Camavel_http.Rate_limit.Store.sql` over `rate_limit_windows`) or `memory`. Production rejects `memory` unless `ALLOW_MEMORY_RATE_LIMIT_IN_PRODUCTION=true`. In `Config.fingerprint`. |
| `ALLOW_MEMORY_RATE_LIMIT_IN_PRODUCTION` | No | `false` | Boolean (`true`, `false`, `1`, `0`) explicitly acknowledging single-node in-memory rate limits in production. In `Config.fingerprint`. |
| `SCHEDULE_TIMEZONE` | No | `UTC` | Validated at boot via `Camavel.Schedule.Timezone.of_string` (`UTC`, `Z`, fixed ISO offsets such as `+02:00` / `-06:00`, or IANA TZif identifiers such as `America/Chicago` or `Europe/London`). Future daylight-saving transitions use TZif month-week-weekday rules. Unsupported footer rules fail validation. In `Config.fingerprint`. |
| `LOG_LEVEL` | No | `info` (`warning` in `test`) | `debug`, `info`, `warning` (`warn`), or `error` (`err`). Configures `Camavel.Telemetry.Log` threshold at startup. In `Config.fingerprint`. |
| `LOG_FORMAT` | No | `json` | `json` (single-line NDJSON) or `pretty`. All fields and messages are scrubbed through `Camavel.Telemetry.Redactor`. In `Config.fingerprint`. |
| `READYZ_TIMEOUT_SECONDS` | No | `1.0` | Positive finite float bounding `Camavel_db.Pool.ping` (`SELECT 1`) during `GET /readyz` and queue-lag inspection on `GET /metrics`. In `Config.fingerprint`. |
| `SHUTDOWN_READINESS_GRACE_SECONDS` | No | `2.0` in `production`, `0.0` in `development`/`test` or when `CAMAVEL_LISTEN_FD` is set | Non-negative finite float keeping socket accept open after `SIGTERM` while `GET /readyz` returns `503 {"status":"draining","draining":true}` and `Connection: close`. Falls back to `CAMAVEL_READINESS_DRAIN_SECONDS` when unset. In `Config.fingerprint`. |
| `METRICS_BEARER_TOKEN` | No | Unset (`None`, `GET /metrics` returns `404`) | Optional non-empty bearer credential wrapped in `Camavel.Secret.t` (`<REDACTED>`) and verified in constant time via `Secret.equal`; excluded from `Config.fingerprint`. |

## Starter application variables (`starter/app/config.ml`)

These variables exist only in the default reference publishing scaffold. `camavel new --minimal` omits them and uses `Camavel.Config.t` directly.

| Variable | Default | Description |
| --- | --- | --- |
| `DEFAULT_TEAM_SLUG` | `acme` | Default team scope used by the default scaffold's publishing routes and seeders. |
| `POSTS_PER_PAGE` | `20` | Default pagination size (`1..100`) for the default scaffold's `/posts`. |

## Container, preflight, and supervisor variables

- `CAMAVEL_APP_BIN`: Explicit path to the compiled application binary (for example `/usr/local/bin/camavel-web`) used by `camavel` when running outside a Dune checkout. Falls back to `./bin/main.exe` and `/usr/local/bin/camavel-web`.
- `CAMAVEL_READINESS_DRAIN_SECONDS`: Alias for `SHUTDOWN_READINESS_GRACE_SECONDS` used in production container environments (`1.5` in `compose.prod.yaml`).
- `CAMAVEL_ALLOW_LOCAL_HTTPS`: Set to `true` only during local Caddy TLS staging so `camavel config:check --env production` permits `https://localhost`.
- `CAMAVEL_DIRECT_HTTP_EDGE`: Set to `true` only when serving production HTTP directly without a reverse proxy so `camavel config:check --env production` permits an empty `TRUSTED_PROXIES`.
- `CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION`: Set to `true` only in isolated staging. The web server, worker, and scheduler then start in production without a mail transport and write mail to `MAIL_CAPTURE_DIR` instead of delivering it. `camavel config:check --env production` reports a warning. See [Send mail in production](/v0.4/guide/mail-and-capture#send-mail-in-production).
- `CAMAVEL_ENABLE_CHAOS_PROBES`: Strictly opt-in (`false` by default). Enables `/_chaos/*` endpoints and `camavel.chaos_lease_probe` solely for automated chaos drills; `camavel config:check --env production` rejects it unless `--allow-chaos-probes` is passed.
- `CAMAVEL_LISTEN_FD` and `CAMAVEL_READY_FD`: Set internally by `camavel dev` when handing off an inherited listening socket and readiness pipe to bytecode workers.
- `TEST_DATABASE_URL`: Optional PostgreSQL 16 URI used by `Camavel_test.Db_harness` during `dune runtest`.

## Optional production driver variables (`drivers/`)

These variables are decoded only when an application explicitly opts into the isolated driver overlay packages (`camavel_driver_s3`, `camavel_driver_smtp`, `camavel_driver_redis`, `camavel_driver_oauth`, or `camavel_driver_tls`) and are not read by default starter builds (except `TLS_CERT_PATH`, `TLS_KEY_PATH`, and `TLS_SNI_MAP` during `camavel config:check` preflight when set).

### S3 object storage (`Camavel_driver_s3.S3_driver.Config.decode`)

| Variable | Required | Default | Notes |
| --- | --- | --- | --- |
| `S3_BUCKET` | Yes | None | 3..63 lowercase DNS bucket name. |
| `S3_REGION` | No | `us-east-1` | AWS region token or `"auto"` for Cloudflare R2. |
| `AWS_ACCESS_KEY_ID` | Yes | None | Access key ID (free of whitespace and control bytes). |
| `AWS_SECRET_ACCESS_KEY` | Yes | None | Wrapped in `Camavel.Secret.t` (`<REDACTED>`). |
| `AWS_SESSION_TOKEN` | No | Unset | Optional temporary STS token wrapped in `Camavel.Secret.t`. |
| `S3_ENDPOINT` | No | `https://s3.<S3_REGION>.amazonaws.com` | Custom `http://` or `https://` endpoint for Cloudflare R2 or MinIO. |
| `S3_ADDRESSING_STYLE` | No | `virtual_hosted` | `virtual_hosted` or `path_style`. |
| `S3_KEY_PREFIX` | No | Unset | Validated prefix prepended to all object keys. |
| `S3_MAX_PUT_BYTES` | No | `104857600` (100 MiB) | Positive 64-bit byte ceiling for `put_stream` when `?max_bytes` is omitted. |
| `S3_REQUEST_TIMEOUT_S` | No | `30.0` | Positive finite per-operation Eio timeout in seconds. |

### SMTP mail (`Camavel_driver_smtp.Smtp_driver.Config.decode`)

| Variable | Required | Default | Notes |
| --- | --- | --- | --- |
| `SMTP_HOST` | Yes | None | Relay hostname or IP address. |
| `SMTP_TLS_MODE` | No | `starttls` | `starttls` (port 587), `implicit_tls` (port 465), or `cleartext_local` (port 25). |
| `SMTP_PORT` | No | `587` / `465` / `25` | Integer between `1` and `65535`; defaults follow `SMTP_TLS_MODE`. |
| `SMTP_EHLO_DOMAIN` | No | `localhost` | Domain argument sent with `EHLO`. |
| `SMTP_USERNAME` / `SMTP_PASSWORD` | Paired | Unset | Optional `AUTH PLAIN` credentials (`SMTP_PASSWORD` wrapped in `Camavel.Secret.t`). |
| `SMTP_ALLOW_INSECURE_CLEARTEXT_AUTH` | No | `false` | Boolean override required to allow cleartext `AUTH PLAIN` on non-loopback hosts. |
| `SMTP_COMMAND_TIMEOUT_S` | No | `15.0` | Positive finite per-session timeout in seconds. |

### HTTPS transactional mail (`Camavel_driver_smtp.Http_mail_driver.Config.decode`)

| Variable | Required | Default | Notes |
| --- | --- | --- | --- |
| `MAIL_HTTP_PROVIDER` | Yes | None | `resend` or `postmark`. |
| `MAIL_HTTP_API_TOKEN` | Yes | None | Provider API token wrapped in `Camavel.Secret.t` (`<REDACTED>`). |
| `MAIL_HTTP_ENDPOINT` | No | Provider default | Defaults to `https://api.resend.com/emails` or `https://api.postmarkapp.com/email`. |
| `MAIL_HTTP_MESSAGE_STREAM` | No | `outbound` | Postmark message stream identifier. |
| `MAIL_HTTP_TIMEOUT_S` | No | `15.0` | Positive finite request timeout in seconds. |

### Social sign-in (`Camavel_driver_oauth.Provider.decode_google`, `decode_github`)

| Variable | Required | Default | Notes |
| --- | --- | --- | --- |
| `OAUTH_GOOGLE_CLIENT_ID` / `OAUTH_GITHUB_CLIENT_ID` | Yes | None | Client ID from the provider. |
| `OAUTH_GOOGLE_CLIENT_SECRET` / `OAUTH_GITHUB_CLIENT_SECRET` | Yes | None | Wrapped in `Camavel.Secret.t`. |
| `OAUTH_GOOGLE_REDIRECT_URI` / `OAUTH_GITHUB_REDIRECT_URI` | Yes | None | `https://` callback URL. |
| `OAUTH_GOOGLE_TRUSTED_AUDIENCES` | No | Unset | From 0.4.0. Comma-separated audiences that an ID token may name next to your client ID. A blank value, an empty entry, or a repeated entry is an error. See [Trust another audience](/v0.4/guide/oauth-social-login#trust-another-audience). |

`OAUTH_GITHUB_TRUSTED_AUDIENCES` is an error, because GitHub sign-in does not use ID tokens.

### Pure-OCaml in-app TLS (`Camavel_driver_tls.Tls_config.of_env`)

| Variable | Required | Default | Notes |
| --- | --- | --- | --- |
| `TLS_CERT_PATH` | Paired with `TLS_KEY_PATH` | Unset | PEM certificate chain path (leaf first). When both `TLS_CERT_PATH` and `TLS_KEY_PATH` are unset, in-app TLS is disabled; setting only one fails closed with `tls_config_incomplete`. |
| `TLS_KEY_PATH` | Paired with `TLS_CERT_PATH` | Unset | PEM private key path (RSA, ECDSA, or Ed25519). Checked for public-key parity with the leaf certificate by both `Tls_config.load_bundle` and `camavel config:check`. |
| `TLS_SNI_MAP` | No | Unset | Optional comma-separated `host=cert_path:key_path` overrides for SNI multi-certificate routing. |
| `TLS_HANDSHAKE_TIMEOUT_SECONDS` | No | `10.0` | Positive finite per-connection TLS handshake timeout in seconds to prevent slowloris exhaustion. |

## Optional Camavel Facture billing variables (`camavel_facture`)

These variables are read only by applications that opt into `camavel_facture` (`Camavel_facture.Config_check`) or run the standalone `camavel-facture` operator CLI.

| Variable | Required | Default | Notes |
| --- | --- | --- | --- |
| `STRIPE_SECRET_KEY` | When billing enabled | None | Stripe secret or restricted key (`sk_live_*` / `rk_live_*` in production; `sk_test_*` / `rk_test_*` in non-production). Wrapped in `Camavel.Secret.t` (`<REDACTED>`). |
| `STRIPE_WEBHOOK_SECRET` | When billing enabled | None | Stripe webhook endpoint signing secret (`whsec_*`). Wrapped in `Camavel.Secret.t` (`<REDACTED>`). |
| `STRIPE_API_VERSION` | No | `2026-09-30.endive` | Pinned Stripe API version sent via `Stripe-Version`. Overriding emits a preflight warning. |
| `STRIPE_API_BASE` | No | `https://api.stripe.com` | Stripe API origin (`https://` required in `Production`, no userinfo or control characters). |
| `STRIPE_WEBHOOK_TOLERANCE_S` | No | `300` | Allowed `Stripe-Signature` timestamp skew in seconds (`1..3600`). |
| `STRIPE_WEBHOOK_MAX_BODY_BYTES` | No | `262144` | Maximum raw webhook payload size in bytes (`1024..1048576`). |
| `STRIPE_DISABLE_WEBHOOK_SIGNATURE_VERIFICATION` | No | `false` | Strictly forbidden in `Production`; emits a warning in non-production. |
| `FACTURE_EXECUTION_MODE` | No | `jobs` | `jobs` (durable `Camavel_db.Jobs` queue, required in `Production`) or `inline` (non-production only). |
| `FACTURE_WEBHOOK_QUEUE` | No | `billing` | `Camavel_db.Jobs` queue name used for webhook reconciliation. |
| `FACTURE_WEBHOOK_RETENTION_DAYS` | No | `90` | Retention window in days for terminal (`processed` / `ignored`) `billing_webhook_events` rows pruned by `Camavel_facture.Prune`. |
| `FACTURE_CHECKOUT_RETENTION_DAYS` | No | `30` | Retention window in days for unpaid expired `billing_checkout_sessions` reservations pruned by `Camavel_facture.Prune`. |
| `CAMAVEL_ALLOW_STRIPE_TEST_KEYS_IN_PRODUCTION` | No | `false` | Set to `true` strictly in staging environments running `APP_ENV=production` with Stripe test keys (emits a preflight warning). |
