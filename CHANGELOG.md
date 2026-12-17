# Changelog

All notable changes to Camavel are documented in this file.

Camavel follows pre-1.0 Semantic Versioning across all seventeen opam packages, with public `.mli` interfaces tracked in `docs/reference/opam-manifest.json`.

## [Unreleased]

### Fixed

- Raised the `multipart_form` and `multipart_form-eio` lower bounds in `dune-project` and `camavel_http.opam` from `>= 0.7.0` to `>= 0.8.0` to match the API Camavel compiles against.
- `Camavel_db.Pool.with_pool` now rejects SQLite pools when the linked SQLite library is older than `3.35.0` with `Camavel_db.Error.Sqlite_version_too_old` instead of failing later at runtime with a `RETURNING` syntax error. SQLite integration tests skip cleanly with a clear diagnostic on older libraries while PostgreSQL tests continue to run.
- `Camavel_facture.Stripe.Reconcile` now fires `on_invoice_paid` (and `on_payment_recovered` when applicable) on whichever invoice webhook first observes the transition into `paid`. Previously a delayed `invoice.finalized`, `invoice.payment_failed`, or similar event reconciled after the payment settled stored the authoritative `paid` status silently, so the later `invoice.paid` delivery saw no transition and the receipt hook never fired.
- `Camavel_facture.Stripe.Reconcile` no longer fires `on_checkout_payment_succeeded` or `on_unreserved_checkout_completed` for a Checkout Session whose billing customer was anonymized by `Privacy.unlink_billable`. The paid checkout row is still marked complete so non-PII payment history is preserved for accounting; guest checkouts without a customer are unaffected.

### Changed

- `camavel_facture` adds a model-based `qcheck-stm` state-machine suite (`with-test` only) covering customers and GDPR unlinking, checkout reservations, subscription monotonic guards, dunning hooks, webhook idempotency, and retention pruning on SQLite and PostgreSQL 16. Set `FACTURE_STM_SEED` and `FACTURE_STM_COUNT` to reproduce or extend a run.

### Added

- `Camavel_db.Pool.sqlite_minimum_version`, `Camavel_db.Pool.sqlite_version`, `Camavel_db.Pool.sqlite_version_supported`, `Camavel_db.Error.Sqlite_version_too_old`, and `Camavel_test.Db_harness.{sqlite_version,sqlite_supports_returning,skip_unless_sqlite_returning}` expose and test the SQLite `3.35.0` `RETURNING` floor.

## [0.2.0] - 2026-12-11

### Upgrade

- Update application dependency bounds to `>= 0.2.0` and `< 0.3.0`. This minor release adds packages and public interfaces. Recompile code that pattern matches on job retry results to handle the new `Lease_lost` case.

### Changed

- Expanded the zero-Docker, PostgreSQL integration, CLI scaffold, and documentation coverage runs so Codecov measures the database, migration, workflow, HTTP, storage, mail, realtime, and CLI suites together, and added focused tests for previously weak modules.
- `camavel dev` now strips a worker response `Content-Length` header after de-chunking, matching RFC 9112 framing rules instead of forwarding a conflicting length to the browser.
- `Camavel_db.Jobs.fail_or_retry` now fences retries and dead-letters on `leased_by` so a stale worker cannot mutate a job reassigned to another worker, and returns a new `Lease_lost` result when the record is no longer leased by that worker.
- `Camavel.Mail.Outbox` claim markers now carry a timestamp and claims at or past a configurable timeout are reclaimed, with `job_spec` and `register` accepting `?claim_stale_after_s` and a 900 second default. Delivery is at-least-once across the reclaim window, so a crash after the provider accepts a message and before `mark_sent` can deliver it twice; `mark_failed` clears the marker for a controlled retry.

### Fixed

- The scheduler handles cron step values larger than the field range without overflowing. Inertia SSR releases interrupted recovery probes so subsequent requests can recover.

- `Camavel_http.Server` now omits response bodies for `HEAD` requests while preserving the matching `Content-Length` header.
- `camavel schedule:run` and `camavel schedule:work` now return a clean `config_error` for an unsupported `--database-url` scheme instead of raising an uncaught `Invalid_argument`.
- The Redis driver releases connections and pool slots when a command fiber is cancelled, and the starter post indexes apply `Post_policy.view` before listing posts so drafts stay author-only.
- `Camavel.Config` and `Camavel_http.Csrf` preserve brackets for IPv6 origins in `APP_URL`, `ALLOWED_ORIGINS`, and browser `Origin` headers, and `Camavel_http.Realtime.Hub.publish_raw` rejects event names the SSE encoder cannot represent.

### Added

- Inertia v3 deferred, merged, and scroll props, Precognition, history encryption, opt-in Node SSR, per-request head nodes and document attributes, and a TypeScript React starter via `camavel new --react`.
- Durable step workflows, realtime channels, an outbound HTTP/1.1 client, confined static file serving, and optional Redis/Valkey, OAuth/OIDC, and pure-OCaml TLS drivers.
- `camavel_socialite` for OAuth 2.0 with S256 PKCE, `Camavel.Crypto.Field_aead` for encrypted fields, `Camavel.Auth.Totp`, and a legacy password verifier upgrade hook.
- Sanctum operators can list and show tokens, revoke all tokens for a user, and prune retained tokens. Password resets revoke the starter's personal access tokens.

- `Camavel_sanctum.Middleware.authenticate_with_failure_limit` uses `Rate.failure_rule` to check a per-client bearer failure budget before token lookup on the starter's token-enabled routes. The budget allows 20 failures per five minutes and returns `429` with `Retry-After` once exhausted.
- The optional `camavel_sanctum` package installs `camavel-sanctum` with `token:create` and `token:revoke` for personal access token operators.

- `Camavel_sanctum.Credential`, `Middleware.authenticate`, `Middleware.requires`, `Middleware.token_scope`, `Camavel_sanctum.requires`, `Camavel_sanctum.token_scope`, and `Camavel_sanctum.Rate.key_by` authenticate a strict bearer token through the router's `load_principal` seam, attach the owner principal, enforce exact ability requirements, and key `/api` rate limits by public lookup id. `camavel_sanctum.testing` issues real token rows for feature suites.
- `Camavel_http.Session_store.Middleware.wrap` accepts `?skip_persist` so a bearer request can leave a presented session cookie untouched: the session is loaded but no store write or `Set-Cookie` header follows.
- `Camavel.Auth.authenticate` extracts the session-free credential check from `Auth.login`, and `Auth.create` accepts an atomic `on_password_reset` hook that runs inside the reset transaction.
- `Camavel.Telemetry.Redactor.add_pattern` and `with_patterns` register regular expressions whose matches are replaced in free text, exception messages, headers, and JSON strings.
- `camavel_sanctum` scaffolding with `Token` generation, checksums, SHA-256 hashing, the redacted `Plain.t` type, strict `Bearer` header parsing, and dual-dialect `Store` queries plus the first `personal_access_tokens` and `personal_access_token_events` migration.
- `Camavel.Mail.Outbox.claim_for_send` and `default_claim_stale_after_s` expose the timestamped outbox claim and its safe default stale timeout for operators and deterministic boundary tests.
- `Camavel_http.Webhook_sig` for Stripe-style `t=<timestamp>,v1=<hex-hmac-sha256>` headers, HMAC-SHA256 verification over the timestamp and raw body with one or more signatures, constant-time `Eqaf.equal` comparison, configurable timestamp tolerance, typed `400`/`401` error variants, and a `sign` helper for fixtures.
- `Camavel_http.Signed_url` for HKDF-HMAC-SHA256 temporary URLs over method, path, sorted query parameters, and expiry, with constant-time `Eqaf.equal` verification for local-disk storage and email links.
- `Camavel.Auth.Email_verification` for signed verification links, persistent resend throttling, idempotent `mark_email_verified_tx` updates on SQLite and PostgreSQL, and immediate session principal refresh.
- `camavel new --minimal` scaffolds framework-only migrations `0001..0005`, authentication pages, a clean localized home page, and no demo blog, post attachments, or team configuration while preserving the default Vue 3, TypeScript React, and Melange starter behavior.
- `Camavel_http.Accept_language.negotiate` parses `Accept-Language` q-values, exact locale matches, same-language regional fallbacks, wildcards, and specific exclusions with deterministic fallback to `en_US`.
- `Camavel_http.Mime_sniff.image_dimensions` reads PNG, JPEG, and WebP dimensions from headers without decoding pixels, and multipart image uploads enforce configurable `max_image_width` and `max_image_height` caps with bounded 64 KiB header buffering.

## [0.1.1] - 2026-12-07

### Fixed

- Raised the `postgresql` lower bound in `camavel_db.opam` and `camavel.opam` from `>= 5.2.0` to `>= 5.4.0` to match the `Postgresql.connection` API used by `camavel_db`.
- Defined `_GNU_SOURCE` in `packages/camavel_db/shim/pg_bytecode_shim_stubs.c` so `RTLD_DEFAULT` resolves cleanly on older glibc distributions such as CentOS 9.
- Made `packages/camavel/test/test_cache_tiers.ml` and `packages/camavel/test/test_schedule_cron.ml` pass in minimal containers without system `tzdata` (`/usr/share/zoneinfo`).

## [0.1.0] - 2026-12-07

### Added

- Bounded lower and upper SemVer constraints across all twelve generated `.opam` manifests (ten default MIT packages plus isolated `camavel_driver_s3` and `camavel_driver_smtp` overlays) with unified `georgebuilds/camavel` metadata and `opam lint --strict --warnings=@1..99` verification.
- `Camavel.Version.release_tag`, `Camavel.Version.vcs_commit_id`, and `Camavel.Version.resolve_watermark` for annotated-tag `dune subst` release watermarks while keeping working-tree defaults at `0.1.0`.
- `scripts/check-opam-matrix.py` verifying `.opam` generation parity, strict `opam lint`, explicit SemVer bounds, three-way `.opam.locked` version parity, acyclic package DAG and zero-PPX server boundaries, `.mli` API surface baseline (`docs/reference/opam-manifest.json`), ephemeral annotated-tag `dune subst`, and read-only `OPAMREADONLY=1` opam solver dry-runs.
- `docs/reference/compatibility.md` and `docs/guide/upgrading.md` synchronized at build time with live toolchain pins and workspace lockfile counts.

### Changed

- `camavel new` (both default Vue 3 + TypeScript and `--melange` React modes) now emits `(generate_opam_files true)`, bounded `(>= 0.1.0) (< 0.2.0)` framework dependencies, and a lint-clean `<app>.opam` manifest.
- `camavel doctor` now enforces Dune `3.25.x` (`>= 3.25.0 < 3.26.0`) alongside OCaml `5.5.x`, `ocamlformat 0.30.0`, Node `>= 22.0.0`, SQLite `>= 3.35.0`, and PostgreSQL `>= 16.0`.

## [0.1.0] - Pre-1.0 Alpha

### Added

- Ten core MIT workspace packages (`camavel_shared`, `camavel_db`, `camavel_migrations`, `camavel_http`, `camavel_html`, `camavel_inertia`, `camavel_inertia_melange`, `camavel`, `camavel_test`, `camavel_cli`) and two isolated optional driver overlays (`camavel_driver_s3`, `camavel_driver_smtp`).
- Direct-style OCaml `5.5.2` + Eio `1.6` handlers over explicit `Camavel.Env.t` capability records and cancellation-safe `Camavel_db.Tx.t` transactions across SQLite 3 WAL and PostgreSQL 16.
- Access-indexed GADT router, dual-mode `Camavel_shared.Contract.t` schemas with TypeScript and Melange interpreters, Inertia v3 + Vue 3 / Melange React frontends, and zero-PPX `Camavel_html` + HTMX views.
- SQL-first migrations with advisory locks, checksum ledger, `migrate:check-drift`, and live PostgreSQL `db:check`.
- Authentication (Argon2id on `Eio.Executor_pool.t`, database sessions, throttling, password resets), applicative validation, `Patch.t` partial updates, pure `Camavel.Gate` authorization, streaming multipart uploads with local storage and S3 SigV4 overlay, typed mail with local capture and SMTP/HTTP overlay, durable job queues, cron scheduler, tiered caching, structured telemetry, and production Docker + Caddy deployment templates.
