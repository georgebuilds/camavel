---
title: A-to-Z framework glossary
description: "Definitions and cross-links for Camavel's core modules, authentication, validation, policies, uploads, mailables, database helpers, and CLI terms."
---

# A-to-Z framework glossary

- **`Application` (`Camavel.Application`):** Lifecycle builder managing ordered resource acquisition and LIFO teardown via `with_resource`. See [Configuration and lifecycle](/guide/configuration-and-lifecycle).
- **`argon2_preload`:** Internal runtime preload guard inside `camavel` ensuring `libargon2.so.1` stays loaded under Ubuntu GNU `ld --as-needed`. See [Architecture and package layers](/concepts/architecture).
- **`Attachment_policy` (`Starter_app.Policies.Attachment_policy`):** Pure zero-I/O authorization module enforcing `Private` and `Team` visibility rules for attachment upload, listing, download, and deletion. See [Policies and security](/guide/policies-and-security).
- **`Auth_harness` (`Camavel_test.Auth_harness`):** Test helper providing `fast_password_cost`, `acting_as` session seeding, and `extract_reset_token_from_mail`. See [Authentication and sessions](/guide/authentication-and-sessions).
- **`Batch_loader` (`Camavel_db.Query.Batch_loader`):** Explicit batched relation loader (`load_many`, `load_has_many`) that resolves foreign-key associations in one SQL query to prevent N+1 loops. See [N+1-free list queries](/cookbook/n-plus-one-free-queries).
- **`Camavel_html`:** Zero-PPX MIT HTML5 combinator and HTMX 2 library with automatic text/attribute escaping and `escape_json_for_script`. See [Frontend, Inertia, and views](/guide/frontend-and-views).
- **`Camavel_inertia`:** Client-agnostic Inertia v3 server protocol engine supporting `<script data-page="app">`, `303` coercion, `409` asset reload, top-level `flash`, error bags, and `$bigint` revival.
- **`camavel_driver_s3`:** Optional pure-OCaml AWS SigV4 storage driver isolated in `drivers/s3/` behind `dune-workspace.s3`. See [Packages and extensions](/guide/packages-and-extensions).
- **`Content_disposition` (`Camavel_http.Content_disposition`):** Filename sanitizer and RFC 6266/5987 download header builder stripping BiDi overrides and emitting `nosniff` and `Content-Security-Policy: sandbox`. See [Uploads and local storage](/guide/uploads-and-storage).
- **`Contract` (`Camavel_shared.Contract`):** Reified dual-mode wire schema driving Yojson codecs (`Contract_yojson`) and deterministic TypeScript generation (`Contract_ts`). See [Type-safe contracts and Patch](/concepts/type-safe-contracts).
- **`Contract_ts` (`Camavel_http.Contract_ts`):** Deterministic TypeScript and route helper emitter invoked by `camavel contract:generate`.
- **`Csrf` (`Camavel_http.Csrf`):** Cross-Site Request Forgery validator checking `Sec-Fetch-Site`, normalized `Origin`/`Referer`, and `_csrf` / `X-CSRF-Token` / `X-XSRF-Token` via `Eqaf.equal`, returning HTTP `419` on mismatch.
- **`Database_url` (`Camavel_db.Database_url`):** Opaque PostgreSQL/SQLite URI wrapper that prints `<REDACTED>` credentials in formatters.
- **`db:check` (`camavel db:check`):** Live PostgreSQL 16 query verifier using `libpq` `PQprepare` and `PQdescribePrepared` over `Query_registry`.
- **`Dev_supervisor` (`Camavel_cli.Dev_supervisor`):** Port-holding hot-reload supervisor behind `camavel dev`, combining Dune RPC v1, `proxy-unix-fd` handoff, direct `ocamlrun` bytecode workers, Vite 6, and `500` compile overlays. See [Reloads and module boundaries](/concepts/reload-and-module-boundaries).
- **`Env` (`Camavel.Env.t`):** Explicit runtime capability record carrying `config`, Eio `clock`/`fs`/`net`/`executor_pool`, `db`, `sessions`, `mail`, `storage`, and `cache`.
- **`Error_boundary` (`Camavel.Error_boundary`):** Outer HTTP error translator and log scrubber mapping `Gate.Forbidden` (`403`), `Payload_too_large` (`413`), and `Record_not_found` (`404`), preserving `Eio.Cancel.Cancelled`, and scrubbing secrets and SQL from production `500` responses (`err_<32-hex>`).
- **`Executor_pool` (`Eio.Executor_pool.t`):** Multicore OCaml 5 worker-domain pool carried on `Camavel.Env.t` for offloading CPU-bound Argon2id password hashing without blocking Eio request fibers.
- **`Failed_jobs` (`Camavel_db.Failed_jobs`):** Dead-letter inspection and transactional retry API (`list`, `find_by_id`, `retry_one`, `retry_all`) over `failed_jobs` emitting PostgreSQL `pg_notify('camavel_jobs', queue)` on retry.
- **`Form_request` (`Camavel.Form_request`):** Unified JSON and `application/x-www-form-urlencoded` decoder with content-negotiated `422` validation and `409` conflict responses across Inertia v3, HTMX 2, and JSON APIs.
- **`Gate` (`Camavel.Gate`):** Pure synchronous authorization combinator module (`Allow | Deny of string`, `allow_if`, `all`, `any`, `authorize`, `authorize_exn`, `to_response`). See [Policies and security](/guide/policies-and-security).
- **`Mail_assertions` (`Camavel_test.Mail_assertions`):** In-memory Alcotest assertion helpers over `Camavel.Mail.Fake.handle` (`assert_mailable_sent`, `assert_both_bodies_present`, `find_link_matching`). See [Typed mail and local capture](/guide/mail-and-capture).
- **`Mailable` (`Camavel.Mail.Mailable`):** Typed dual-body email descriptor combining a `Contract.t` payload, CRLF-checked `Envelope.t`, zero-PPX `Camavel_html` renderer, mandatory plain-text renderer, and optional `idempotency_key`.
- **`mail_outbox_audit`:** Database table created by migration `0007` recording queued, sent, and failed transactional mail deliveries linked to `jobs`.
- **`Mime_sniff` (`Camavel_http.Mime_sniff`):** Pure 512-byte magic-signature MIME classifier allowing `Pdf`, `Png`, `Jpeg`, `Webp`, and UTF-8 `Text_plain` while rejecting disguised HTML/SVG/XML polyglots and executables.
- **`Multipart` (`Camavel_http.Multipart`):** Constant-memory streaming `multipart/form-data` parser over `multipart_form-eio` enforcing file/field byte caps (`413`), incremental SHA-256 digests, and `0o600` `.part` staging cleanup.
- **`Patch` (`Camavel_shared.Patch.t`):** Tri-state partial update type (`Keep | Clear | Set of 'a`) distinguishing omitted JSON keys from explicit `null` clears.
- **`Patch_sql` (`Camavel_db.Patch_sql`):** Constant-shape SQL `CASE` parameter encoders for 3-state `Patch.t` updates verified by `camavel db:check`.
- **`pg_bytecode_shim`:** Weak-symbol C shim in `camavel_db` fixing upstream `postgresql 5.4.0`'s 6-argument `PQsendQueryParams_stub_bc` bytecode ABI bug.
- **`Pg_listener` (`Camavel_db.Pg_listener`):** Dedicated `Postgresql.connection` `LISTEN camavel_jobs` wakeup loop isolated from `Camavel_db.Pool.t` using `Eio_unix.await_readable` and automatic reconnect sweeps.
- **`Query_counter` (`Camavel_test.Query_counter`):** Test assertion helper (`with_max_queries`) locking upper SQL query counts per operation.
- **`Query_registry` (`Camavel_db.Query_registry`):** Registry of Caqti 3 SQL requests inspected by `camavel db:check`.
- **`Reset_token` (`Camavel.Auth.Reset_token`):** Single-use 256-bit password-reset token issuer and atomic consumer storing only SHA-256 `token_hash` digests in `password_reset_tokens`.
- **`Route` (`Camavel_shared.Route`):** Bidirectional access-indexed GADT route descriptor shared between native OCaml, Melange, and generated `routes.ts`.
- **`Secret` (`Camavel.Secret.t`):** Opaque secret byte wrapper that formats as `<REDACTED>` and fails to compile if passed into `Contract.string`.
- **`Session` (`Camavel_http.Session`):** Request session abstraction storing authenticated `Principal.t` / `Verified_principal.t`, flash messages, and validation error bags.
- **`Session_store` (`Camavel_http.Session_store`):** Pluggable session persistence (`database`, `cookie`, `memory`) enforcing idle/absolute TTLs, SHA-256 digest storage, fixation rotation, and global user revocation.
- **`Storage.Key` (`Camavel.Storage.Key.t`):** Opaque traversal-proof CSPRNG storage key excluded from `Camavel_shared.Contract.t` at compile time.
- **`Throttle` (`Camavel.Auth.Throttle`):** Persistent database-backed auth rate limiter (`auth_rate_buckets`) using HMAC-SHA256 bucket keys and emitting HTTP `429` with `Retry-After`.
- **`Trusted_proxy` (`Camavel_http.Trusted_proxy`):** CIDR-validated reverse-proxy trust ruleset (`ipaddr`) performing right-to-left `X-Forwarded-For` and `X-Forwarded-Proto` resolution only for trusted peers.
- **`Tx` (`Camavel_db.Tx.t`):** Opaque single-connection database transaction handle with `Eio.Cancel.protect` rollback, mid-query poisoning, savepoints, fiber-active detection (`is_active_in_fiber`), and nested-checkout detection.
- **`Worker` (`Camavel_db.Worker`):** Concurrent Eio queue worker supervisor supporting PostgreSQL `FOR UPDATE SKIP LOCKED` + `Pg_listener` wakeup, SQLite `BEGIN IMMEDIATE` claims, child-switch lease heartbeats, payload upcasters, exponential backoff, poison archival, and bounded `SIGTERM` draining.
- **`Worker_cli` (`Camavel.Worker_cli`):** Reusable `--camavel-queue-work` application entrypoint invoked by `camavel queue:work` with `Camavel.Shutdown.with_graceful_shutdown` and `schemaVersion: 1` JSON reporting.
