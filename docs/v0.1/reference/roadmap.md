---
title: Roadmap and status
description: "Shipped Pre-1.0 Alpha capabilities on main versus upcoming Production Operations and Public Beta milestones for Camavel."
---

# Roadmap and status

Camavel has completed its **Pre-1.0 Alpha** feature set under the MIT License. This page separates capabilities that are built, compiled, and verified on `main` today from upcoming **Production Operations** and **Public Beta** milestones.

## Shipped in Pre-1.0 Alpha

- **Nine-package MIT workspace & isolated production driver overlays:** `camavel_shared`, `camavel_db`, `camavel_migrations`, `camavel_http`, `camavel_html`, `camavel_inertia`, `camavel`, `camavel_test`, `camavel_cli`, isolated `drivers/s3` (`camavel_driver_s3` with pure-OCaml SigV4 streaming, AWS/R2/MinIO addressing, and presigned `GET`/`PUT` URLs), isolated `drivers/smtp` (`camavel_driver_smtp` with `STARTTLS`/implicit-TLS SMTP, MIME dot-stuffing, and Resend/Postmark HTTPS JSON mail), and multi-overlay `scripts/audit-licenses.py`.
- **Typed configuration & Eio lifecycle:** Applicative `Camavel.Config` decoding, `Config.fingerprint`, `<REDACTED>` `Secret.t` and `Database_url.t`, LIFO `Camavel.Application.with_resource`, request deadlines (`408`), body caps (`413`), and graceful `SIGTERM` drain.
- **Access-indexed GADT routes & dual-mode contracts:** `Stdlib`-only `camavel_shared` (`(modes :standard melange)`), Yojson codecs, deterministic `camavel contract:generate` (`scalars.ts`, `patch.ts` with `usePatchForm`, `types.ts`, `routes.ts`, `manifest.json`), 3-state `Patch.t`, and `camavel route:list`.
- **Cancellation-safe data layer & SQL migrations (`0001..0007`):** Framework-owned `Camavel_db.Pool`, single-connection `Camavel_db.Tx.t` with protected rollback and mid-query poisoning, savepoints, `Batch_loader`, `Patch_sql` constant-shape partial updates, atomic `Jobs.enqueue`, `camavel db:check`, SQL migrations `0001` through `0007` with `.sqlite.sql` companions, and `camavel migrate:check-drift`.
- **Accounts & session auth:** Offloaded Argon2id hashing on `Eio.Executor_pool.t`, database-backed `Session_store` with fixation rotation, single-use SHA-256 password reset tokens, persistent HMAC-keyed `429` throttling (migration `0005`), and `Camavel_test.Auth_harness`.
- **Validation, `.mli` smart constructors, and optimistic locking:** Single-pass `Camavel.Validation.Syntax` with `utf8_char_count`, `Camavel.Form_request` Inertia/HTMX/JSON negotiation, `.mli`-abstract starter domain types (`Email.t`, `Team_slug.t`, `Password_plain.t`, `Posts.*`), `savepoint_on_unique_field` race translation, 3-state `Patch.t` + `Patch_sql`, and atomic `version` conflict recovery (`409` / `303`).
- **Policies & browser security:** Compile-time `Router.{public,authenticated,verified}` guards, pure zero-I/O `Camavel.Gate` (`Post_policy`, `Attachment_policy`), inside-transaction `Publishing_service` rechecks, CIDR `Camavel_http.Trusted_proxy`, `Sec-Fetch-Site` + `Origin` + `Eqaf.equal` CSRF (`419`), strict CSP and conditional HSTS, and `Camavel.Error_boundary` production `500` scrubbing + dev/test `Response_leak_guard`.
- **Streaming uploads & local storage:** Constant-memory `Camavel_http.Multipart` over `multipart_form-eio` with early `413` caps, 512-byte magic-byte `Mime_sniff`, opaque traversal-proof `Camavel.Storage.Key.t` and atomic `Storage.Local` staging, compensating cleanup outside `Tx.t`, RFC 5987 hardened downloads (migration `0006`), and fault-injecting `Storage.Fake`.
- **Typed mail & dev capture:** Dual-body `'a Camavel.Mail.Mailable.t` with CRLF header-injection guards, atomic `storage/mail-capture/` `.json`/`.eml` capture, dev-only sandboxed `/_dev/mail` inspector (`404` in production), transactional `Camavel.Mail.queue tx` + `mail_outbox_audit` (migration `0007`), host-header-safe starter mailables, and `Camavel_test.Mail_assertions`.
- **Structured observability, correlation IDs, and health probes:** Acyclic `Camavel_db.Trace_context` `Eio.Fiber.key` carrier, `X-Request-Id` and W3C `traceparent` propagation across HTTP, `Db.Tx`, and `_camavel_meta` background jobs, recursively redacted single-line NDJSON `Logs` (`Camavel.Telemetry.Redactor`), zero-lock W3C span hooks, Prometheus `0.0.4` and `schemaVersion: 1` JSON metrics (with optional `Secret.equal` bearer auth), correlated `errorRef` production `500` boundaries, and stateless `/healthz` plus bounded `/readyz` probes with two-phase `SIGTERM` drain.
- **Three Inertia v3 starters plus `Camavel_html`, CLI, and compiler-verified docs:** Inertia v3 + Vue 3 (`starter/`), Inertia v3 + TypeScript React (`starter-react/`, `camavel new --react`), and Inertia v3 + Melange + `reason-react` (`starter-melange/`, `camavel new --melange`) alongside zero-PPX `Camavel_html` + HTMX 2, `camavel` CLI (`dev`, `tinker`, `make:*`, `queue:*`, `schedule:*`, `skills:check --include-docs`), six updated `.agents/skills/` manuals, GitHub Actions CI, and the complete 7-chapter VitePress manual with `/llms.txt` and `/llms-full.txt`.

## Shipped in Public Beta

- Native `ocamlopt` container deployment guides with Caddy and production chaos release drills.
- First-class Melange + `reason-react` (`--melange`) and TypeScript React (`--react`) starter workspaces sharing `camavel_shared` routes and contracts with 3-way headless browser conformance.
- Versioned documentation snapshots (`/v0.1/`), unified `odoc` API reference (`/api/`), fixture-backed [Inertia v3 compatibility](/v0.1/reference/inertia-compatibility), and multi-platform `opam-repository` release verification.
