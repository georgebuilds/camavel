---
title: Roadmap and status
description: "Current pre-1.0 alpha capabilities shipping on main, upcoming alpha subsystems, and public beta milestones for Camavel."
---

# Roadmap and status

Camavel is in active **pre-1.0 alpha** development under the MIT License. This page separates capabilities that are built and tested on `main` today from upcoming alpha and public-beta milestones.

## Shipping on `main` today

- **Nine-package MIT workspace & optional S3 overlay:** `camavel_shared`, `camavel_db`, `camavel_migrations`, `camavel_http`, `camavel_html`, `camavel_inertia`, `camavel`, `camavel_test`, `camavel_cli`, isolated `drivers/s3` (`camavel_driver_s3`), and automated two-tier `scripts/audit-licenses.py`.
- **Typed configuration & Eio lifecycle:** Applicative `Camavel.Config` decoding, `<REDACTED>` `Secret.t` and `Database_url.t`, LIFO `Camavel.Application.with_resource`, request deadlines, body caps, and graceful `SIGTERM` drain.
- **Access-indexed GADT routes & dual-mode contracts:** `Stdlib`-only `camavel_shared` (`(modes :standard melange)`), Yojson codecs, deterministic `camavel contract:generate` (`scalars.ts`, `patch.ts`, `types.ts`, `routes.ts`, `manifest.json`), 3-state `Patch.t`, and `camavel route:list`.
- **Cancellation-safe data layer & SQL migrations:** Framework-owned `Camavel_db.Pool`, single-connection `Camavel_db.Tx.t` with protected rollback and mid-query poisoning, savepoints, `Batch_loader`, `Patch_sql` constant-shape partial updates, atomic `Jobs.enqueue`, `camavel db:check`, SQL migrations `0001` through `0005` with `.sqlite.sql` companions, and `camavel migrate:check-drift`.
- **Accounts & session auth:** Offloaded Argon2id hashing on `Eio.Executor_pool.t`, database-backed `Session_store` with privilege-change rotation, password reset tokens, and auth throttling (migration `0005`).
- **Validation, smart constructors, and optimistic locking:** Applicative `Camavel.Validation` with UTF-8 scalar counting, `Camavel.Form_request` Inertia/HTMX/JSON negotiation, `.mli`-abstract starter domain types (`Email.t`, `Team_slug.t`, `Password_plain.t`, `Posts.*`), `savepoint_on_unique_field` race translation, 3-state `Patch.t` + `Patch_sql`, and atomic `version` conflict rebase responses (`409` / `303`).
- **Dual frontend paths:** Full Inertia v3 server adapter (`Camavel_inertia`) with Vue 3 + Vite 6 alongside zero-PPX escaped `Camavel_html` + HTMX 2.
- **Unified CLI & developer workflow:** 20-command `camavel` CLI (`new`, `doctor`, `dev` hot-reload supervisor, `tinker`, `migrate*`, `db:check`, `route:list`, `contract:generate`, `skills:check`, `make:*`) and six verified `.agents/skills/` manuals.
- **Documentation & CI:** GitHub Actions CI across Ubuntu 24.04 and macOS 15, VitePress documentation site with build-time `/llms.txt` and `/llms-full.txt`, and compiled documentation snippet checks.

## Next alpha milestones

1. **Policies & browser security:** `Camavel.Gate` authorization, pure `Post_policy` and `Attachment_policy`, CIDR-checked `Trusted_proxy`, and default security headers middleware.
2. **Streaming uploads & local storage:** `multipart_form-eio` streaming parser with magic-byte MIME sniffing, atomic `Storage.Local` staging, and authorized downloads (migration `0006`).
3. **Typed mail & dev capture:** `Camavel.Mail.Mailable`, `storage/mail-capture` writer, dev-only `/_dev/mail` inspector, and transactional `Mail.queue` (migration `0007`).

## Operational and public-beta milestones

- Durable multi-worker PostgreSQL 16 `SKIP LOCKED` + `LISTEN` queue runner and `failed_jobs` CLI.
- Overlap-safe POSIX cron scheduler, typed `Cache.t`, and shared rate limiting.
- Isolated production `camavel_driver_s3` and `camavel_driver_smtp` drivers, structured observability and `/healthz` + `/readyz` probes, and native `ocamlopt` container deployment with Caddy.
- First-class Melange + `reason-react` (`--melange`) starter, versioned docs snapshots, unified `odoc` API reference, and public-beta release matrix.
