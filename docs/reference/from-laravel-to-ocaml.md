---
title: Laravel to Camavel glossary
description: "Side-by-side translation of all 13 core Laravel primitives onto Camavel's OCaml 5 modules, types, CLI commands, and deliberate differences."
---

# Laravel to Camavel glossary

Camavel mirrors Laravel's full-stack developer workflow while translating runtime PHP magic into compile-time OCaml 5 and Eio guarantees. The table below maps all 13 core Laravel primitives onto their Camavel equivalents.

| # | Laravel primitive | Camavel equivalent | Key difference |
| --- | --- | --- | --- |
| 1 | `artisan` CLI | `camavel` CLI (`camavel_cli`) | 20 commands with deterministic `schemaVersion: 1` `--json` envelopes, `skills:check --include-docs`, and exit codes `0..5` |
| 2 | Service Container & Facades (`App`, `DB`, `Cache`) | `Camavel.Env.t` + `Camavel.Application` | Explicit capability record passed to handlers with LIFO `with_resource` cleanup; does not use global static facades |
| 3 | `.env` & `config/*.php` | `Camavel.Config` + `Camavel.Secret.t` | Applicative startup decoding accumulating all missing/bad keys, `Config.fingerprint`, and opaque `<REDACTED>` secrets |
| 4 | `routes/web.php` & `routes/api.php` | `Camavel_shared.Route` + `Camavel_http.Router` | Access-indexed GADT routes shared across native OCaml, Melange, and generated `routes.ts` |
| 5 | Middleware (`auth`, `verified`, CSRF, proxies) | `Router.{public,authenticated,verified}`, `Camavel_http.{Csrf,Trusted_proxy,Security}`, `Camavel.Error_boundary` | Route access levels are enforced statically by `ocamlc`; CSRF uses `Sec-Fetch-Site` + `Origin` + `Eqaf.equal` (`419`); CIDR proxy trust defaults to `Trusted_proxy.none` |
| 6 | Form Requests & Validator | `Camavel.Validation` (`Syntax`), `Camavel.Form_request`, `Camavel_shared.Patch.t`, `.mli` smart types | Single-pass applicative error accumulation, UTF-8 scalar bounds, savepoint unique mapping, 3-state `Patch.t` (`Keep \| Clear \| Set`) + `Patch_sql`, and `409` optimistic locking |
| 7 | Eloquent ORM & Scopes | `Camavel_db` (`Tx.t`, `Query.Scope`, `Batch_loader`, `Patch_sql`, `Query_registry`) | Bounded-context modules with immutable records, explicit batch loaders, and live PostgreSQL `camavel db:check` instead of ActiveRecord |
| 8 | Database Migrations (`Schema::create`) | `Camavel_migrations` (`database/migrations/0001..0007` + `.sqlite.sql`) | Plain reviewed SQL with SHA-256 tamper checks, advisory locks, and `camavel migrate:check-drift` |
| 9 | Sessions & Auth Guards | `Camavel_http.Session_store` + `Camavel.Auth.{Password,Reset_token,Throttle}` | SHA-256 hashed session and reset digests, `Eio.Executor_pool.t` Argon2id offload, fixation rotation, and persistent `429` throttling |
| 10 | Gates & Policies | `Camavel.Gate` + pure `Post_policy` / `Attachment_policy` + service-layer rechecks | Pure zero-I/O OCaml functions testable offline in milliseconds and re-verified inside `Publishing_service` transactions |
| 11 | Blade & Inertia PHP | `Camavel_html` (+ `Hx.*` HTMX) & `Camavel_inertia` (v3 + Vue 3 + `usePatchForm`) | Zero-PPX escaped HTML5 combinators alongside Inertia v3 with generated `Contract_ts` TypeScript types |
| 12 | Queues (`dispatch`) & Mailables | `Camavel_db.Jobs.enqueue tx` & `Camavel.Mail.{Mailable,queue,Capture_driver,Dev_inspector}` | Dual-body HTML + text mailables with CRLF guards, `/_dev/mail` inbox (`404` in production), and transactional `Mail.queue tx` + `mail_outbox_audit` |
| 13 | Filesystems (`Storage::disk`), Uploads & `artisan tinker` | `Camavel_http.{Multipart,Mime_sniff,Content_disposition}`, `Camavel.Storage.{Key,Local,Fake}` (+ `camavel_driver_s3`), & `camavel tinker` | Streaming bounded-memory uploads, 512-byte magic-byte sniffing, opaque `Storage.Key.t`, atomic local storage, and `dune utop` REPL with `Dev.with_env` / `Dev.with_tx` |

For a conceptual narrative of these transitions, read the [Laravel to Camavel field guide](/concepts/from-laravel-to-ocaml).
