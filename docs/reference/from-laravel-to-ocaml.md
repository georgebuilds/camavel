---
title: Laravel to Camavel glossary
description: "Side-by-side translation of all 13 core Laravel primitives onto Camavel's OCaml 5 modules, types, CLI commands, and deliberate differences."
---

# Laravel to Camavel glossary

Camavel mirrors Laravel's full-stack developer workflow while translating runtime PHP magic into compile-time OCaml 5 and Eio guarantees. The table below maps all 13 core Laravel primitives onto their Camavel equivalents.

| # | Laravel primitive | Camavel equivalent | Key difference |
| --- | --- | --- | --- |
| 1 | `artisan` CLI | `camavel` CLI (`camavel_cli`) | 20 commands with deterministic `schemaVersion: 1` `--json` envelopes and exit codes `0..5` |
| 2 | Service Container & Facades (`App`, `DB`, `Cache`) | `Camavel.Env.t` + `Camavel.Application` | Explicit capability record passed to handlers with LIFO `with_resource` cleanup; does not use global static facades |
| 3 | `.env` & `config/*.php` | `Camavel.Config` + `Camavel.Secret.t` | Applicative startup decoding accumulating all missing/bad keys, plus opaque `<REDACTED>` secrets |
| 4 | `routes/web.php` & `routes/api.php` | `Camavel_shared.Route` + `Camavel_http.Router` | Access-indexed GADT routes shared across native OCaml, Melange, and generated `routes.ts` |
| 5 | Middleware (`auth`, `verified`, CSRF) | `Router.authenticated` / `Router.verified` + `Camavel_http.Csrf` | Route access levels are enforced statically by `ocamlc`; CSRF uses constant-time `Eqaf.equal` + `Origin` checks (`419`) |
| 6 | Form Requests & Validator | `Camavel.Validation` + `Camavel_shared.Patch.t` + `.mli` smart types | Applicative error accumulation plus explicit 3-state `Patch.t` (`Keep \| Clear \| Set`) |
| 7 | Eloquent ORM & Scopes | `Camavel_db` (`Tx.t`, `Query.Scope`, `Batch_loader`, `Query_registry`) | Bounded-context modules with immutable records, explicit batch loaders, and live PostgreSQL `camavel db:check` instead of ActiveRecord |
| 8 | Database Migrations (`Schema::create`) | `Camavel_migrations` (`database/migrations/*.sql` + `.sqlite.sql`) | Plain reviewed SQL with SHA-256 tamper checks, advisory locks, and `camavel migrate:check-drift` |
| 9 | Sessions & Auth Guards | `Camavel_http.Session` (`Principal.t`, `Verified_principal.t`) | SHA-256 hashed session identifiers, `HttpOnly`/`SameSite=Lax`/`Secure` cookies, and offloaded Argon2id |
| 10 | Gates & Policies | Pure `app/policies/*` modules (+ upcoming `Camavel.Gate`) | Pure OCaml functions testable offline without Eio or database fixtures |
| 11 | Blade & Inertia PHP | `Camavel_html` (+ `Hx.*` HTMX) & `Camavel_inertia` (v3 + Vue 3) | Zero-PPX escaped HTML5 combinators alongside Inertia v3 with generated `Contract_ts` TypeScript types |
| 12 | Queues (`dispatch`) & Mailables | `Camavel_db.Jobs.enqueue tx` & `Camavel.Mail` | Enqueued atomically on active `Camavel_db.Tx.t`; rolled-back transactions do not enqueue work |
| 13 | Filesystems (`Storage::disk`) & `artisan tinker` | `Camavel.Storage` (+ isolated `camavel_driver_s3`) & `camavel tinker` | Local storage by default with cloud SDKs isolated in `dune-workspace.s3`; `dune utop` REPL with `Dev.with_env` and `Dev.with_tx` |

For a conceptual narrative of these transitions, read the [Laravel to Camavel field guide](/concepts/from-laravel-to-ocaml).
