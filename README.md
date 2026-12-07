# Camavel

[![CI](https://github.com/georgebuilds/camavel/actions/workflows/ci.yml/badge.svg)](https://github.com/georgebuilds/camavel/actions/workflows/ci.yml)
[![codecov](https://codecov.io/gh/georgebuilds/camavel/graph/badge.svg?branch=main)](https://codecov.io/gh/georgebuilds/camavel)
[![Docs](https://github.com/georgebuilds/camavel/actions/workflows/docs.yml/badge.svg)](https://georgebuilds.github.io/camavel/)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

An MIT-licensed, Laravel-inspired full-stack web framework for OCaml.

Camavel pairs familiar full-stack web ergonomics with OCaml 5.5 and direct-style Eio concurrency: access-indexed GADT routes, dual-mode `camavel.shared` contracts driving Yojson codecs, deterministic TypeScript declarations, and Melange builds, cancellation-safe single-connection `Camavel_db.Tx.t` transactions over Caqti 3.1, dual SQLite 3 and PostgreSQL 16 support with live `db:check` and `migrate:check-drift`, Inertia v3 + Vue 3 alongside zero-PPX `Camavel_html` + HTMX, and a port-holding `camavel dev` hot-reload supervisor.

> **Pre-1.0 status:** Camavel is in active pre-1.0 alpha development. The core runtime and application slice are implemented and tested across OCaml 5.5.2 and Dune 3.25 (applicative configuration and redacted secrets, `cohttp-eio` HTTP/1.1 engine and access-indexed GADT routing, shared contracts and TypeScript codegen, cancellation-safe SQLite 3 and PostgreSQL 16 pools and transactions, SQL migrations and schema-drift verification, Inertia v3 + Vue 3 and zero-PPX `Camavel_html` + HTMX starter CRUD, interactive `camavel tinker` REPL, `camavel dev` hot-reload supervisor, `camavel new` scaffolding, `camavel make:*` generators, and compiled `.agents/skills/` verification). Upcoming milestones include full Argon2id authentication flows, streaming uploads, durable multi-worker background queues, overlap-safe scheduling, observability and deployment containers, and the published VitePress documentation site.
>
> **Documentation:** [https://georgebuilds.github.io/camavel/](https://georgebuilds.github.io/camavel/)

## Quick start (zero Docker)

Install the pinned toolchain (OCaml `5.5.2`, Dune `3.25`, `ocamlformat 0.30.0`, Node 22+, SQLite 3, and native `libffi` / `sqlite` / `libpq` / `argon2` headers), verify your local environment, and scaffold a SQLite-backed application:

```bash
dune exec camavel -- doctor
dune build @install && dune install
camavel new my-app
cd my-app
camavel migrate
camavel dev
```

Pass `--db postgres` to `camavel new` when you want a PostgreSQL 16 scaffold from the start. Switching an existing SQLite application to PostgreSQL 16 only requires setting `DB_CONNECTION=postgres` and `DATABASE_URL` in `.env` and running `camavel migrate`.

## What is included

- **Multi-package MIT architecture:** `camavel_shared`, `camavel_db`, `camavel_migrations`, `camavel_http`, `camavel_html`, `camavel_inertia`, `camavel`, `camavel_test`, `camavel_cli`, isolated optional `drivers/s3` (`camavel_driver_s3`), and the `starter/` reference application. The default build plan does not pull in cloud SDKs, `Dream`, `Lwt`, or copyleft runtime dependencies.
- **Typed configuration and lifecycle:** Applicative `.env` and process environment decoding, redacted `Camavel.Secret.t` and `Camavel_db.Database_url.t` values with compile-time serialization guards, LIFO `Camavel.Application` resource cleanup, request deadlines, streaming body size limits, and graceful `SIGTERM` draining.
- **Access-indexed GADT routes and shared contracts:** Pure `Stdlib`-only `camavel.shared` (`(modes :standard melange)`) driving Yojson codecs, deterministic `camavel contract:generate` (`scalars.ts`, `patch.ts`, `types.ts`, `routes.ts`, `manifest.json`) with `--check` drift detection, tri-state `Patch.t` (`Keep | Clear | Set`), and `camavel route:list --json`.
- **Two complete frontend paths:** An Inertia v3 server adapter (`Camavel_inertia`) paired with Vite 6, Vue 3 (`<script setup lang="ts">`), and generated typed route helpers, alongside zero-PPX `Camavel_html` + HTMX companion views.
- **Cancellation-safe transactions, migrations, and drift checks:** Owned Eio connection pooling (`Camavel_db.Pool`), opaque single-connection `Camavel_db.Tx.t` with bounded rollback and connection poisoning on mid-query cancellation, savepoints and unique-constraint mapping, composable scopes, offset and keyset pagination, explicit `Batch_loader` N+1 prevention, `libpq` `PQprepare` query validation (`camavel db:check`), ordered SQL migrations with SHA-256 history and PostgreSQL advisory locking (`1819436652`), and live catalog parity verification (`camavel migrate:check-drift`).
- **Unified CLI and developer inner loop:** `camavel new`, `doctor`, `dev` (port-holding `proxy-unix-fd` hot-reload supervisor over Dune RPC v1, direct `ocamlrun`, HTML/JSON `500` compile overlays, and Vite HMR), `tinker` (`dune utop` preloading `Dev.with_env` and `Dev.with_tx`), `migrate*`, `db:check`, `route:list`, `contract:generate`, `skills:check`, and `make:*` formatted OCaml generators.

## Repository layout

| Path | Description |
| --- | --- |
| `packages/camavel_shared` | Dual-mode `Stdlib`-only shared contracts, tri-state `Patch.t`, branded IDs, and access-indexed GADT routes |
| `packages/camavel_db` | Owned Eio database pool, `Camavel_db.Tx.t`, bytecode PostgreSQL C-stub shim, scopes, pagination, `Batch_loader`, transactional jobs, and `db:check` |
| `packages/camavel_migrations` | Ordered SQL migration runner, SHA-256 ledger, PostgreSQL advisory locking, non-transactional DDL recovery, and catalog drift checks |
| `packages/camavel_http` | `cohttp-eio` HTTP/1.1 server, inherited-FD adoption, GADT router, AEAD sessions, CSRF protection, Yojson codecs, and TypeScript codegen |
| `packages/camavel_html` | Zero-PPX escaped HTML5 combinators, typed route/form helpers, layout shells, and `Hx.*` HTMX helpers |
| `packages/camavel_inertia` | Inertia v3 server wire adapter and Vite manifest/dev-origin resolver |
| `packages/camavel` | Core runtime (`Config`, `Secret`, `Validation`, `Env`, `Mail`, `Storage`, `Cache`, `Application`, `Shutdown`, `Dev`) |
| `packages/camavel_test` | In-process `Test_client`, deterministic `Env_mock`, SQLite 3 and PostgreSQL 16 `Db_harness`, and `Query_counter` |
| `packages/camavel_cli` | `camavel` CLI (`new`, `doctor`, `dev`, `tinker`, `migrate*`, `db:check`, `route:list`, `contract:generate`, `skills:check`, `make:*`) |
| `drivers/s3` | Optional isolated S3 storage driver overlay (`dune-workspace.s3`, `camavel_driver_s3`) |
| `starter/` | Reference full-stack application (`shared/`, `app/`, `bin/`, `database/migrations/`, `resources/js/`, `.agents/skills/`, `test/`) |

## Working on this repository

Build all default packages, the Melange canary, strict interface checks, and formatting checks:

```bash
dune build --profile ci @all @melange @check @fmt
```

Run the full automated test suite (unit, CLI, cram, compile-fail, SQLite 3 WAL, and live PostgreSQL 16 integration tests with PostgreSQL 16 listening on `127.0.0.1:5432`):

```bash
dune runtest
```

Verify generated TypeScript contracts, Vue 3 typechecking, Vite production build, bundled skills, and two-tier MIT license isolation:

```bash
dune exec camavel -- contract:generate --check --json
dune exec camavel -- skills:check --json
npm --prefix starter ci && npm --prefix starter run typecheck && npm --prefix starter run build
python3 scripts/audit-licenses.py --selftest
python3 scripts/audit-licenses.py --mode minimum --package camavel_cli --dune-dir . --json
python3 scripts/audit-licenses.py --mode s3-overlay --package camavel_driver_s3 --dune-dir drivers/s3 --workspace dune-workspace.s3 --json
```

## Sibling frameworks

| Framework | Language | Documentation | Repository |
| --- | --- | --- | --- |
| [Haskavel](https://georgebuilds.github.io/haskavel/) | Haskell | `georgebuilds.github.io/haskavel` | [`georgebuilds/haskavel`](https://github.com/georgebuilds/haskavel) |
| [Camavel](https://georgebuilds.github.io/camavel/) | OCaml | `georgebuilds.github.io/camavel` | [`georgebuilds/camavel`](https://github.com/georgebuilds/camavel) |

See our other open-source projects at [georgebuilds.github.io](https://georgebuilds.github.io/).

## License

MIT. See [LICENSE](LICENSE).

Laravel is a registered trademark of Laravel Holdings Inc. Camavel is an independent open-source project and is not affiliated with or endorsed by Laravel.
