<p align="center">
  <img src="docs/public/logo.svg" alt="Camavel logo" width="180" />
</p>

<h1 align="center">Camavel</h1>

<p align="center">
  <a href="https://github.com/georgebuilds/camavel/actions/workflows/ci.yml"><img src="https://github.com/georgebuilds/camavel/actions/workflows/ci.yml/badge.svg" alt="CI" /></a>
  <a href="https://codecov.io/gh/georgebuilds/camavel"><img src="https://codecov.io/gh/georgebuilds/camavel/graph/badge.svg?branch=main" alt="codecov" /></a>
  <a href="https://georgebuilds.github.io/camavel/"><img src="https://github.com/georgebuilds/camavel/actions/workflows/docs.yml/badge.svg" alt="Docs" /></a>
  <a href="LICENSE"><img src="https://img.shields.io/badge/license-MIT-blue.svg" alt="License: MIT" /></a>
</p>

An MIT-licensed, Laravel-inspired full-stack web framework for OCaml.

Camavel pairs familiar full-stack web ergonomics with OCaml 5.5 and direct-style Eio concurrency: access-indexed GADT routes, dual-mode `camavel_shared` contracts driving Yojson codecs, deterministic TypeScript declarations, and Melange React builds, cancellation-safe single-connection `Camavel_db.Tx.t` transactions over Caqti 3.1, dual SQLite 3.35+ and PostgreSQL 16 and 19 support with live `db:check` and `migrate:check-drift`, Inertia v3 + Vue 3 and Melange + React alongside zero-PPX `Camavel_html` + HTMX, and a port-holding `camavel dev` hot-reload supervisor.

> **Release `v0.3.2`:** Camavel targets OCaml `5.5` and Dune `3.25`. See the [package reference](docs/reference/packages.md) for the eighteen-package inventory and packaging checks, and the [upgrade guide](docs/guide/upgrading.md) for application dependency bounds.
>
> **Documentation:** [https://georgebuilds.github.io/camavel/](https://georgebuilds.github.io/camavel/)

## Quick start (zero Docker)

Install the pinned toolchain (OCaml `5.5.2`, Dune `3.25`, `ocamlformat 0.30.0`, Node 22.12+, SQLite 3.35+, and native `libffi` / `sqlite` / `libpq` / `argon2` headers), verify your local environment, and scaffold a SQLite-backed application:

```bash
dune exec camavel -- doctor
dune build @install && dune install
camavel new my-app
cd my-app
camavel migrate
camavel dev
```

SQLite `3.35.0` or newer is required because Camavel queries rely on `RETURNING`; opening a SQLite pool on an older linked `libsqlite3` fails immediately with `Camavel_db.Error.Sqlite_version_too_old`, and `camavel doctor` checks the `sqlite3` CLI version against the same floor. HTTP uploads depend on `multipart_form` and `multipart_form-eio` `>= 0.8.0`.

Pass `--db postgres` to `camavel new` when you want a PostgreSQL 16 scaffold from the start, or `--melange` to scaffold an Inertia v3 + Melange React frontend alongside shared OCaml contracts. Switching an existing SQLite application to PostgreSQL 16 only requires setting `DB_CONNECTION=postgres` and `DATABASE_URL` in `.env` and running `camavel migrate`.

## What are you building with Camavel?

I’d love to see what you’ve built with Camavel. Tag me on Bluesky at [@georgebuilds.com](https://bsky.app/profile/georgebuilds.com) with a link to your OCaml web app, or tell me in a sentence what Camavel helped you do. If I’d like to feature your story, I’ll check the wording and credit with you first.

*George Fernandez, George Builds*

If you’d like to credit Camavel in your project’s README, copy this line and replace the placeholder with the specific job it does in your app.

```markdown
We use [Camavel](https://github.com/georgebuilds/camavel) to [specific job Camavel handles in your app].
```

## What is included

- **Eighteen-package MIT ecosystem:** Thirteen official packages (nine core packages `camavel_shared`, `camavel_db`, `camavel_migrations`, `camavel_http`, `camavel_html`, `camavel_inertia`, `camavel`, `camavel_test`, and `camavel_cli`, plus the `camavel_socialite`, `camavel_sanctum`, `camavel_facture`, and `camavel_inertia_melange` add-ons) and five isolated production drivers (`drivers/s3`, `drivers/smtp`, `drivers/redis`, `drivers/oauth`, and `drivers/tls`), accompanied by the `starter/` and `starter-melange/` reference applications. The default runtime closure does not pull in cloud SDKs, `Dream`, `Lwt`, or copyleft dependencies. Separately released companion libraries such as the `wei` Ethereum family are not part of this repository or its release train.
- **Typed configuration, security, and lifecycle:** Applicative `.env` and process environment decoding, redacted `Camavel.Secret.t` and `Camavel_db.Database_url.t` values with compile-time serialization guards, Argon2id password hashing and session-backed authentication flows, pure `Camavel.Gate` authorization policies, AEAD sessions, CSRF and CSP middleware, trusted-proxy CIDR resolution, rate limiting, LIFO `Camavel.Application` resource cleanup, request deadlines, streaming multipart uploads, structured telemetry, healthcheck probes, and graceful `SIGTERM` draining.
- **Access-indexed GADT routes and shared contracts:** Pure `Stdlib`-only `camavel_shared` (`(modes :standard melange)`, `depopts: ["melange"]`) driving Yojson codecs, deterministic `camavel contract:generate` (`scalars.ts`, `patch.ts`, `types.ts`, `routes.ts`, `manifest.json`) with `--check` drift detection, zero-codegen `Camavel_inertia_melange.Contract_melange` `Js.Json.t` codecs, tri-state `Patch.t` (`Keep | Clear | Set`), and `camavel route:list --json`.
- **Three complete frontend paths:** An Inertia v3 server adapter (`Camavel_inertia`) paired with either Vite 8 + Vue 3 (`<script setup lang="ts">`) or Melange + `@inertiajs/react` (`Camavel_inertia_melange`), alongside zero-PPX `Camavel_html` + HTMX companion views.
- **Cancellation-safe transactions, queues, scheduling, migrations, and drift checks:** Owned Eio connection pooling (`Camavel_db.Pool`), opaque single-connection `Camavel_db.Tx.t` with bounded rollback and connection poisoning on mid-query cancellation, savepoints and unique-constraint mapping, composable scopes, offset and keyset pagination, explicit `Batch_loader` N+1 prevention, durable multi-worker background queues (`Camavel_db.Jobs`, `Camavel_db.Worker`), overlap-safe cron scheduling (`Camavel.Schedule`), `libpq` `PQprepare` query validation (`camavel db:check`), ordered SQL migrations with SHA-256 history and PostgreSQL advisory locking (`1819436652`), and live catalog parity verification (`camavel migrate:check-drift`).
- **Unified CLI and developer inner loop:** `camavel new`, `doctor`, `config:check`, `healthcheck`, `dev` (port-holding `proxy-unix-fd` hot-reload supervisor over Dune RPC v1, direct `ocamlrun`, HTML/JSON `500` compile overlays, and Vite HMR), `tinker` (`dune utop` preloading `Dev.with_env` and `Dev.with_tx`), `migrate*`, `db:check`, `queue:*`, `schedule:*`, `route:list`, `contract:generate`, `skills:check`, and `make:*` formatted OCaml generators.

## Repository layout

| Path | Description |
| --- | --- |
| `packages/camavel_shared` | Dual-mode `Stdlib`-only shared contracts, tri-state `Patch.t`, branded IDs, and access-indexed GADT routes |
| `packages/camavel_db` | Owned Eio database pool, `Camavel_db.Tx.t`, bytecode PostgreSQL C-stub shim, scopes, pagination, `Batch_loader`, transactional jobs, background worker, and `db:check` |
| `packages/camavel_migrations` | Ordered SQL migration runner, SHA-256 ledger, PostgreSQL advisory locking, non-transactional DDL recovery, and catalog drift checks |
| `packages/camavel_http` | `cohttp-eio` HTTP/1.1 server, inherited-FD adoption, GADT router, AEAD sessions, CSRF/CSP middleware, rate limiting, streaming multipart uploads, Yojson codecs, and TypeScript codegen |
| `packages/camavel_html` | Zero-PPX escaped HTML5 combinators, typed route/form helpers, layout shells, and `Hx.*` HTMX helpers |
| `packages/camavel_inertia` | Inertia v3 server wire adapter and Vite manifest/dev-origin resolver |
| `packages/camavel_inertia_melange` | Melange Inertia v3 `@inertiajs/react` bindings and zero-codegen `Js.Json.t` contract codecs |
| `packages/camavel_socialite` | Optional OAuth 2.0 + S256 PKCE social login with Google OIDC and GitHub presets |
| `packages/camavel_sanctum` | Optional Sanctum-style personal access tokens with hashed bearer credentials, strict header parsing, registered abilities, expiry, dual-dialect storage, and audit |
| `packages/camavel` | Core runtime (`Config`, `Secret`, `Validation`, `Form_request`, `Auth`, `Gate`, `Env`, `Mail`, `Storage`, `Cache`, `Schedule`, `Telemetry`, `Application`, `Shutdown`, `Dev`, `Version`) |
| `packages/camavel_test` | In-process `Test_client`, deterministic `Env_mock`, SQLite 3 and PostgreSQL 16 `Db_harness`, `Auth_harness`, `Mail_assertions`, and `Query_counter` |
| `packages/camavel_cli` | `camavel` CLI (`new`, `doctor`, `dev`, `tinker`, `migrate*`, `db:check`, `queue:*`, `schedule:*`, `route:list`, `contract:generate`, `skills:check`, `config:check`, `healthcheck`, `make:*`) |
| `drivers/s3` | Optional isolated S3 SigV4 storage driver overlay (`dune-workspace.s3`, `camavel_driver_s3`) |
| `drivers/smtp` | Optional isolated RFC 5321/5322 SMTP and Postmark/Resend HTTPS mail driver overlay (`dune-workspace.drivers`, `camavel_driver_smtp`) |
| `drivers/redis` | Optional isolated RESP3 Redis 7+ and Valkey 8+ cache, session, rate-limit, pub/sub, and worker wakeup driver (`dune-workspace.drivers`, `camavel_driver_redis`) |
| `drivers/oauth` | Optional isolated OAuth 2.0 PKCE, OIDC, and JWKS account-linking driver (`dune-workspace.drivers`, `camavel_driver_oauth`) |
| `drivers/tls` | Optional isolated pure-OCaml TLS 1.2/1.3 HTTPS listener and client driver (`dune-workspace.tls` or `dune-workspace.drivers`, `camavel_driver_tls`) |
| `starter/` | Reference Inertia v3 + Vue 3 and HTMX full-stack application (`shared/`, `app/`, `bin/`, `database/migrations/`, `resources/js/`, `.agents/skills/`, `test/`) |
| `starter-melange/` | Reference Inertia v3 + Melange React full-stack application (`frontend/`, `bin/`, `resources/js/`, `test/`) |

## Working on this repository

Build all default packages, the Melange targets, strict interface checks, and formatting checks:

```bash
dune build --profile ci @all @melange @check @fmt
```

Run the full automated test suite (unit, CLI, cram, compile-fail, SQLite 3 WAL, and live PostgreSQL 16 integration tests with PostgreSQL 16 listening on `127.0.0.1:5432`):

```bash
dune runtest
```

Verify generated TypeScript contracts, Vue 3 typechecking, Vite production build, bundled skills, opam packaging, and two-tier MIT license isolation:

```bash
dune exec camavel -- contract:generate --check --json
dune exec camavel -- skills:check --include-docs --json
npm --prefix starter ci && npm --prefix starter run typecheck && npm --prefix starter run build
python3 scripts/check-opam-matrix.py --selftest && python3 scripts/check-opam-matrix.py --json
python3 scripts/verify-opam-release.py --selftest --json
python3 scripts/audit-licenses.py --selftest
python3 scripts/audit-licenses.py --mode minimum --package camavel_cli --dune-dir . --json
python3 scripts/audit-licenses.py --mode s3-overlay --package camavel_driver_s3 --dune-dir drivers/s3 --json
python3 scripts/audit-licenses.py --mode smtp-overlay --package camavel_driver_smtp --dune-dir drivers/smtp --json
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
