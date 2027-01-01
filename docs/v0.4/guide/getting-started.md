---
title: Getting started
description: "Install the pinned OCaml 5 and Dune toolchain, scaffold a zero-Docker SQLite or PostgreSQL 16 Camavel application with camavel new, apply migrations, and start camavel dev."
---

<script setup lang="ts">
import snapshotData from '../snapshot-data.json'
const pins = snapshotData.pins
</script>

# Getting started

Camavel is an MIT-licensed, Laravel-inspired full-stack web framework for OCaml. You can scaffold a new application, apply SQL migrations, run the live-reloading dev supervisor, and execute the test suite locally using SQLite 3.35+ without Docker, then switch to PostgreSQL 16 through `.env` whenever you are ready.

## Pinned toolchain

The workspace locks exact compiler, build, and runtime versions in `camavel.opam.locked`, `dune-project`, `.ocamlformat`, `starter/package.json`, and `.github/workflows/ci.yml`:

| Tool or library | Pinned version | Role |
| --- | --- | --- |
| OCaml | `{{ pins.ocaml }}` | Multicore OCaml 5 compiler |
| Dune | `{{ pins.dune }}` (lang `{{ pins.duneLang }}`) | Build graph, watch RPC, and formatting |
| Eio | `{{ pins.eio }}` | Direct-style structured concurrency |
| Caqti | `{{ pins.caqti }}` | Parameterized SQLite 3 and PostgreSQL 16 drivers |
| `cohttp-eio` | `{{ pins.cohttpEio }}` | Default HTTP/1.1 streaming server engine |
| `ocamlformat` | `{{ pins.ocamlformat }}` | Canonical OCaml code formatting |
| Melange | `{{ pins.melange }}` | Dual-mode JS emission for `camavel_shared` and `--melange` frontends |
| Node.js | `22.12.0+` | Vite 8, Vue 3 / React 19, `vue-tsc`, and `tsc` toolchain |
| `@inertiajs/vue3` / `@inertiajs/react` | `{{ pins.inertiaVue }}` (`{{ pins.inertia }}`) | Inertia v3 Vue 3, TypeScript React, and Melange + `reason-react` client adapters |
| SQLite | `{{ pins.sqliteEngineMin }}+` | Zero-Docker default database (`RETURNING` requires 3.35.0+) |
| PostgreSQL | `{{ pins.postgres }}` | Canonical production and `db:check` database |

## Install system libraries

Install the native C headers and libraries required by `libpq`, `sqlite3`, `libargon2`, and `libffi`:

### macOS (Homebrew)

```bash
brew install opam pkgconf libpq sqlite argon2 libffi
```

Export the Homebrew library paths in your shell profile (or let `camavel doctor` verify and report the exact paths for your machine):

```bash
export LIBRARY_PATH="/opt/homebrew/opt/libpq/lib:/opt/homebrew/opt/sqlite/lib:/opt/homebrew/opt/libffi/lib:/opt/homebrew/lib"
export PATH="/opt/homebrew/opt/libpq/bin:$PATH"
```

### Ubuntu 24.04

```bash
sudo apt-get update
sudo apt-get install -y --no-install-recommends \
  build-essential m4 bubblewrap pkg-config \
  libgmp-dev libpq-dev postgresql-client libsqlite3-dev sqlite3 libargon2-dev libffi-dev
```

## Verify your environment

From a checkout of the Camavel repository with the locked opam switch active, run `camavel doctor`:

```bash
opam install . --deps-only --locked --with-test --with-dev-setup --yes
dune exec camavel -- doctor
```

`camavel doctor` checks your OCaml compiler, Dune version, `ocamlformat`, Node.js, TypeScript (`tsc`), Melange (`melc`, `mlx-pp`), native C libraries (`libpq`, `sqlite3`, `libargon2`, `libffi`), and optional PostgreSQL connectivity. Pass `--json` for machine-readable output or `--require-postgres` when validating a PostgreSQL 16 setup.

## Scaffold a new application (zero Docker)

Install the `camavel` binary into your active opam switch and scaffold a SQLite-backed project (defaults to Inertia v3 + Vue 3 + TypeScript):

```bash-vue
opam pin add --recursive --no-action "git+https://github.com/georgebuilds/camavel.git#{{ pins.releaseTag }}"
opam install camavel_cli
camavel new ./my-app --db sqlite
cd my-app
opam install . --deps-only --with-test
```

The first command selects `{{ pins.releaseTag }}` from Git, because a release can be on GitHub before it is in the opam repository. Without it, opam can install an older `camavel_cli`, which generates an application for that older version. If `opam show camavel_cli -f all-versions` lists that release, you can leave it out.

The last command installs the packages that the application and its tests need, including Melange for the default Vue starter. From a checkout of the Camavel repository, `dune build @install && dune install` replaces the first two commands.

To scaffold a TypeScript React (`.tsx`) Inertia v3 frontend instead of Vue 3 (without requiring Melange or `mlx`), pass `--react`:

```bash
camavel new ./my-react-app --react --db sqlite
cd my-react-app
```

To scaffold an end-to-end OCaml frontend with Melange, `reason-react`, `mlx`, and `@inertiajs/react` instead of Vue 3 and TypeScript, pass `--melange` (`--react` and `--melange` are mutually exclusive and passing both exits `2` with `conflicting_frontend_flags`):

```bash
camavel new ./my-melange-app --melange --db sqlite
cd my-melange-app
```

Full Vue, React, and Melange starters declare `camavel_sanctum` and `camavel_facture` in their generated `dune-project` and opam files. If you generated a full app with an earlier CLI, add both packages to its `dune-project` with the same version bounds as `camavel`, then run `dune build @install` to regenerate the opam file. Minimal apps need neither add-on.

To start from a production-oriented clean application without the reference blog, add `--minimal`. It works with every frontend profile, emits framework migrations `0001` through `0005`, keeps the authentication pages, and replaces the demo home with a localized clean landing page:

```bash
camavel new ./my-app --minimal --db sqlite
camavel new ./my-react-app --minimal --react --db sqlite
camavel new ./my-melange-app --minimal --melange --db sqlite
```

The minimal scaffold contains no `posts`, `post_attachments`, publishing models, demo team setting, blog routes, demo seeders, or blog-specific bundled agent guides. Its framework migrations create `users`, `sessions`, `jobs`, `failed_jobs`, `password_reset_tokens`, `auth_rate_buckets`, `mail_outbox_audit`, `cache_entries`, `rate_limit_windows`, and `scheduler_leases`. The generated `lang/en_US.json`, `lang/es.json`, and `lang/fr.json` catalogs feed Inertia shared props and `<html lang>` through `Camavel_http.Accept_language.negotiate`.

Vue 3, TypeScript React (`--react`), and Melange (`--melange`) apps all share the exact same `Starter_shared` routes and contracts:

```ocaml melange-check
open Camavel_shared

let posts_index_href () = Route.url Starter_shared.Web_paths.posts_index ()
```

When working against a local Camavel monorepo checkout without installing packages globally, pass `--framework-path /path/to/camavel`. `camavel new` validates that `<repo>/dune-project` and `<repo>/packages/camavel/dune` exist, rejects self-targeting paths with exit code `2`, and creates an acyclic package-only `vendor/camavel/` directory (`dune`, `dune-project`, and `packages` symlink excluding monorepo-only `camavel_cli`) so your app does not scan `starter/`, `docs/node_modules/`, or `pilots/`.

Pass `--db postgres` if you want `.env` preconfigured for PostgreSQL 16 from the start:

```bash
camavel new ./my-app --db postgres
```

## Apply migrations and verify the schema

The generated application includes nine ordered SQL migrations (`0001` through `0009`) plus matching `.sqlite.sql` companions:

```bash
camavel migrate
camavel migrate:status
camavel migrate:check-drift --json
```

`camavel migrate` applies all pending migrations and records SHA-256 checksums in `schema_migrations`. `camavel migrate:check-drift` compares the live database catalog against a fresh replay of your migration directory and exits `0` when they match.

## Start the development loop

Install frontend dependencies and start the supervised development server:

```bash
npm ci
camavel dev
```

`camavel dev` binds the HTTP port once, connects to Dune's watch RPC socket, rebuilds bytecode workers via direct `ocamlrun` (and watches `@melange` in the same Dune RPC daemon on `--melange` apps without restarting the server on frontend-only edits), runs Vite 8 HMR alongside the OCaml app, and serves live HTML/JSON `500` compile overlays when a source file does not compile. Pass `--no-vite` for a backend-only loop.

## Open the interactive REPL

Use `camavel tinker` to explore pure domain modules offline or run transaction-scoped database queries with automatic pool cleanup:

```bash
camavel tinker
```

Inside `tinker`, `Camavel.Dev.with_env` and `Camavel.Dev.with_tx` are preloaded. You can also run non-interactive expressions with `camavel tinker --eval '<expr>' --json`.

## Run tests and contract checks

Build the application binary, generate and verify contracts and skill snippets, and run tests and frontend builds:

```bash
dune build bin/main.exe
camavel contract:generate --json
camavel contract:generate --check --json
camavel skills:check --json
dune build --profile ci @all @melange @check @fmt
dune runtest
npm run build
```

On Vue 3 and TypeScript React (`--react`) projects, also run `npm run typecheck` to verify TypeScript, Vue SFC, or React `.tsx` types (`camavel contract:generate` auto-selects `--target vue` or `--target react`). On Melange projects, `camavel contract:generate --check --json` reports `status: "melange_direct"` because `Contract_melange` interprets `Contract.t` directly without TypeScript codegen.

## Zero-Docker onboarding benchmark and external pilots

To validate the complete ten-phase zero-Docker developer workflow end to end (`camavel doctor`, `camavel new`, `npm ci`, baseline `camavel migrate`, `camavel make:{model,request,policy,job,mail,controller}`, custom slice migration and drift verification, `contract:generate` and `skills:check`, `dune runtest`, `npm run build`, and live `/healthz`, `/readyz`, HTML, and `X-Inertia` probes) from a repository checkout:

```bash
env -u DOCKER_HOST python3 scripts/run-pilot-suite.py --mode onboarding --json
```

To materialize and verify both standalone reference pilots outside `starter/` (`helpdesk` on Vue 3 + TypeScript and `changelog` on Melange + `reason-react`), run:

```bash
python3 scripts/run-pilot-suite.py --mode pilots --json
```

## Next steps

- Follow [Chapter 1: Setup and migrations](/v0.4/tutorial/01-setup-and-migrations) to walk through the starter schema and CLI commands in detail.
- Read [Direct-style Eio, Env.t, and Tx.t](/v0.4/concepts/eio-env-and-tx) to understand Camavel's runtime model.
- Use the [Laravel to Camavel glossary](/v0.4/reference/from-laravel-to-ocaml) to map familiar PHP concepts to OCaml modules.
