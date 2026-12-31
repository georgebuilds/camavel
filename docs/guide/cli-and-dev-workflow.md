---
title: CLI and dev workflow
description: "Daily development with camavel new, doctor, dev hot-reload supervisor, tinker REPL, make:* generators, and skills:check."
---

# CLI and dev workflow

The `camavel` executable is a unified 26-command CLI with consistent `--json` (`schemaVersion: 1`) envelopes on `stdout`, human-readable diagnostics on `stderr`, and documented exit codes `0` through `5`.

## Local diagnostics (`camavel doctor`)

Run `camavel doctor` whenever setting up a machine or diagnosing native library paths:

```bash
camavel doctor
camavel doctor --require-postgres --json
```

`doctor` verifies OCaml `5.5.x`, Dune `3.25.x`, `ocamlformat`, Node.js, Homebrew or system `libpq`/`sqlite3`/`libargon2`/`libffi` paths, and PostgreSQL availability.

## Clean application scaffolding (`camavel new --minimal`)

Use `--minimal` for a production starting point without the reference blog:

```bash
camavel new ./my-app --minimal
camavel new ./my-react-app --minimal --react
camavel new ./my-melange-app --minimal --melange
```

The minimal profile emits auth pages, a localized home page, and only framework migrations `0001` through `0005`. It removes the default scaffold's `posts` and `post_attachments` schema, publishing code, demo seeders, `/posts` routes, `DEFAULT_TEAM_SLUG=acme`, and `POSTS_PER_PAGE`. The default scaffold remains unchanged when `--minimal` is omitted.

## Port-holding live reload (`camavel dev` and `Dev_supervisor`)

Start your backend and Vite 8 frontend together:

```bash
camavel dev
camavel dev --port 8000 --vite-port 18350
camavel dev --no-vite --json-events
```

Inside `camavel_cli`, `Dev_supervisor` coordinates the entire reload loop:

1. Binds the public HTTP port once in the supervisor process (`--mode=proxy-unix-fd` by default) so browser tabs and API clients do not encounter `ECONNREFUSED` during rebuilds.
2. Starts a single `dune build --watch` process and subscribes to build progress and diagnostics over `_build/.rpc/dune` via Dune RPC v1.
3. Links fast bytecode workers (`bin/main.bc`) with dynamic C stublibs and launches them directly via `ocamlrun` to avoid macOS shell-wrapper scanning overhead.
4. Hands off a fresh Unix domain socket (`CAMAVEL_LISTEN_FD`) and readiness pipe (`CAMAVEL_READY_FD`) to each worker generation, waiting for `READY\n` before atomically flipping traffic and draining the previous worker.
5. Serves an auto-reloading HTML or JSON `500` compile-error overlay (backed by `/_dev/events` SSE) whenever a build error occurs, recovering automatically as soon as you save a valid file.

When Vite is not installed or stops, `camavel dev` prints a warning, emits a `vite_unavailable` or `vite_exited` event with `--json-events`, and keeps the backend running. Run `npm install` in a new project before you start it. Use `--no-vite` when you do not need the frontend.

`camavel new --force` writes the template into an existing directory and keeps an existing `.env` file unchanged. New `.env` files are readable by their owner only.

## Interactive REPL (`camavel tinker`)

Launch an interactive `dune utop` session preloaded with your application library and `Camavel.Dev` helpers:

```bash
camavel tinker
```

Inside the REPL:

- Pure domain modules load offline even when `DATABASE_URL` is unset.
- `Camavel.Dev.with_env (fun env -> ...)` boots a scoped `Camavel.Env.t` and drains the database pool automatically inside `Fun.protect`.
- `Camavel.Dev.with_tx (fun tx -> ...)` opens a single-connection transaction and cleans up before returning to the prompt.

For scripted checks and CI probes, pass `--eval`:

```bash
camavel tinker --eval 'Starter_app.Domain.Posts.Post_title.of_string "Hello"' --json
```

## Formatted code generators (`camavel make:*`)

Every `make:*` generator emits both `.mli` and `.ml` files (or SQL files for `make:migration`) formatted with `ocamlformat`:

```bash
camavel make:controller Comments --resource
camavel make:controller Comments --html
camavel make:request StoreComment
camavel make:model Comment --migration
camavel make:job SendCommentDigest --queue mail
camavel make:policy Comment
camavel make:mail CommentDigest
camavel make:migration add_comment_body --sqlite-override
```

Generators refuse to overwrite existing files unless you pass `--force`.

## Background queue workers and dead-letter replay (`camavel queue:*`)

Run concurrent, lease-fenced queue workers directly against PostgreSQL 16 or SQLite 3 without introducing Redis or RabbitMQ:

```bash
camavel queue:work --queues default,mail --concurrency 4
camavel queue:work --once --json
camavel queue:work --no-listen --poll-interval-ms 500
camavel queue:failed --queue default --limit 20 --json
camavel queue:retry 7 --json
camavel queue:retry --all --queue mail --json
```

A one-shot worker reports a database claim or completion failure as an error. Long-running workers log the failure and continue polling. If completion failed, the job remains eligible for recovery after its lease expires. Each claim has a distinct owner in `jobs.leased_by`. Worker events still report the configured worker ID. Custom workers using `Jobs.claim_next` directly should supply a unique owner per claim and reuse it for renewal and finalization.

When `SIGTERM` or `SIGINT` arrives, `camavel queue:work` forwards the signal to the application worker process, stops claiming new jobs immediately, waits up to `--drain-timeout-s` for active handlers to complete, and releases leases cleanly with decremented `attempts` if a slow handler exceeds the drain budget.

## Task scheduler (`camavel schedule:*`)

A task waiting for capacity gets its full overlap lease at dispatch. The scheduler renews the lease while the task runs. Lease errors count as failures, and a competing claim counts as an overlap skip.

`schedule:work` starts each minute's tasks on time, even when a task from an earlier minute is still running. All ticks share the `--max-concurrency` limit. A task registered with `Without_overlapping` is reported as `skipped_overlapping` while an earlier run is still running or waiting. A task that allows overlaps can run several times at once, so make sure that it is safe to do so.

Inspect, evaluate, or continuously run cron-scheduled inline tasks and recurring background jobs with compare-and-set overlap leases (`scheduler_leases`) and PostgreSQL advisory-lock fast paths:

```bash
camavel schedule:list --json
camavel schedule:run --now 2026-12-06T12:00:00Z --json
camavel schedule:work --poll-interval-ms 1000 --drain-timeout 30.0
```

`camavel schedule:work` evaluates each UTC minute slot at most once per process, stops starting new ticks immediately on `SIGTERM` via `Camavel.Shutdown`, and waits up to `--drain-timeout` for active tasks to settle before exiting with code `0`.

A cron step starts at the first value in its range. A step larger than the range selects that first value only.

## Bundled agent skills verification (`camavel skills:check`)

Starter projects ship six concise coding-agent skill manuals under `.agents/skills/` covering `env-and-tx`, `contracts-and-ts`, `migrations-and-schema`, `models-and-queries`, `routes-and-pages`, and `testing-and-cli`.

```bash
camavel skills:check --json
```

`skills:check` validates frontmatter, line budgets, editorial rules, and compiles every fenced `ocaml` (and `ocaml compile-fail`) snippet against `_build/default/` using `ocamlc.opt -stop-after typing`. It compiles `mlx` snippets only in Melange applications and `tsx` snippets only in React applications. Pass `--include-docs` to check `docs/` alongside the bundled skills.

## Documentation builds, `odoc` sync, version snapshots, and multi-surface snippet CI

Camavel publishes both prose manuals (VitePress) and unified `odoc` HTML API documentation under `/api/`, alongside frozen minor-version snapshots under `docs/v0.3/`:

```bash
ODOC_WARN_ERROR=true dune build @install @doc
OCAMLPATH="$PWD/_build/install/default/lib" ODOC_WARN_ERROR=true \
  dune build --workspace "$PWD/dune-workspace.drivers" --root drivers @doc
npm --prefix docs run sync:odoc -- --json
npm --prefix docs run snapshot -- --version v0.3 --check --json
DOCS_ORIGIN=https://georgebuilds.github.io npm --prefix docs run build
npm --prefix docs run verify:dist
npm --prefix docs run verify:snippets -- --json
node docs/scripts/selftest-doc-tooling.mjs --json
```

Supported compiler-checked Markdown fence annotations in `docs/`:

- `ocaml check` and `ocaml check compile-fail`: typechecked via `ocamlc.opt -c -stop-after typing` against `_build/default/**/.objs/byte`.
- `ts check` (or `typescript check`) and `vue check`: typechecked in one isolated `$TMPDIR` batch via `starter/node_modules/.bin/vue-tsc --noEmit` against generated `starter/resources/js/generated/` contracts and `@inertiajs/vue3`.
- `ocaml melange-check` and `mlx check`: typechecked via `melc --mel-stop-after-cmj` (with `mlx-pp`, `melange.ppx`, and `reason-react-ppx` for `.mlx` JSX) against `_build/default/**/.objs/melange`.

When cutting or refreshing a minor-version manual snapshot, run `npm --prefix docs run snapshot -- --version v0.3` to freeze prose pages, `docs/v0.3/snapshot-data.json`, and `docs/.vitepress/versions.json` deterministically.
