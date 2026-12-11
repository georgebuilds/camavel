---
title: camavel CLI
description: "Complete 32-command camavel CLI reference, production config:check (with --tls-min-days) and healthcheck probes, queue workers and failed_jobs replay, durable workflow:* inspection and control, task scheduler commands, make:* generators, migrations 0001..0008, skills:check --include-docs, deterministic schemaVersion 1 JSON envelopes, and exit codes 0 through 5."
---

# `camavel` CLI

The `camavel` binary exposes 32 subcommands with consistent human-readable output, machine-readable `--json` envelopes on `stdout`, diagnostics on `stderr`, and semantic exit codes `0` through `5`.

## JSON envelope contract (`--json`)

Every subcommand supports `--json` and emits one deterministic JSON object on `stdout`:

```json
{
  "schemaVersion": 1,
  "ok": true,
  "command": "version",
  "data": {
    "name": "camavel",
    "version": "0.1.0",
    "ocaml": "5.5.2",
    "tagline": "An MIT-licensed, Laravel-inspired full-stack web framework for OCaml."
  },
  "errors": []
}
```

When a command fails, `ok` is `false` and `errors` contains structured `{ "code", "message", "details" }` objects.

## Exit codes (`Camavel_cli.Exit_code`)

| Code | Variant | Meaning |
| --- | --- | --- |
| `0` | `Ok` | Command succeeded |
| `1` | `Validation_failed` | Check, validation, contract drift, skills/docs snippet finding, or non-empty target directory failure |
| `2` | `Usage_error` | Invalid CLI flags, unknown subcommand, or invalid package slug |
| `3` | `Config_error` | Missing or invalid `.env` / environment configuration (`DATABASE_URL`, `APP_KEY`) |
| `4` | `Runtime_io_error` | Database connection failure, lock timeout, blocked `failed_nontx`, or filesystem I/O failure |
| `5` | `Drift_or_query_mismatch` | Schema drift (`migrate:check-drift`), migration checksum tamper, or `db:check` query mismatch |

## All 32 subcommands

### Project, diagnostics, preflight, and dev loop

| Command | Synopsis | Key flags |
| --- | --- | --- |
| `camavel version` | Display framework and OCaml target version | `--json` |
| `camavel doctor` | Verify OCaml, Dune, `ocamlformat`, Node, TypeScript (`tsc`), Melange (`melc`, `mlx-pp`), and native C libraries | `--require-postgres`, `--json` |
| `camavel config:check` | Verify production `APP_KEY` entropy, HTTPS `APP_URL`, PostgreSQL `DATABASE_URL`, Vite manifest and asset files, bounded `TRUSTED_PROXIES` CIDRs, driver guards, and optional TLS PEM preflight (exits `0`, `2`, or `3`) | `--env <development\|test\|production>`, `--dotenv <path>`, `--public-dir <dir>`, `--tls-min-days <days>`, `--allow-chaos-probes`, `--json` |
| `camavel healthcheck` | Perform bounded HTTP/1.1 `GET /healthz` or `/readyz` probe for container `HEALTHCHECK` without `curl` or `wget` (exits `0` on `200`, `1` on non-`200`, `2` on invalid flags/URL, `4` on I/O or timeout) | `--probe <liveness\|readiness>`, `--url <http-url>`, `--timeout-ms <ms>`, `--json` |
| `camavel new <dir>` | Scaffold a new Camavel project (Vue 3 + TypeScript by default, TypeScript React `.tsx` with `--react`, or Melange + `reason-react` `.mlx` with `--melange`; passing both `--react` and `--melange` exits `2` with `conflicting_frontend_flags`). The default demo emits migrations `0001..0008` and 6 `.agents/skills/` guides; `--minimal` instead emits framework migrations `0001..0005`, auth pages, a localized clean home, and no demo blog, blog-specific agent guides, or team settings. Both modes include standalone Docker/Caddy production templates and package-only `vendor/camavel/` isolation when `--framework-path <dir>` is passed (defaults to SQLite 3; invalid framework paths exit `2` with `invalid_framework_path`) | `--name <slug>`, `--react`, `--melange`, `--minimal`, `--db sqlite\|postgres`, `--framework-path <dir>`, `--force`, `--json` |
| `camavel dev` | Run port-holding hot-reload supervisor (`Dev_supervisor`) and Vite 6 (default ports `18350` for Vue 3, `18351` for Melange, `18352` for TypeScript React), watching both `bin/main.bc` and `@melange` in one Dune RPC daemon on Melange apps (with dev-only `/_dev/mail` inbox) | `--host`, `--port` / `-p`, `--mode proxy-unix-fd\|direct-fd`, `--worker-target`, `--socket-dir`, `--drain-timeout`, `--ready-timeout`, `--swap-park-timeout`, `--no-vite`, `--vite-port`, `--json-events`, `--root`, `--json` |
| `camavel tinker` | Open `dune utop` preloaded with `Dev.with_env` and `Dev.with_tx`, or evaluate an expression | `--eval <expr>`, `--root <dir>`, `--json` |
| `camavel skills:check` | Compile-check `.agents/skills/*/SKILL.md` OCaml, `mlx`, and `tsx` snippets and optional `docs/` `ocaml check`, `ocaml check compile-fail`, `mlx check`, and `tsx check` snippets | `--root <dir>`, `--include-docs`, `--docs-dir <dir>`, `--min-doc-snippets <n>`, `--min-doc-compile-fail <n>`, `--json` |

### Database and migrations (`0001..0008`)

| Command | Synopsis | Key flags |
| --- | --- | --- |
| `camavel migrate` | Apply pending SQL migrations (`0001..0008` in the starter) or resolve `failed_nontx` state | `--database-url <uri>`, `--migrations-dir <dir>`, `--lock-timeout-ms <ms>`, `--schema <name>`, `--resolve-failed-nontx <ver>`, `--mark-applied`, `--delete-record`, `--json` |
| `camavel migrate:status` | List applied, pending, checksum-mismatched, and `failed_nontx` migrations | `--database-url <uri>`, `--migrations-dir <dir>`, `--lock-timeout-ms <ms>`, `--schema <name>`, `--json` |
| `camavel migrate:pretend` | Preview SQL statements without executing them | `--dialect postgres\|sqlite`, `--migrations-dir <dir>`, `--only-pending`, `--database-url <uri>`, `--schema <name>`, `--json` |
| `camavel migrate:check-drift` | Compare live SQLite 3 or PostgreSQL 16 catalog against a fresh migration replay | `--database-url <uri>`, `--migrations-dir <dir>`, `--postgres-parity-url <uri>`, `--skip-dialect-parity`, `--lock-timeout-ms <ms>`, `--schema <name>`, `--json` |
| `camavel db:check` | Prepare every `Query_registry` statement against live PostgreSQL 16 (`libpq`) | `--database-url <uri>`, `--sqlite-url <uri>`, `--app-bin <path>`, `--json` |

### Routing and contracts

| Command | Synopsis | Key flags |
| --- | --- | --- |
| `camavel route:list` | List registered HTTP routes, methods, groups (`web`, `api`), access tiers (`public`, `authenticated`, `verified`), and params (dev-only `/_dev/mail` mounts outside production) | `--group web\|api`, `--app-bin <path>`, `--json` |
| `camavel contract:generate` | Introspect the compiled application binary (`dune build bin/main.exe`) to generate or check TypeScript contracts (`scalars.ts`, `patch.ts`, `types.ts`, `routes.ts`, `manifest.json`) and custom fixtures on Vue 3 (`--target vue`) and TypeScript React (`--target react`) apps, or report `status: "melange_direct"` on Melange apps | `--target vue\|react`, `--out` / `-o <dir>`, `--fixtures-dir <dir>`, `--check`, `--app-bin <path>`, `--json` |

### Queue workers and dead letters

| Command | Synopsis | Key flags |
| --- | --- | --- |
| `camavel queue:work` | Run concurrent, lease-fenced background workers with dedicated PostgreSQL `LISTEN` wakeup and direct `Unix.execve` `SIGTERM` draining (`CAMAVEL_APP_BIN` supported outside Dune checkouts) | `--queues` / `--queue <csv>`, `--concurrency <n>`, `--once`, `--max-jobs <n>`, `--poll-interval-ms <ms>`, `--lease-s` / `--lease-seconds <sec>`, `--drain-timeout-s` / `--drain-timeout <sec>`, `--worker-id <id>`, `--no-listen`, `--ready-file <path>`, `--database-url <uri>`, `--app-bin <path>`, `--json` |
| `camavel queue:failed` | Inspect archived dead-letter rows in `failed_jobs` ordered by `failed_at DESC, id DESC` | `--queue <name>`, `--limit <n>`, `--database-url <uri>`, `--json` |
| `camavel queue:retry (<id> \| --all)` | Replay one failed job by ID or all matching rows back into `jobs` (`attempts = 0`) and emit PostgreSQL `NOTIFY` | `--all`, `--queue <name>`, `--max-attempts <n>`, `--database-url <uri>`, `--json` |

### Durable workflows (`camavel workflow:*`)

| Command | Synopsis | Key flags |
| --- | --- | --- |
| `camavel workflow:list` | List durable workflow runs filtered by status or workflow name | `--status <status>`, `--name <workflow>`, `--limit <n>`, `--database-url <uri>`, `--json` |
| `camavel workflow:inspect <run-id>` | Show workflow run state, redacted memoized step history, compensation status, and buffered events | `--database-url <uri>`, `--json` |
| `camavel workflow:retry <run-id>` | Re-enqueue a failed workflow run for another execution pass | `--database-url <uri>`, `--json` |
| `camavel workflow:cancel <run-id>` | Request graceful workflow cancellation and reverse-order saga compensation | `--reason <text>`, `--database-url <uri>`, `--json` |

### Task scheduler (`camavel schedule:*`)

| Command | Synopsis | Key flags |
| --- | --- | --- |
| `camavel schedule:list` | List registered cron tasks, timezones, overlap policies, and next due UTC timestamps | `--now <ISO8601>`, `--app-bin <path>`, `--json` |
| `camavel schedule:run` | Evaluate and execute one minute-aligned scheduler tick with overlap lease coordination | `--now <ISO8601>`, `--max-concurrency <n>`, `--database-url <uri>`, `--app-bin <path>`, `--json` |
| `camavel schedule:work` | Run the continuous minute-aligned scheduler daemon with graceful `SIGTERM` drain | `--poll-interval-ms <ms>`, `--drain-timeout <sec>`, `--max-concurrency <n>`, `--database-url <uri>`, `--ready-file <path>`, `--app-bin <path>`, `--json` |

### Code generators (`make:*`)

| Command | Synopsis | Key flags |
| --- | --- | --- |
| `camavel make:migration <name>` | Generate a new SQL migration file (`--sqlite-override` for dialect companion) | `--migrations-dir <dir>`, `--nontx`, `--sqlite-override`, `--postgres-override`, `--sequential`, `--json` |
| `camavel make:controller <Name>` | Generate formatted `.mli`/`.ml` HTTP controller | `--resource`, `--html`, `--root <dir>`, `--force`, `--json` |
| `camavel make:request <Name>` | Generate formatted `.mli`/`.ml` applicative `Camavel.Validation.Syntax` + `Camavel.Form_request` validator | `--root <dir>`, `--force`, `--json` |
| `camavel make:model <Name>` | Generate formatted `.mli`/`.ml` model module | `--migration`, `--root <dir>`, `--force`, `--json` |
| `camavel make:job <Name>` | Generate formatted `.mli`/`.ml` background job module | `--queue <name>`, `--root <dir>`, `--force`, `--json` |
| `camavel make:policy <Name>` | Generate formatted `.mli`/`.ml` pure `Camavel.Gate.decision` policy module | `--root <dir>`, `--force`, `--json` |
| `camavel make:mail <Name>` | Generate formatted `.mli`/`.ml` dual-body `'a Camavel.Mail.Mailable.t` module | `--root <dir>`, `--force`, `--json` |

## Unified skill and documentation snippet checking

Run `camavel skills:check --json` inside any scaffolded project to validate all six `.agents/skills/*/SKILL.md` guides (YAML frontmatter, `<= 160` line cap, editorial hygiene, `ocamlc.opt -stop-after typing` compilation for OCaml fences, `mlx-pp` + `reason-react-ppx` + `melc` typechecking for `mlx` fences, and `tsc --noEmit` typechecking for `tsx` fences when `@inertiajs/react` is installed).

Inside the Camavel repository, pass `--include-docs` to also verify every `ocaml check`, `ocaml check compile-fail` (including `(* expect-error: ... *)` diagnostic assertions), `mlx check`, and `tsx check` fence across `docs/` (reporting `snippetsChecked`, `mlxSnippetsChecked`, and `tsxSnippetsChecked`):

```bash
dune exec camavel -- skills:check --include-docs --json
```
