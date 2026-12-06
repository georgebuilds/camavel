---
title: camavel CLI
description: "Complete 20-command camavel CLI reference, deterministic schemaVersion 1 JSON envelopes, and exit codes 0 through 5."
---

# `camavel` CLI

The `camavel` binary exposes 20 subcommands with consistent human-readable output, machine-readable `--json` envelopes on `stdout`, diagnostics on `stderr`, and semantic exit codes `0` through `5`.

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
| `1` | `Validation_failed` | Check, validation, contract drift, skills finding, or non-empty target directory failure |
| `2` | `Usage_error` | Invalid CLI flags, unknown subcommand, or invalid package slug |
| `3` | `Config_error` | Missing or invalid `.env` / environment configuration (`DATABASE_URL`, `APP_KEY`) |
| `4` | `Runtime_io_error` | Database connection failure, lock timeout, blocked `failed_nontx`, or filesystem I/O failure |
| `5` | `Drift_or_query_mismatch` | Schema drift (`migrate:check-drift`), migration checksum tamper, or `db:check` query mismatch |

## All 20 subcommands

### Project, diagnostics, and dev loop

| Command | Synopsis | Key flags |
| --- | --- | --- |
| `camavel version` | Display framework and OCaml target version | `--json` |
| `camavel doctor` | Verify OCaml, Dune, `ocamlformat`, Node, and native C libraries | `--require-postgres`, `--json` |
| `camavel new <dir>` | Scaffold a new Camavel project (defaults to SQLite 3) | `--name <slug>`, `--db sqlite\|postgres`, `--framework-path <dir>`, `--force`, `--json` |
| `camavel dev` | Run port-holding hot-reload supervisor (`Dev_supervisor`) and Vite 6 | `--host`, `--port` / `-p`, `--mode proxy-unix-fd\|direct-fd`, `--worker-target`, `--socket-dir`, `--drain-timeout`, `--ready-timeout`, `--swap-park-timeout`, `--no-vite`, `--vite-port`, `--json-events`, `--root`, `--json` |
| `camavel tinker` | Open `dune utop` preloaded with `Dev.with_env` and `Dev.with_tx`, or evaluate an expression | `--eval <expr>`, `--root <dir>`, `--json` |
| `camavel skills:check` | Compile-check bundled `.agents/skills/*/SKILL.md` OCaml snippets | `--root <dir>`, `--json` |

### Database and migrations

| Command | Synopsis | Key flags |
| --- | --- | --- |
| `camavel migrate` | Apply pending SQL migrations or resolve `failed_nontx` state | `--database-url <uri>`, `--migrations-dir <dir>`, `--lock-timeout-ms <ms>`, `--schema <name>`, `--resolve-failed-nontx <ver>`, `--mark-applied`, `--delete-record`, `--json` |
| `camavel migrate:status` | List applied, pending, checksum-mismatched, and `failed_nontx` migrations | `--database-url <uri>`, `--migrations-dir <dir>`, `--lock-timeout-ms <ms>`, `--schema <name>`, `--json` |
| `camavel migrate:pretend` | Preview SQL statements without executing them | `--dialect postgres\|sqlite`, `--migrations-dir <dir>`, `--only-pending`, `--database-url <uri>`, `--schema <name>`, `--json` |
| `camavel migrate:check-drift` | Compare live database catalog against a fresh migration replay | `--database-url <uri>`, `--migrations-dir <dir>`, `--postgres-parity-url <uri>`, `--skip-dialect-parity`, `--lock-timeout-ms <ms>`, `--schema <name>`, `--json` |
| `camavel db:check` | Prepare every `Query_registry` statement against live PostgreSQL 16 (`libpq`) | `--database-url <uri>`, `--sqlite-url <uri>`, `--app-bin <path>`, `--json` |

### Routing and contracts

| Command | Synopsis | Key flags |
| --- | --- | --- |
| `camavel route:list` | List registered HTTP routes, methods, groups, access tiers, and params | `--group web\|api`, `--app-bin <path>`, `--json` |
| `camavel contract:generate` | Generate or check TypeScript contracts, route helpers, and custom fixtures | `--out` / `-o <dir>`, `--fixtures-dir <dir>`, `--check`, `--app-bin <path>`, `--json` |

### Code generators (`make:*`)

| Command | Synopsis | Key flags |
| --- | --- | --- |
| `camavel make:migration <name>` | Generate a new SQL migration file | `--migrations-dir <dir>`, `--nontx`, `--sqlite-override`, `--postgres-override`, `--sequential`, `--json` |
| `camavel make:controller <Name>` | Generate formatted `.mli`/`.ml` HTTP controller | `--resource`, `--html`, `--root <dir>`, `--force`, `--json` |
| `camavel make:request <Name>` | Generate formatted `.mli`/`.ml` request validation module | `--root <dir>`, `--force`, `--json` |
| `camavel make:model <Name>` | Generate formatted `.mli`/`.ml` model module | `--migration`, `--root <dir>`, `--force`, `--json` |
| `camavel make:job <Name>` | Generate formatted `.mli`/`.ml` background job module | `--queue <name>`, `--root <dir>`, `--force`, `--json` |
| `camavel make:policy <Name>` | Generate formatted `.mli`/`.ml` pure policy module | `--root <dir>`, `--force`, `--json` |
| `camavel make:mail <Name>` | Generate formatted `.mli`/`.ml` mailable module | `--root <dir>`, `--force`, `--json` |
