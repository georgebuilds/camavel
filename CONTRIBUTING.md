# Contributing to Camavel

Thank you for your interest in contributing to Camavel.

## Toolchain

This repository pins:

- OCaml `5.5.2` and Dune `3.25.0` (locked in `camavel.opam.locked`)
- `ocamlformat` `0.30.0` (configured via `.ocamlformat`)
- Melange `7.0.1-55` (for dual-mode `camavel_shared` and `starter/shared/`)
- Node `22+` and npm
- Native `libpq`, `sqlite3`, `libargon2`, and `libffi` headers and shared libraries
- SQLite `3` (zero-Docker default) and PostgreSQL `16` (optional for local SQLite tests; required for the full PostgreSQL integration suite and `camavel db:check`)

## Pull request workflow

1. Branch from `main` using a descriptive branch name (for example `feat/...`, `fix/...`, or `docs/...`).
2. Keep pull requests focused and small. `main` merges via squash commits after all required CI checks pass.
3. Follow the repository's gitmoji commit and PR title style (leading emoji plus lowercase imperative summary, for example `✨ add ...`, `🐛 fix ...`, `🔧 update ...`, `📝 document ...`). Do not include em-dashes (`U+2014`), horizontal bars (`U+2015`), or AI/agent attribution trailers.
4. Update the affected pages under `docs/` in the same PR whenever setup, toolchain pins, runnable commands, or user-facing behavior change.

## Local verification

Build all default packages, Melange targets, `.mli` interface checks, and formatting checks:

```bash
dune build --profile ci @all @melange @check @fmt
```

Run the zero-Docker test suite (unit, property, cram CLI, and SQLite 3 WAL parity tests):

```bash
dune runtest
```

Run live PostgreSQL 16 integration, migration drift, and `db:check` verification (with PostgreSQL 16 running on `DATABASE_URL`):

```bash
DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/camavel_test \
TEST_DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/camavel_test \
  dune runtest
dune exec camavel -- db:check --json
dune exec camavel -- migrate:check-drift --json
```

Verify contracts, starter frontend build, starter skills, dependency licenses, S3 overlay isolation, and docs:

```bash
dune exec camavel -- contract:generate --check --json
dune exec camavel -- skills:check --json
npm --prefix starter ci && npm --prefix starter run typecheck && npm --prefix starter run build
python3 scripts/audit-licenses.py --mode minimum --package camavel_cli --dune-dir . --json
dune build --workspace dune-workspace.s3 @all @runtest
python3 scripts/audit-licenses.py --mode s3-overlay --package camavel_driver_s3 --dune-dir drivers/s3 --workspace dune-workspace.s3 --json
DOCS_ORIGIN=https://georgebuilds.github.io npm --prefix docs ci && DOCS_ORIGIN=https://georgebuilds.github.io npm --prefix docs run build && npm --prefix docs run verify:dist && npm --prefix docs run verify:snippets
```

## Architectural guardrails

- Keep default `dune-project` and `camavel.opam.locked` MIT-compatible and free of `dream`, `lwt`, OpenSSL (`ssl` / `eio-ssl`), and cloud SDKs (optional drivers live behind `dune-workspace.s3`).
- Every public library module under `packages/camavel*/` must define an explicit `.mli` interface (`-w +70 -warn-error +70`).
- Do not modify existing numbered SQL migrations in `starter/database/migrations/`; append new ordered migrations with matching `.sqlite.sql` companions when schema changes are needed.

## License

By contributing, you agree that your contributions will be licensed under the MIT License (see [LICENSE](LICENSE)).
