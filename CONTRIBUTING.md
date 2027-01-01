# Contributing to Camavel

Thank you for your interest in contributing to Camavel.

## Toolchain

This repository pins:

- OCaml `5.5.2` and Dune `3.25.0` (locked in `camavel.opam.locked`, `drivers/s3/camavel_driver_s3.opam.locked`, and `drivers/smtp/camavel_driver_smtp.opam.locked`)
- `ocamlformat` `0.30.0` (configured via `.ocamlformat`) and `odoc` `3.2.2` (scoped to `:with-doc`)
- Melange `7.0.1-55`, `mlx` `0.12`, `reason-react` `0.17.0`, and `reason-react-ppx` `0.17.0`
- Node `22.12.0+` and npm
- Native `libpq`, `sqlite3` (`>= 3.35.0`), `libargon2`, and `libffi` headers and shared libraries
- SQLite `3.35+` (zero-Docker default) and PostgreSQL `16+` (optional for local SQLite tests; required for the full PostgreSQL integration suite and `camavel db:check`)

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

Declare a test that binds or connects to a loopback address with `Loopback_case.test_case` instead of `Alcotest.test_case`. The case is then skipped where a package build sandbox denies IP sockets, such as opam's on macOS. Do not resolve `localhost` in a test, because some build environments cannot: use the loopback address, or `Eio_mock.Net` when the name matters. Drivers are released separately, so each one keeps a copy of `packages/test_support/loopback_case.ml`.

Run live integration tests, migration drift checks, and `db:check` with PostgreSQL 16 or 19 running on `DATABASE_URL`:

```bash
DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/camavel_test \
TEST_DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/camavel_test \
  dune runtest
dune exec camavel -- db:check --json
dune exec camavel -- migrate:check-drift --json
```

Verify contracts, starter frontends, starter skills, opam matrix and lockfile parity, dependency licenses, driver overlays, and docs:

```bash
dune exec camavel -- contract:generate --check --json
dune exec camavel -- skills:check --include-docs --json
npm --prefix starter ci && npm --prefix starter run typecheck && npm --prefix starter run build
npm --prefix starter-melange ci && npm --prefix starter-melange run build
opam lint --strict --warnings=@1..99 camavel*.opam drivers/s3/camavel_driver_s3.opam drivers/smtp/camavel_driver_smtp.opam
python3 scripts/check-opam-matrix.py --selftest
python3 scripts/check-opam-matrix.py --json
dune runtest packages/camavel_inertia packages/camavel_inertia_melange
node scripts/verify-inertia-fixtures.mjs --selftest --json
node scripts/verify-inertia-fixtures.mjs --json
python3 scripts/verify-opam-release.py --selftest --json
python3 scripts/verify-opam-release.py --out-dir /tmp/camavel-opam-dryrun --lint-warnings=+all --json
python3 scripts/audit-licenses.py --mode minimum --package camavel_cli --dune-dir . --json
OCAMLPATH="$PWD/_build/install/default/lib" dune build --profile ci --workspace "$PWD/dune-workspace.s3" --root drivers/s3 @all @install @runtest @check @fmt
OCAMLPATH="$PWD/_build/install/default/lib" dune build --profile ci --workspace "$PWD/dune-workspace.drivers" --root drivers @all @install @runtest @check @fmt
node scripts/oauth-browser-smoke.mjs  # after the drivers build; needs Playwright on NODE_PATH
python3 scripts/audit-licenses.py --mode drivers-overlay --package camavel_driver_s3,camavel_driver_smtp --dune-dir drivers --json
ODOC_WARN_ERROR=true dune build @install @doc
OCAMLPATH="$PWD/_build/install/default/lib" ODOC_WARN_ERROR=true dune build --workspace "$PWD/dune-workspace.drivers" --root drivers @doc
npm --prefix docs ci
npm --prefix docs run sync:odoc -- --json
npm --prefix docs run snapshot -- --version v0.4 --check --json
DOCS_ORIGIN=https://georgebuilds.github.io npm --prefix docs run build && npm --prefix docs run verify:dist
node docs/scripts/selftest-doc-tooling.mjs --json
npm --prefix docs run verify:snippets -- --json
```

## Documentation snapshots and compiled snippet fences

- Run `npm --prefix docs run sync:odoc` after `ODOC_WARN_ERROR=true dune build @doc` to stage themed `odoc` HTML pages and `manifest.json` into gitignored `docs/public/api/`.
- Freeze minor-version prose snapshots under `docs/v0.4/` with `npm --prefix docs run snapshot -- --version v0.4`, and check for drift with `npm --prefix docs run snapshot -- --version v0.4 --check --json`.
- Tag verifiable code blocks in `docs/` with `ocaml check`, `ocaml check compile-fail`, `ts check`, `vue check`, `ocaml melange-check`, or `mlx check`. `npm --prefix docs run verify:snippets` compiles all three surfaces in isolated `$TMPDIR` workspaces without mutating `starter/` and reports exact 1-based Markdown file and line diagnostics.

## Opam packaging, lockfile parity, and `.mli` baseline workflow

- Do not edit generated `*.opam` files by hand. Edit `dune-project`, `drivers/s3/dune-project`, or `drivers/smtp/dune-project`, then promote all eighteen manifests with `dune build @install --auto-promote` (default workspace) and `OCAMLPATH="$PWD/_build/install/default/lib" dune build --workspace "$PWD/dune-workspace.drivers" --root drivers @install --auto-promote`.
- Every external dependency across all eighteen `.opam` manifests must declare explicit lower and upper SemVer bounds (or an exact pin for `ocamlformat`), and every internal `camavel*` dependency must use `(= :version)`.
- Keep `camavel.opam.locked`, `drivers/s3/camavel_driver_s3.opam.locked`, `drivers/smtp/camavel_driver_smtp.opam.locked`, `drivers/redis/camavel_driver_redis.opam.locked`, `drivers/oauth/camavel_driver_oauth.opam.locked`, and `drivers/tls/camavel_driver_tls.opam.locked` at exact version parity across every shared package (`scripts/check-opam-matrix.py --only lockfiles`).
- When intentionally adding or changing public `.mli` declarations, refresh `docs/reference/opam-manifest.json` with `python3 scripts/check-opam-matrix.py --write-baseline` and record the change in `CHANGELOG.md`. See `docs/reference/compatibility.md` and `docs/guide/upgrading.md` for full upgrade policies.

## Architectural guardrails

- Keep default `dune-project` and `camavel.opam.locked` MIT-compatible and free of `dream`, `lwt`, OpenSSL (`ssl` / `eio-ssl`), and cloud SDKs (optional drivers live behind `dune-workspace.s3`).
- Every public library module under `packages/camavel*/` must define an explicit `.mli` interface (`-w +70 -warn-error +70`).
- Do not modify existing numbered SQL migrations in `starter/database/migrations/`; append new ordered migrations with matching `.sqlite.sql` companions when schema changes are needed.

## License

By contributing, you agree that your contributions will be licensed under the MIT License (see [LICENSE](LICENSE)).
