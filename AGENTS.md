# Documentation

Keep the affected pages in `docs/` up to date in the same change whenever you change documented setup, toolchain pins, runnable commands, or user-facing behavior. From the repository root, install the docs dependencies with `npm --prefix docs ci` and verify with `npm --prefix docs run build && npm --prefix docs run verify:dist`.

Update affected concepts in the [Camavel Knowledge Bundle](docs/knowledge/index.md) and validate them with `knp --root docs/knowledge validate --strict --check-links-from AGENTS.md`.

## Unified `odoc` API reference, minor-version snapshots, and compiled snippets

- Build API docs with `ODOC_WARN_ERROR=true dune build @install @doc` and `OCAMLPATH="$PWD/_build/install/default/lib" ODOC_WARN_ERROR=true dune build --workspace "$PWD/dune-workspace.drivers" --root drivers @doc`, then stage them into gitignored `docs/public/api/` with `npm --prefix docs run sync:odoc` (also run automatically by `npm --prefix docs run build`).
- Manage frozen minor-version prose snapshots with `npm --prefix docs run snapshot -- --version v0.2` and verify snapshot integrity in CI with `npm --prefix docs run snapshot -- --version v0.2 --check --json`.
- Typecheck all documented code fences across server OCaml (`ocaml check`, `ocaml check compile-fail`), TypeScript and Vue 3 (`ts check`, `typescript check`, `vue check`), and Melange/React (`ocaml melange-check`, `mlx check`) using `npm --prefix docs run verify:snippets -- --json`, and verify line-accurate failure reporting with `node docs/scripts/selftest-doc-tooling.mjs --json`.

## Sanctum API tokens

`packages/camavel_sanctum` is an optional add-on, so do not add it to `camavel`, `camavel_test`, or `camavel_cli` dependencies. Token routes must be declared through `Camavel_sanctum.Middleware.requires` and mounted with `Camavel_sanctum.Middleware.token_scope`; a bare `Router.entry` must not typecheck there. The starter's `0009_create_personal_access_tokens*` migration files are a copy of `Store.Migration.postgres_sql` and `sqlite_sql`, and `starter/test/feature/test_sanctum_auth.ml` fails if the copy drifts.

Run package and starter token tests on SQLite 3 and PostgreSQL 16 with `TEST_DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/postgres opam exec -- dune runtest packages/camavel_sanctum starter/test/feature --force`, and keep the compile-fail proof in `starter/test/security/route_policy_compile_fail.t` passing when `requires` or `token_scope` changes.

The `camavel_sanctum` package installs the standalone `camavel-sanctum` executable with `token:create`, `token:list`, `token:show`, `token:revoke`, `token:revoke-user`, and `token:prune`. Keep its CLI modules out of the server libraries. Creation prints the secret once on stdout. All other commands and errors must keep it out of their output. `starter/test/feature/test_sanctum_operator.ml` exercises the installed entry point with isolated SQLite and PostgreSQL fixtures.

## Facture Stripe billing

See [Camavel Facture billing add-on](docs/knowledge/camavel-facture.md) for the full design invariants. `packages/camavel_facture` is an optional add-on, so do not add it to `camavel`, `camavel_test`, or `camavel_cli` dependencies. Keep `Camavel_facture.Store.ensure_registered ()` strictly opt-in so applications without billing tables still pass `camavel db:check`. Billing routes must be declared through `Camavel_facture.Middleware.requires` and mounted with `Camavel_facture.Middleware.billing_scope`; a bare `Router.entry` must not typecheck there.

Run package and starter billing tests on SQLite 3 and PostgreSQL 16 with `TEST_DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/postgres opam exec -- dune runtest packages/camavel_facture starter/test/feature --force`.

The `camavel_facture` package installs the standalone `camavel-facture` executable with `config:check`, `customer:reconcile`, `webhook:status`, `prune`, and `privacy:unlink`. Keep its CLI modules out of the server libraries, and keep Stripe secret keys, webhook secrets, and raw `Authorization` headers out of stdout, stderr, logs, and errors. `starter/test/feature/test_facture_operator.ml` exercises the installed entry point with isolated SQLite and PostgreSQL fixtures.
