# Documentation

Keep the affected pages in `docs/` up to date in the same change whenever you change documented setup, toolchain pins, runnable commands, or user-facing behavior. From the repository root, install the docs dependencies with `npm --prefix docs ci` and verify with `npm --prefix docs run build && npm --prefix docs run verify:dist`.

## Unified `odoc` API reference, minor-version snapshots, and compiled snippets

- Build API docs with `ODOC_WARN_ERROR=true dune build @install @doc` and `OCAMLPATH="$PWD/_build/install/default/lib" ODOC_WARN_ERROR=true dune build --workspace "$PWD/dune-workspace.drivers" --root drivers @doc`, then stage them into gitignored `docs/public/api/` with `npm --prefix docs run sync:odoc` (also run automatically by `npm --prefix docs run build`).
- Manage frozen minor-version prose snapshots with `npm --prefix docs run snapshot -- --version v0.1` and verify snapshot integrity in CI with `npm --prefix docs run snapshot -- --version v0.1 --check --json`.
- Typecheck all documented code fences across server OCaml (`ocaml check`, `ocaml check compile-fail`), TypeScript and Vue 3 (`ts check`, `typescript check`, `vue check`), and Melange/React (`ocaml melange-check`, `mlx check`) using `npm --prefix docs run verify:snippets -- --json`, and verify line-accurate failure reporting with `node docs/scripts/selftest-doc-tooling.mjs --json`.
