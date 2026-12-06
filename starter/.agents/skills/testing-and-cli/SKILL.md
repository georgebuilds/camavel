---
name: testing-and-cli
description: Use when writing Camavel_test feature, mock, or database tests, or using camavel dev, tinker, doctor, make:*, and skills:check.
---

# Testing and CLI

## Test harnesses (`Camavel_test`)
- Exercise HTTP, CSRF, Inertia v3, and HTMX flows in-process with `Camavel_test.Test_client` (automatic cookie jar, `XSRF-TOKEN` propagation, and `parse_inertia_page`).
- Use `Camavel_test.Env_mock.with_mock_env` for deterministic clocks and in-memory `Mail.Fake` / `Storage.Fake` services.
- Run database tests on both SQLite 3 WAL and PostgreSQL 16 with `Camavel_test.Db_harness.dual_dialect_cases`, and prevent N+1 regressions with `Camavel_test.Query_counter.with_max_queries`.

```ocaml
let assert_health_and_query_budget (handler : Camavel_http.Middleware.handler) =
  Eio_main.run @@ fun _stdenv ->
  Eio.Switch.run @@ fun sw ->
  let client = Camavel_test.Test_client.make ~sw handler in
  let resp =
    Camavel_test.Query_counter.with_max_queries ~label:"healthz" ~max:0
      (fun () -> Camavel_test.Test_client.get client "/healthz")
  in
  Camavel_test.Test_client.assert_status 200 resp
```

## Daily CLI workflow (`camavel`)
- Verify the local toolchain and macOS Homebrew C paths with `camavel doctor --json`.
- Run supervised live reloads and Vite HMR together with `camavel dev` (or `camavel dev --no-vite` for backend-only loops).
- Explore pure domain modules offline or run transaction-scoped queries with `camavel tinker` (preloading `Dev.with_env` and `Dev.with_tx`) or `camavel tinker --eval '<expr>' --json`.
- Scaffold formatted `.mli`/`.ml` pairs with `camavel make:controller`, `make:request`, `make:model`, `make:job`, `make:policy`, `make:mail`, and `make:migration`.
- Compile-check all fenced OCaml snippets in `.agents/skills/` with `camavel skills:check --json`.
