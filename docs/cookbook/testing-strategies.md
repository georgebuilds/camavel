---
title: Choose a testing strategy
description: "Choose between pure Alcotest and QCheck2 unit tests, Env_mock fakes, in-process Test_client feature tests, and dual-dialect SQLite 3 + PostgreSQL 16 Db_harness suites."
---

# Recipe: Choose a testing strategy

Camavel provides four testing layers through `camavel_test` so you can keep feedback fast without sacrificing real database or HTTP coverage.

## Testing decision matrix

| Layer | Tooling | Needs DB or sockets? | Best for |
| --- | --- | --- | --- |
| Pure unit & property | `Alcotest` + `QCheck2` | No | Smart types, `Patch.t`, `Post_policy` / `Attachment_policy`, `Mime_sniff`, `Mail.Header`, HTML escaping, `Contract.t` roundtrips |
| Deterministic mocks | `Camavel_test.Env_mock`, `Storage.Fake`, `Mail.Fake` + `Mail_assertions` | No | Clocks, fault-injected upload rollback, dual-body mail assertions, config validation |
| In-process HTTP feature | `Camavel_test.Test_client` + `Auth_harness` (`fast_password_cost`, `acting_as`, `post_multipart`) | SQLite in-memory or file | Login/reset throttling, CSRF `419`, Inertia v3 `303`/`409`/flash, streaming uploads, `/_dev/mail` production `404`, HTMX partials |
| Dual-dialect DB suite | `Camavel_test.Db_harness` + `Query_counter` | SQLite 3 WAL + optional PG 16 | Migrations `0001..0007`, transactions, `savepoint_on_unique_field`, `Patch_sql` `409` locks, N+1 budgets, cancellation |

## In-process HTTP feature test with query budget

`Camavel_test.Test_client` drives your `Camavel_http.Middleware.handler` directly in memory, tracking cookies and `XSRF-TOKEN` headers automatically:

```ocaml check
let assert_healthz_fast_and_db_free (handler : Camavel_http.Middleware.handler) =
  Eio_main.run @@ fun _stdenv ->
  Eio.Switch.run @@ fun sw ->
  let client = Camavel_test.Test_client.make ~sw handler in
  let resp =
    Camavel_test.Query_counter.with_max_queries ~label:"healthz" ~max:0
      (fun () -> Camavel_test.Test_client.get client "/healthz")
  in
  Camavel_test.Test_client.assert_status 200 resp
```

## Running zero-Docker vs. full PostgreSQL 16 suites

Run the zero-Docker SQLite 3 + unit + cram suite anywhere:

```bash
dune runtest
```

Run the exact same dual-dialect suites against PostgreSQL 16 as well:

```bash
DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/camavel_test \
TEST_DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/camavel_test \
  dune runtest
```
