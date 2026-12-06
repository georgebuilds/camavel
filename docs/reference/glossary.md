---
title: A-to-Z framework glossary
description: "Definitions and cross-links for Camavel's core modules, types, CLI commands, database helpers, and development supervisor terms."
---

# A-to-Z framework glossary

- **`Application` (`Camavel.Application`):** Lifecycle builder managing ordered resource acquisition and LIFO teardown via `with_resource`. See [Configuration and lifecycle](/guide/configuration-and-lifecycle).
- **`argon2_preload`:** Internal runtime preload guard inside `camavel` ensuring `libargon2.so.1` stays loaded under Ubuntu GNU `ld --as-needed`. See [Architecture and package layers](/concepts/architecture).
- **`Batch_loader` (`Camavel_db.Query.Batch_loader`):** Explicit batched relation loader that resolves foreign-key associations in one SQL query to prevent N+1 loops. See [N+1-free list queries](/cookbook/n-plus-one-free-queries).
- **`Camavel_html`:** Zero-PPX MIT HTML5 combinator and HTMX 2 library with automatic text/attribute escaping and `escape_json_for_script`. See [Frontend, Inertia, and views](/guide/frontend-and-views).
- **`Camavel_inertia`:** Client-agnostic Inertia v3 server protocol engine supporting `<script data-page="app">`, `303` coercion, `409` asset reload, top-level `flash`, error bags, and `$bigint` revival.
- **`camavel_driver_s3`:** Optional pure-OCaml AWS SigV4 storage driver isolated in `drivers/s3/` behind `dune-workspace.s3`. See [Packages and extensions](/guide/packages-and-extensions).
- **`Contract` (`Camavel_shared.Contract`):** Reified dual-mode wire schema driving Yojson codecs (`Contract_yojson`) and deterministic TypeScript generation (`Contract_ts`). See [Type-safe contracts and Patch](/concepts/type-safe-contracts).
- **`Contract_ts` (`Camavel_http.Contract_ts`):** Deterministic TypeScript and route helper emitter invoked by `camavel contract:generate`.
- **`Csrf` (`Camavel_http.Csrf`):** Cross-Site Request Forgery validator checking `_csrf`, `X-CSRF-Token` / `X-XSRF-TOKEN` via `Eqaf.equal`, and request `Origin`, returning HTTP `419` on mismatch.
- **`Database_url` (`Camavel_db.Database_url`):** Opaque PostgreSQL/SQLite URI wrapper that prints `<REDACTED>` credentials in formatters.
- **`db:check` (`camavel db:check`):** Live PostgreSQL 16 query verifier using `libpq` `PQprepare` and `PQdescribePrepared` over `Query_registry`.
- **`Dev_supervisor` (`Camavel_cli.Dev_supervisor`):** Port-holding hot-reload supervisor behind `camavel dev`, combining Dune RPC v1, `proxy-unix-fd` handoff, direct `ocamlrun` bytecode workers, Vite 6, and `500` compile overlays. See [Reloads and module boundaries](/concepts/reload-and-module-boundaries).
- **`Env` (`Camavel.Env.t`):** Explicit runtime capability record carrying `config`, Eio `clock`/`fs`/`net`/`executor_pool`, `db`, `mail`, `storage`, and `cache`.
- **`Patch` (`Camavel_shared.Patch.t`):** Tri-state partial update type (`Keep | Clear | Set of 'a`) distinguishing omitted JSON keys from explicit `null` clears.
- **`pg_bytecode_shim`:** Weak-symbol C shim in `camavel_db` fixing upstream `postgresql 5.4.0`'s 6-argument `PQsendQueryParams_stub_bc` bytecode ABI bug.
- **`Query_counter` (`Camavel_test.Query_counter`):** Test assertion helper (`with_max_queries`) locking upper SQL query counts per operation.
- **`Query_registry` (`Camavel_db.Query_registry`):** Registry of Caqti 3 SQL requests inspected by `camavel db:check`.
- **`Route` (`Camavel_shared.Route`):** Bidirectional access-indexed GADT route descriptor shared between native OCaml, Melange, and generated `routes.ts`.
- **`Secret` (`Camavel.Secret.t`):** Opaque secret byte wrapper that formats as `<REDACTED>` and fails to compile if passed into `Contract.string`.
- **`Session` (`Camavel_http.Session`):** Request session abstraction storing authenticated `Principal.t` / `Verified_principal.t`, flash messages, and validation error bags.
- **`Tx` (`Camavel_db.Tx.t`):** Opaque single-connection database transaction handle with `Eio.Cancel.protect` rollback, mid-query poisoning, savepoints, and nested-checkout detection.
