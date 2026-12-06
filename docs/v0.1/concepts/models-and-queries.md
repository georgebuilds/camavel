---
title: Models, queries, and db:check
description: "Bounded-context model modules, composable Query.Scope filters, Batch_loader N+1 elimination, and PPX-free PostgreSQL 16 verification via Query_registry."
---

# Models, queries, and `db:check`

Rather than ActiveRecord magic methods or compile-time database PPX macros that break offline builds, Camavel structures persistence around bounded-context modules, explicit SQL queries registered in `Camavel_db.Query_registry`, and live `camavel db:check` verification.

## Bounded-context model modules

Starter models live under `starter/app/models/` grouped by domain boundary (`Accounts`, `Publishing`) rather than one file per table with cyclic references. Each model module exposes:

- Pure record types for persisted rows.
- Composable `Scopes` built with `Camavel_db.Query.Scope`.
- Transaction-scoped write functions accepting `Camavel_db.Tx.t` (for example `create_post_tx`, `update_post_tx`).
- Read functions and explicit `Batch_loader` helpers accepting `Camavel_db.Pool.t`.

## Eliminating N+1 queries with `Batch_loader`

Lazy relation getters inside loops hide N+1 query storms until production traffic arrives. Camavel makes relationship loading explicit: fetch a page of parent rows, collect their foreign keys, and resolve the related rows in a single batched query with `Camavel_db.Query.Batch_loader`.

```ocaml check
let count_batch_loaded_authors (pool : Camavel_db.Pool.t)
    (posts : Starter_app.Models.Publishing.post list) =
  let authors = Starter_app.Models.Publishing.load_authors pool posts in
  List.length authors
```

Pair `Batch_loader` with `Camavel_test.Query_counter.with_max_queries` in your feature and database tests to lock an upper bound on SQL statements per endpoint.

## PPX-free SQL verification with `Query_registry` and `db:check`

Database PPX macros require a live PostgreSQL instance just to run `dune build` or keep `ocaml-lsp-server` responsive. Camavel keeps compilation 100% offline while still verifying every SQL statement against PostgreSQL 16's real catalog:

1. Queries register themselves in `Camavel_db.Query_registry` with their module path, query name, SQL text, Caqti parameter/result types, and dialect (`Both`, `Postgres_only`, or `Sqlite_only`).
2. Running `camavel db:check --json` prepares every registered PostgreSQL query via `libpq` `PQprepare` and inspects parameter and column OIDs via `PQdescribePrepared`.
3. Passing `--sqlite-url` also syntax-checks SQLite query overrides in read-only mode.
4. Any renamed column, wrong column count, or parameter/result OID mismatch fails with exit code `5`, naming the exact query and OCaml source module.
