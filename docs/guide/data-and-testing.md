---
title: Data layer and testing
description: "Owned Eio connection pools, cancellation-safe Camavel_db.Tx.t transactions, savepoints, unique constraint mapping, composable scopes, pagination, Batch_loader, Query_registry, and Db_harness."
---

# Data layer and testing

`Camavel_db` wraps Caqti 3.1 with a framework-owned Eio connection pool, opaque single-connection transactions, composable query helpers, N+1 batch loading, atomic job enqueueing, and live PostgreSQL 16 query verification via `camavel db:check`.

## Framework-owned pool (`Camavel_db.Pool`)

`Camavel_db.Pool` manages connection permits using `Eio.Semaphore` and executes connection setup and teardown inside `Eio.Cancel.protect`. On every fresh SQLite 3 connection it applies `PRAGMA journal_mode = WAL`, `PRAGMA foreign_keys = ON`, `PRAGMA synchronous = NORMAL`, and `PRAGMA busy_timeout = 5000`. On PostgreSQL 16 it sets `application_name` at connection startup and exposes exact `in_use`, `idle`, `poisoned_total`, and `active_txs` telemetry counters.

## Single-connection transactions (`Camavel_db.Tx`)

`Camavel_db.Tx.transaction pool (fun tx -> ...)` checks out one database connection and passes an opaque `Camavel_db.Tx.t` handle into the callback:

- **Protected rollback:** Domain `Error` values, exceptions, and idle cancellations execute `ROLLBACK` inside `Eio.Cancel.protect` bounded by a rollback timeout, returning the clean connection to the pool.
- **Mid-query cancellation poisoning:** If a fiber is cancelled while a query is in flight over `libpq`, the connection is marked poisoned, closed immediately, and never returned to the pool.
- **Escaped and concurrent handle guards:** Using `tx` after `transaction` returns raises `Tx_closed`; sharing one `tx` across concurrent fibers raises `Tx_concurrent_use`.
- **Nested checkout detection:** Checking out a second connection from the pool inside an active transaction raises `Nested_pool_checkout` in under a millisecond via an `Eio.Fiber.key` guard.

## Savepoints and portable unique-constraint mapping

PostgreSQL places a transaction into an aborted state (`SQLSTATE 25P02`) after any statement error. Wrap tentative inserts in `Camavel_db.Tx.savepoint_on_unique` so unique-constraint violations roll back only the savepoint and return a typed domain error on both PostgreSQL 16 and SQLite 3:

```ocaml check
let try_reserve_slug (pool : Camavel_db.Pool.t) (slug : string) =
  Camavel_db.Tx.transaction pool (fun tx ->
      Camavel_db.Tx.savepoint_on_unique tx
        ~constraint_:"posts_team_slug_key"
        ~sqlite_columns:[ "team_slug"; "slug" ]
        (fun () -> `Duplicate_slug)
        (fun _inner_tx -> Ok slug))
```

## Scopes, pagination, and N+1-free batch loading

`Camavel_db.Query` provides composable query scopes (`Scope.all`), offset and keyset `Page.t` helpers, `find_or_fail`, and `Batch_loader` to load related records in one batched query instead of per-row loops:

```ocaml check
let list_published_with_authors (pool : Camavel_db.Pool.t)
    (team : Starter_shared.Ids.Team_slug.t) =
  let scope =
    Camavel_db.Query.Scope.all
      [
        Starter_app.Models.Publishing.Scopes.by_team team;
        Starter_app.Models.Publishing.Scopes.published_only;
        Starter_app.Models.Publishing.Scopes.newest_first;
      ]
  in
  let page =
    Starter_app.Models.Publishing.list_posts_offset ~scope ~page:1 ~per_page:20
      pool
  in
  let authors = Starter_app.Models.Publishing.load_authors pool page.items in
  (page, authors)
```

## Transactional background jobs (`Camavel_db.Jobs.enqueue`)

Keep external network calls and disk writes outside `Camavel_db.Tx.t`. When a database mutation should trigger asynchronous work, call `Camavel_db.Jobs.enqueue tx job_spec payload` inside the same transaction. If the transaction rolls back, the queued job row rolls back atomically with it.

## PPX-free SQL verification (`Query_registry` and `camavel db:check`)

Register Caqti requests in `Camavel_db.Query_registry` with their dialect scope (`Both`, `Postgres_only`, or `Sqlite_only`). Running `camavel db:check --json` against a migrated PostgreSQL 16 database prepares every registered query with `libpq` `PQprepare` and `PQdescribePrepared`, checking column names, column counts, parameter OIDs, and result OIDs without any build-time PPX database connection.

When binding RFC 3339 timestamps as text parameters in PostgreSQL queries, cast explicitly (for example `?::text::timestamptz`) so PostgreSQL infers the exact parameter OID during `PQprepare`.

## Dual-dialect and query-budget tests (`Camavel_test`)

- `Camavel_test.Db_harness.dual_dialect_cases` runs the same test body against SQLite 3 WAL by default and against live PostgreSQL 16 when `DATABASE_URL` or `TEST_DATABASE_URL` is configured.
- `Camavel_test.Query_counter.with_max_queries ~label ~max` fails tests immediately if a code change introduces an N+1 query regression.
