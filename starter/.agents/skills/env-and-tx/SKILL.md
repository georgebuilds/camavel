---
name: env-and-tx
description: Use when writing direct-style Eio handlers, applicative validation, database transactions, or lifecycle hooks with Camavel.Env and Camavel_db.Tx.
---

# Env and Transactions

## Direct-style capabilities (`Camavel.Env`)
- Read runtime capabilities (`clock`, `fs`, `net`, `executor_pool`, `db`, `sessions`, `mail`, `storage`, `cache`) directly from `Camavel.Env.t`.
- Do not introduce custom monad stacks for controllers or domain logic; return `('a, 'err) result` values directly in Eio fibers.
- Accumulate all input validation errors in one pass with `Camavel.Validation` and `Camavel.Validation.Syntax` (`let+` and `and+`).
- Register managed startup and teardown hooks with `Camavel.Application.with_resource` so resources clean up in LIFO order on shutdown.

## Single-connection transactions (`Camavel_db.Tx`)
- Execute multi-statement writes inside `Camavel_db.Tx.transaction env.db` so one checked-out connection owns the transaction end to end.
- Use `Camavel_db.Tx.savepoint` and `Camavel_db.Tx.savepoint_on_unique` whenever a tentative write may trigger a unique constraint violation inside a PostgreSQL transaction.
- Keep outbound HTTP requests, mail delivery, and object-storage writes outside `Tx.t`; record durable background work on the active transaction with `Camavel_db.Jobs.enqueue tx`.

```ocaml
let validate_and_create_slug (env : Camavel.Env.t) raw_title raw_slug =
  let form =
    let open Camavel.Validation.Syntax in
    let+ title = Camavel.Validation.required_string ~field:"title" raw_title
    and+ slug = Camavel.Validation.required_string ~field:"slug" raw_slug in
    (title, slug)
  in
  match form with
  | Error field_errors -> Error (`Invalid field_errors)
  | Ok (title, slug) ->
      Camavel_db.Tx.transaction env.db (fun tx ->
          Camavel_db.Tx.savepoint_on_unique tx
            ~sqlite_columns:[ "team_slug"; "slug" ]
            ~constraint_:"posts_team_slug_slug_key"
            (fun () -> `Slug_taken)
            (fun _tx -> Ok (title, slug)))
```

## Verification
- Run `dune runtest` to exercise validation, transaction rollback, and cancellation tests across SQLite 3 and PostgreSQL 16.
