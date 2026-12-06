---
name: env-and-tx
description: Use when writing direct-style Eio handlers, applicative validation, Form_request decoders, or database transactions with Camavel.Env and Camavel_db.Tx.
---

# Env and Transactions

## Direct-style capabilities (`Camavel.Env`)
- Read runtime capabilities (`clock`, `fs`, `net`, `executor_pool`, `db`, `sessions`, `mail`, `storage`, `cache`) directly from `Camavel.Env.t`.
- Do not introduce custom monad stacks for controllers or domain logic; return `('a, 'err) result` values directly in Eio fibers.
- Accumulate all input validation errors in one pass with `Camavel.Validation.Syntax` (`let+` and `and+`) and decode JSON or HTML form bodies with `Camavel.Form_request`.
- Register managed startup and teardown hooks with `Camavel.Application.with_resource` so resources clean up in LIFO order on shutdown.

## Single-connection transactions (`Camavel_db.Tx`)
- Execute multi-statement writes inside `Camavel_db.Tx.transaction env.db` so one checked-out connection owns the transaction end to end.
- Wrap tentative unique writes in `Camavel.Validation.savepoint_on_unique_field` (backed by `Camavel_db.Tx.savepoint_on_unique`) so PostgreSQL `23505` and SQLite unique violations translate into `Field_errors.t` without poisoning outer transactions with `25P02`.
- Keep outbound HTTP requests, mail delivery, and object-storage writes outside `Tx.t`; record durable background work on the active transaction with `Camavel_db.Jobs.enqueue tx`.

```ocaml
let validate_and_guard_slug (env : Camavel.Env.t)
    (raw : Camavel.Form_request.Raw_input.t) =
  let module V = Camavel.Validation in
  let open V.Syntax in
  let ( let>= ) = V.and_then in
  let parsed =
    let+ title =
      let>= raw_opt = Camavel.Form_request.Raw_input.field_opt raw "title" in
      Starter_app.Domain.Posts.Post_title.validate ~field:"title" raw_opt
    and+ slug =
      let>= raw_opt = Camavel.Form_request.Raw_input.field_opt raw "slug" in
      Starter_app.Domain.Posts.Post_slug.validate ~field:"slug" raw_opt
    in
    (title, slug)
  in
  match parsed with
  | Error errs -> Error errs
  | Ok (title, slug) ->
      Camavel_db.Tx.transaction env.db (fun tx ->
          V.savepoint_on_unique_field tx
            ~sqlite_columns:[ "posts.team_slug"; "posts.slug" ]
            ~constraint_:"posts_team_slug_key" ~field:"slug"
            ~message:"A post with this slug is already taken in this workspace."
            (fun _sp_tx -> Ok (title, slug)))
```

## Verification
- Run `dune runtest` to exercise validation, unique-race translation, transaction rollback, and cancellation tests across SQLite 3 and PostgreSQL 16.
