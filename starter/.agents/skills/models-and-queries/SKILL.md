---
name: models-and-queries
description: Use when defining .mli smart constructors, immutable models, Caqti 3 queries, savepoint unique guards, Patch_sql CASE updates, optimistic version locking, Batch_loader, or db:check.
---

# Models and Queries

## Smart constructors and typed queries (`Camavel_db`)
- Seal validated domain types (`Email.t`, `Password_plain.t`, `Team_slug.t`, `Post_title.t`, `Post_subtitle.t`, `Post_slug.t`, `Post_body.t`) behind abstract `.mli` signatures under `app/domain/` so unvalidated raw strings cannot enter persistence layers.
- Place immutable model records and Caqti 3 queries under `app/models/` with explicit `.mli` interfaces, and register every query with `Camavel_db.Query_registry` so `camavel db:check --json` validates parameter and result types against PostgreSQL 16 via `PQprepare`.
- Cast nullable PostgreSQL timestamp parameters explicitly with `?::text::timestamptz` so libpq parameter type inference matches `Caqti_type.(option string)`.
- Wrap unique-constrained inserts and updates in `Camavel.Validation.savepoint_on_unique_field` (matching PostgreSQL `constraint_` and SQLite `sqlite_columns`) so duplicate races return `Field_errors.t` without aborting outer PostgreSQL transactions (`25P02`).
- Use `Camavel_db.Patch_sql` constant-shape SQL `CASE` encoders (`encode_nullable`, `encode_required`, `encode_required_sqlite`) with atomic `WHERE id = ? AND version = ? RETURNING ...` optimistic concurrency checks returning `409 Conflict` with the latest row when stale.
- Use `find_post_or_fail` and `find_for_post_or_fail_tx` (returning `Error (\`Not_found _)`) rather than swallowing missing rows.

## Pagination, scopes, N+1 prevention, and jobs
- Compose query filters with `Camavel_db.Query.Scope` (`Scope.all`, `Scope.and_`) and use offset or keyset pagination (`list_posts_offset`, `list_posts_keyset`).
- Preload associations in batches with `Camavel_db.Query.Batch_loader` (`Starter_app.Models.Publishing.load_authors` and `Starter_app.Models.Attachments.batch_load_for_posts_tx`) to eliminate N+1 loops.
- Enqueue durable jobs and mailables atomically inside an active `Camavel_db.Tx.t` via `Camavel_db.Jobs.enqueue tx` and `Camavel.Mail.queue tx`.

```ocaml
let load_posts_with_authors_and_attachments (pool : Camavel_db.Pool.t)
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
  let with_authors = Starter_app.Models.Publishing.load_authors pool page.items in
  let with_attachments =
    Camavel_db.Tx.transaction pool (fun tx ->
        Ok (Starter_app.Models.Attachments.batch_load_for_posts_tx tx page.items))
  in
  (with_authors, with_attachments)

let encode_subtitle_patch
    (p : Starter_app.Domain.Posts.Post_subtitle.t Camavel_shared.Patch.t) =
  Camavel_db.Patch_sql.encode_nullable
    Starter_app.Domain.Posts.Post_subtitle.to_string p
```

```ocaml compile-fail
(* expect-error: This constant has type string but an expression was expected of type Starter_app.Domain.Posts.Post_title.t *)
let (_ : Starter_app.Domain.Posts.Post_title.t) = "Unvalidated raw title"
```

## Verification
- Run `camavel db:check --json` against PostgreSQL 16 and SQLite 3, and keep `Query_counter.with_max_queries` guards in database tests.
