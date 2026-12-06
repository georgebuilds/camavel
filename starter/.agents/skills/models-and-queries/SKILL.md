---
name: models-and-queries
description: Use when defining immutable models, typed Caqti 3 queries, Patch_sql partial updates, optimistic version locking, db:check registry entries, scopes, pagination, batch loaders, or transactional job enqueues.
---

# Models and Queries

## Immutable models and typed queries (`Camavel_db`)
- Place immutable domain records and Caqti 3 queries under `app/models/` with explicit `.mli` interfaces, and keep `.mli`-abstract domain smart constructors under `app/domain/`.
- Register every query with `Camavel_db.Query_registry` so `camavel db:check --json` validates parameter and result types against a live PostgreSQL 16 catalog via `PQprepare` and `PQdescribePrepared`.
- Cast nullable PostgreSQL timestamp parameters explicitly with `?::text::timestamptz` so libpq parameter type inference matches `Caqti_type.(option string)`.
- Use `Camavel_db.Patch_sql` constant-shape SQL `CASE` parameter encoders with `WHERE id = ?::uuid AND version = ? RETURNING ...` for 3-state `Patch.t` updates and optimistic `version` locking.
- Use `find_post_or_fail` (returning `Error (\`Not_found _)`) rather than silently swallowing missing rows.

## Pagination, scopes, N+1 prevention, and jobs
- Compose query filters with `Camavel_db.Query.Scope` (`Scope.all`, `Scope.and_`) and use offset or keyset pagination (`list_posts_offset`, `list_posts_keyset`).
- Preload associations in batches with `Camavel_db.Query.Batch_loader` (such as `Starter_app.Models.Publishing.load_authors`) to avoid N+1 query loops.
- Enqueue durable jobs atomically inside an active `Camavel_db.Tx.t` with `Camavel_db.Jobs.enqueue tx`.

```ocaml
let load_published_page_with_authors (pool : Camavel_db.Pool.t)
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
  Starter_app.Models.Publishing.load_authors pool page.items

let encode_subtitle_patch (p : Starter_app.Domain.Posts.Post_subtitle.t Camavel_shared.Patch.t) =
  Camavel_db.Patch_sql.encode_nullable
    Starter_app.Domain.Posts.Post_subtitle.to_string p
```

## Verification
- Run `camavel db:check --json` against PostgreSQL 16 and SQLite 3, and keep `Query_counter.with_max_queries` guards in database tests.
