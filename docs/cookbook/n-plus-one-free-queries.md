---
title: N+1-free list queries
description: "Combine Camavel_db.Query.Scope filters, pagination, explicit Batch_loader projections, and Query_counter.with_max_queries ceilings."
---

# Recipe: N+1-free list queries

Loading parent rows and then querying an associated user or attachment row inside a `List.map` loop turns one list endpoint into `1 + N` database roundtrips. Camavel prevents N+1 regressions by combining composable scopes, `Batch_loader`, and `Query_counter`.

## 1. Compose scopes and batch-load authors

Fetch a bounded page of posts with `Camavel_db.Query.Scope.all`, then pass the returned list into `Models.Publishing.load_authors` to resolve every distinct author in a single batched query:

```ocaml check
let fetch_team_feed_within_budget (pool : Camavel_db.Pool.t)
    (team : Starter_shared.Ids.Team_slug.t) =
  Camavel_test.Query_counter.with_max_queries ~label:"team_feed" ~max:3
    (fun () ->
      let scope =
        Camavel_db.Query.Scope.all
          [
            Starter_app.Models.Publishing.Scopes.by_team team;
            Starter_app.Models.Publishing.Scopes.published_only;
            Starter_app.Models.Publishing.Scopes.newest_first;
          ]
      in
      let page =
        Starter_app.Models.Publishing.list_posts_offset ~scope ~page:1
          ~per_page:20 pool
      in
      let authors = Starter_app.Models.Publishing.load_authors pool page.items in
      (page, authors))
```

## 2. Lock the ceiling in database tests

Keep `Camavel_test.Query_counter.with_max_queries` wrapped around your list queries inside `test/db/test_models_and_n_plus_1.ml` using a dataset of at least 10 rows. If a future refactor adds a per-row lookup inside the list path, the test fails immediately with the exact observed query count and SQL log.

## 3. Verify SQL types against PostgreSQL 16

Whenever you add or update a batch query registered in `Camavel_db.Query_registry`, run:

```bash
camavel db:check --json
```

`db:check` confirms every SQL column and parameter OID matches PostgreSQL 16 before the change reaches production.
