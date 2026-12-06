---
title: "Chapter 7: Testing and verification"
description: "Pre-1.0 alpha preview of Chapter 7 unifying dual-dialect database suites, in-process Test_client feature tests, Query_counter budgets, contract checks, and skills:check."
---

# Chapter 7: Testing and verification

::: info Alpha workspace preview
This guide previews upcoming pre-1.0 alpha interfaces for full-stack application verification and will be expanded with runnable starter walkthroughs as those modules land on `main`. For the application scaffold, migrations `0001` through `0004`, and `camavel` CLI shipping on `main` today, start with [Getting started](/guide/getting-started) and [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
:::

## What this chapter will cover

Chapter 7 pulls every verification layer into one reproducible local and CI quality bar:

1. **Pure unit and property tests:** Test domain smart constructors, pure policies, `Patch.t` roundtrips, and HTML escaping with Alcotest and QCheck2 without I/O.
2. **In-process HTTP feature tests (`Camavel_test.Test_client`):** Exercise Inertia v3 pages, `Camavel_html` + HTMX forms, CSRF (`419`), auth cookies, and mail capture without binding a TCP port.
3. **Dual-dialect database tests (`Camavel_test.Db_harness` + `Query_counter`):** Run the same integration suite across SQLite 3 WAL and PostgreSQL 16 while locking N+1 query ceilings via `Query_counter.with_max_queries`.
4. **End-to-end verification commands:**
   - `dune build --profile ci @all @melange @check @fmt && dune runtest`
   - `camavel migrate:check-drift --json` and `camavel db:check --json`
   - `camavel contract:generate --check --json`, `npm run typecheck`, and `npm run build`
   - `camavel skills:check --json`

```ocaml
(* Preview: full-stack verification checklist helper *)
let verify_posts_index_budget handler =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let client = Camavel_test.Test_client.make ~sw handler in
  let resp =
    Camavel_test.Query_counter.with_max_queries ~label:"posts.index" ~max:3
      (fun () -> Camavel_test.Test_client.get client "/posts")
  in
  Camavel_test.Test_client.assert_status 200 resp
```

For testing recipes you can run on `main` today, see [Choose a testing strategy](/cookbook/testing-strategies).
