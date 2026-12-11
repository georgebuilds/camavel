---
title: Laravel to Camavel field guide
description: "Prose walkthrough translating Laravel PHP idioms into idiomatic OCaml 5 modules, records, option, result, sum types, and explicit capabilities."
---

# Laravel to Camavel field guide

If you have built applications with Laravel in PHP, Camavel's directory layout, CLI grammar, and mental model will feel immediately familiar. The biggest shift is trading runtime magic (reflection, facades, global helpers, nullable properties) for explicit OCaml 5 modules and types checked before your server starts.

## From global facades to `Camavel.Env.t`

In Laravel, `DB::transaction(...)`, `Cache::get(...)`, and `Mail::to(...)` resolve services from a global IoC container. In Camavel, handlers receive `ctx.env : Camavel.Env.t` explicitly. Every capability (`db`, `clock`, `fs`, `net`, `mail`, `storage`, `cache`) is a visible record field, which makes tests deterministic and removes hidden global state.

## From Eloquent models to bounded-context modules

Instead of mutable ActiveRecord classes with magic `__get` attributes and lazy relation queries, Camavel groups domain persistence into bounded-context modules such as `Models.Publishing` and `Models.Accounts`:

- Rows are immutable OCaml records.
- Reusable query filters compose as `Camavel_db.Query.Scope` values.
- Related records load in one roundtrip through `Camavel_db.Query.Batch_loader`.
- SQL syntax and column types are verified against real PostgreSQL 16 catalogs via `camavel db:check`.

## From string routes and middleware to access-indexed GADTs

Laravel binds routes by string paths and attaches `'auth'` or `'verified'` middleware dynamically. Camavel declares each route once in `shared/web_paths.ml` with typed path parameters (`Ids.Post_id.t`) and an access phantom type (`Auth.Authenticated` or `Auth.Verified`). Passing a protected route to `Router.public` fails to compile.

## From exceptions and `null` to `result`, `option`, and `Patch.t`

- Nullable columns are explicit `'a option` (`Some x | None`) values handled exhaustively in `match` expressions.
- Expected domain failures (`Duplicate_slug`, `Version_conflict`, `Not_found`, `Forbidden`) return typed `('a, 'err) result` variants rather than untyped exceptions.
- Partial updates use `Camavel_shared.Patch.t` (`Keep | Clear | Set of 'a`) so an omitted field cannot accidentally clear a database column.

## From Blade and Inertia PHP to `Camavel_html` and `Camavel_inertia`

- If you build Inertia v3 + Vue 3 SPAs, `Camavel_inertia` gives you the same protocol (`303` redirects, `409` asset reload, error bags, top-level `flash`) plus generated TypeScript `types.ts`, `routes.ts`, and `patch.ts` checked by `vue-tsc`.
- If you prefer server-rendered HTML with HTMX, `Camavel_html` gives you escaped HTML5 combinators, typed `form_route` CSRF/method spoofing, and `Hx.*` helpers with zero PPX overhead.

For a concise side-by-side table of all 13 Laravel primitives, see the [Laravel to Camavel glossary](/v0.2/reference/from-laravel-to-ocaml).
