---
title: Architecture walkthrough
description: "End-to-end tour tracing a single request, compile-error hot reload, TypeScript contract regeneration, live PostgreSQL db:check, and cancellation-safe rollback through Camavel."
---

# Architecture walkthrough

This walkthrough traces five core runtime paths across `packages/camavel*/` and `starter/` so you can inspect how each piece connects in the live repository.

## 1. Trace an Inertia v3 post update request

Follow a `PATCH /posts/:post_id` request from the browser to the database and back:

1. **Dual-mode route (`starter/shared/web_paths.ml`):** `posts_update` is declared as an `Auth.Authenticated` `PATCH` route carrying `Ids.Post_id.t` (while `starter/shared/api_paths.ml` exports public `healthz` and `readyz` probe routes).
2. **Telemetry, error boundary, and router (`starter/app/application.ml`, `packages/camavel/telemetry.ml`, `packages/camavel_http/`):** `Camavel.Telemetry.http_middleware` validates `X-Request-Id` / `traceparent` into `Eio.Fiber.key` outside `Camavel.Error_boundary.wrap` and stateless `Camavel.Health.middleware`; `Camavel_http.Router.authenticated` matches the path, parses `Post_id.t`, verifies the session cookie and CSRF token (`X-CSRF-Token` or `X-XSRF-TOKEN` via constant-time `Eqaf.equal`), and injects `Session.Principal.t`.
3. **Controller and request decoding (`starter/app/http/controllers/posts.ml`, `starter/app/http/requests/update_post.ml`):** Reads the bounded JSON body (`max_bytes: 65_536`) and decodes `Update_post.t` with 3-state `Patch.t` fields (`Keep | Clear | Set`).
4. **Transaction and job enqueue (`packages/camavel_db/tx.ml`, `starter/app/models/publishing.ml`):** `Camavel_db.Tx.transaction` checks out one connection, updates `posts` guarded by optimistic `WHERE id = $1 AND version = $2`, emits correlated `Observer` telemetry spans, and enqueues `Jobs.Notify_post_published.spec` atomically on the same `tx` with `"_camavel_meta"` trace metadata.
5. **Inertia v3 redirect (`packages/camavel_inertia/camavel_inertia.ml`):** `Inertia.redirect_to` coerces the redirect on `PATCH` to `303 See Other` pointing to `Route.url Web_paths.posts_edit post_id`, while storing `"Post updated."` in top-level session flash and echoing `X-Request-Id`.

## 2. Reproduce a hot reload and compile-error overlay

Start the dev supervisor against the starter app:

```bash
dune exec camavel -- dev --no-vite
```

1. Edit a string inside `starter/app/http/controllers/posts.ml` without modifying `posts.mli`.
2. Dune's watch RPC rebuilds only `posts.ml`, relinks `bin/main.bc` dynamically against C stublibs, and spawns the new worker directly via `ocamlrun`.
3. Introduce a deliberate type error in `posts.ml` and save. Refreshing `http://127.0.0.1:8000/posts` returns an HTTP `500` HTML (or JSON for `Accept: application/json`) compile overlay pinpointing the exact file and line number, subscribed to `/_dev/events` SSE.
4. Fix the type error and save; the overlay reloads automatically into the updated `200 OK` page without dropping connections.

## 3. Regenerate TypeScript contracts and verify drift

Shared contracts in `starter/shared/posts_contract.ml` and routes in `starter/shared/{web_paths,api_paths}.ml` generate `starter/resources/js/generated/`:

```bash
dune exec camavel -- route:list --json
dune exec camavel -- contract:generate --check --json
npm --prefix starter run typecheck
npm --prefix starter run build
```

Every `Contract.custom` codec (such as `HexColor`) is validated against its checked JSON fixture in `starter/test/fixtures/contracts/` during `contract:generate`.

## 4. Verify SQL queries against PostgreSQL 16 (`db:check`)

With PostgreSQL 16 migrated via `camavel migrate`, run:

```bash
DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:5432/camavel_test \
  dune exec camavel -- db:check --json
```

`Camavel_db.Db_check` iterates over `Camavel_db.Query_registry.all ()`, prepares each statement through `libpq` `PQprepare` and `PQdescribePrepared`, and checks every parameter OID and result column OID against the declared Caqti types.

## 5. Verify cancellation-safe rollback and zero leaks

`packages/camavel_db/test/test_cancel_stress.ml` exercises `Camavel_db.Pool` and `Camavel_db.Tx` under repeated Eio cancellations across idle and in-flight SQL statements, verifying that mid-query cancelled `libpq` connections are poisoned immediately, clean rollbacks run inside `Eio.Cancel.protect`, and `pg_stat_activity` retains zero `idle in transaction` sessions.
