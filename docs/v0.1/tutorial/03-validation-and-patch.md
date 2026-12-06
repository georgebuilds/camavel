---
title: "Chapter 3: Validation, smart types, and Patch"
description: "Build single-pass Validation.Syntax decoders, .mli-abstract domain smart constructors, savepoint unique-constraint handling, 3-state Patch.t updates over Patch_sql and usePatchForm, and 409 optimistic locking."
---

# Chapter 3: Validation, smart types, and Patch

## Goal and prerequisites

In this chapter you harden post creation and partial updates so invalid fields accumulate in one pass, raw strings cannot bypass domain smart constructors, concurrent duplicate slugs never abort PostgreSQL transactions, nullable `subtitle` clears stay distinct from untouched fields, and stale browser tabs recover cleanly from HTTP `409 Conflict`. You build directly on [Chapter 2: Accounts and session auth](/v0.1/tutorial/02-accounts-and-auth).

## Files touched

- `starter/app/domain/{email,password_plain,team_slug,posts}.{mli,ml}`
- `starter/shared/posts_contract.{mli,ml}`
- `starter/app/http/requests/{store_post,update_post,register_user}.{mli,ml}`
- `starter/app/models/publishing.{mli,ml}`
- `starter/app/http/controllers/posts.{mli,ml}`
- `starter/resources/js/generated/patch.ts` and `starter/resources/js/pages/Posts/Edit.vue`

## Step-by-step implementation

### 1. Compose single-pass applicative validation with UTF-8 scalar bounds

`Starter_app.Http.Requests.Store_post` uses `Camavel.Validation.Syntax` (`let+` and `and+`) so submitting an empty form evaluates `title`, `slug`, `subtitle`, and `body` simultaneously and returns every error in one `Field_errors.t` bag. Character caps (`200` chars for titles, `180` chars for subtitles) use `Camavel.Validation.utf8_char_count`, matching PostgreSQL and SQLite `length(text)` on accented characters and emoji.

```ocaml check
let decode_create_post_request (req : Camavel_http.Request.t) =
  Starter_app.Http.Requests.Store_post.decode_request req
```

### 2. Seal domain types behind `.mli` interfaces

Each domain type under `starter/app/domain/` exposes an abstract `type t` in its `.mli` file (`Email.t`, `Password_plain.t`, `Team_slug.t`, `Posts.Post_title.t`, `Posts.Post_subtitle.t`, `Posts.Post_slug.t`, `Posts.Post_body.t`). Downstream models accept only those validated types, so passing an unvalidated string fails at compile time. `Password_plain.t` also omits `to_string` and prints `<REDACTED>` in `pp`.

### 3. Negotiate Inertia, HTMX, and JSON API responses with `Form_request`

`Starter_app.Http.Controllers.Posts` passes `Field_errors.t` straight to `Camavel.Form_request.invalid_response`:

- Inertia v3 (`X-Inertia: true`) receives `303 See Other` (or `302` on `POST`) with errors scoped to `X-Inertia-Error-Bag`.
- HTMX 2 (`HX-Request: true`) receives `422 Unprocessable Entity` with `HX-Reswap: outerHTML` and the re-rendered `Posts_html` form fragment.
- JSON API (`/api/posts/:post_id`) receives `422` JSON (`{"error":"validation_failed","fields":{...},"firstErrors":{...}}`).

### 4. Catch concurrent duplicate slugs with `savepoint_on_unique_field`

Inside `Starter_app.Models.Publishing.create_post_tx`, the `INSERT INTO posts` executes inside `Camavel.Validation.savepoint_on_unique_field`:

- On PostgreSQL 16, it matches `~constraint_:"posts_team_slug_key"` inside a `SAVEPOINT` so a concurrent duplicate slug rolls back only the savepoint and never poisons the outer transaction with `SQLSTATE 25P02`.
- On SQLite 3, it matches `~sqlite_columns:["posts.team_slug"; "posts.slug"]` and returns the identical `Field_errors.singleton "slug" ...` result.

### 5. Wire 3-state `Patch.t` across `Patch_sql` and Vue `usePatchForm`

`Starter_shared.Posts_contract.update_post_input` types `title`, `slug`, `subtitle`, and `body` as `string Camavel_shared.Patch.t` alongside `version : Ids.Int32_count.t`.

- On the Vue 3 editor (`starter/resources/js/pages/Posts/Edit.vue`), `usePatchForm` (generated into `resources/js/generated/patch.ts`) tracks each field as `keep()`, `clear()`, or `set(value)`. Calling `form.clearField("subtitle")` serializes `"subtitle": null` while omitting untouched fields (`"title"` stays absent -> `Keep`).
- On the server, `Starter_app.Models.Publishing.update_post_tx` binds `Camavel_db.Patch_sql.encode_nullable` and `encode_required` / `encode_required_sqlite` into static SQL `CASE` expressions verified by `camavel db:check`.

### 6. Enforce atomic optimistic locking (`409 Conflict`)

`update_post_tx` predicates the update on `WHERE id = ? AND version = ? RETURNING ...`. If another tab incremented `version` first, `RETURNING` yields zero rows, `update_post_tx` loads the latest row and returns ``Error (`Version_conflict { expected_version; actual_version; latest })``, and `Form_request.conflict_response` returns HTTP `409` JSON (for `/api/*`) or `303` with `flash.conflict` (for Inertia) so `Posts/Edit.vue` lets the user call `form.reloadFromServer(actualVersion)` or `form.rebaseVersion(actualVersion)`.

```ocaml check
let update_post_with_optimistic_lock
    ~(tx : Camavel_db.Tx.t)
    ~(now_iso : string)
    ~(post_id : Starter_shared.Ids.Post_id.t)
    (patch : Starter_app.Domain.Posts.validated_patch) =
  Starter_app.Models.Publishing.update_post_tx tx ~now_iso ~post_id patch
```

## Observable checkpoint

1. Verify zero contract drift and clean Vue 3 TypeScript types for `usePatchForm` and `VersionConflictPayload`:

```bash
dune exec camavel -- contract:generate --check --json
npm --prefix starter run typecheck
```

2. Run the domain smart-constructor compile-fail tests, unique-race tests, and `Patch.t` + `409` conflict feature suites:

```bash
dune runtest starter/test/domain starter/test/feature
```

3. Open the same post in two browser tabs at `/posts/:id/edit`, clear `subtitle` in Tab A while leaving `title` unchanged, confirm `subtitle` becomes `NULL` while `title` stays intact, and then save Tab B to trigger the `409` conflict recovery banner.

## Next chapter and related core concept

Continue to [Chapter 4: Policies and browser security](/v0.1/tutorial/04-policies-and-security), and review [Validation, smart constructors, and Patch](/v0.1/guide/validation-and-patches) and [Type-safe contracts and Patch](/v0.1/concepts/type-safe-contracts).
