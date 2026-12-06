---
title: "Chapter 3: Validation, smart types, and Patch"
description: "Hands-on walkthrough of applicative Camavel.Validation, Camavel.Form_request, .mli-abstract smart constructors, unique-constraint savepoints, 3-state Patch.t, and 409 optimistic version locking."
---

# Chapter 3: Validation, smart types, and `Patch`

This chapter walks through Camavel's full-stack boundary integrity pipeline across Inertia v3 + Vue 3, `Camavel_html` + HTMX 2, and `/api/*` JSON routes.

## 1. Accumulating field errors in one pass

Every starter request module under `starter/app/http/requests/` (`Store_post`, `Update_post`, `Register_user`) decodes either `application/json` or `application/x-www-form-urlencoded` through `Camavel.Form_request.validate_raw` and composes field checks with `let+` and `and+`:

```ocaml check
let validate_registration_example (raw : Camavel.Form_request.Raw_input.t) :
    Starter_app.Http.Requests.Register_user.t Camavel.Validation.t =
  Starter_app.Http.Requests.Register_user.validate_raw raw
```

Generate a new request module wired to `Camavel.Validation.Syntax` and `Camavel.Form_request` at any time:

```sh
camavel make:request StoreComment --json
```

## 2. Constructing unforgeable domain types

Smart constructors in `starter/app/domain/` hide their underlying `string` representation behind abstract `type t` declarations in `.mli` files (`Email.t`, `Team_slug.t`, `Password_plain.t`, `Post_title.t`, `Post_subtitle.t`, `Post_slug.t`, `Post_body.t`).

`Password_plain.t` does not expose `to_string` or a `Camavel_shared.Contract.t` codec, and its `pp` formatter always prints `<REDACTED>`. Only explicit hashing sites call `Password_plain.expose_for_hashing`.

```ocaml check
let check_subtitle_scalar_limit (raw : string) :
    (Starter_app.Domain.Posts.Post_subtitle.t, string) result =
  Starter_app.Domain.Posts.Post_subtitle.parse raw
```

## 3. Translating unique-constraint races without `25P02`

`Accounts.register_user_tx` and `Publishing.create_post_tx` wrap inserts in `Camavel.Validation.savepoint_on_unique_field`. When two concurrent requests submit the same email or post slug, the losing fiber rolls back only its savepoint, leaves its enclosing transaction healthy, and returns a normal field error (`email` or `slug`) instead of HTTP `500`.

## 4. 3-state `Patch.t` updates and optimistic `version` rebase

`Starter_app.Models.Publishing.update_post_tx` encodes `title`, `slug`, `subtitle`, and `body` patches with `Camavel_db.Patch_sql` into constant-shape `CASE` statements guarded by `WHERE id = ?::uuid AND version = ? RETURNING ...` (PostgreSQL) or `WHERE id = ? AND version = ? RETURNING ...` (SQLite):

- **Tab A clears `subtitle`** (`{"subtitle": null, "version": 1}`): writes SQL `NULL` and advances `version` from `1` to `2`.
- **Tab B submits a stale title edit** (`{"title": "Rebased Title", "version": 1}`, omitting `subtitle` so it decodes to `Patch.Keep`): receives HTTP `409 Conflict` JSON on `/api/posts/:post_id`, `303 See Other` with `errors.postEdit.version` plus `flash.conflict` on Inertia `/posts/:post_id`, or HTTP `409` HTML with `HX-Reswap: outerHTML` on HTMX `/html/posts/:post_id`.
- **Tab B rebases onto `version = 2`**: `Edit.vue` preserves Tab B's draft inputs and calls `form.rebaseVersion(2)`. Submitting at `version = 2` commits `version = 3` with Tab B's new title while preserving Tab A's `NULL` subtitle.

## Verification commands

```sh
opam exec -- dune exec packages/camavel/test/test_validation.exe
opam exec -- dune build @starter/test/domain/compile_fail
opam exec -- dune exec starter/test/domain/test_domain_types.exe
opam exec -- dune exec starter/test/feature/test_unique_races.exe
opam exec -- dune exec starter/test/feature/test_posts_patch_and_locking.exe
opam exec -- dune exec -- camavel contract:generate --check --json
```

See also [Validation, smart constructors, and Patch](/guide/validation-and-patches) and [Chapter 4: Policies and browser security](/tutorial/04-policies-and-security).
