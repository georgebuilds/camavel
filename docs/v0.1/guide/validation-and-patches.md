---
title: Validation, smart constructors, and Patch
description: "Guide to single-pass applicative Camavel.Validation, UTF-8 scalar bounds, .mli-abstract smart constructors, content-negotiated Form_request, savepoint unique-constraint mapping, 3-state Patch.t, and 409 optimistic locking."
---

# Validation, smart constructors, and Patch

Camavel enforces input and persistence integrity across three cooperating layers: single-pass applicative validation (`Camavel.Validation` and `Camavel.Form_request`), `.mli`-abstract domain smart constructors (`Starter_app.Domain`), and end-to-end 3-state `Camavel_shared.Patch.t` partial updates with atomic optimistic `version` locking (`Camavel_db.Patch_sql`).

## Single-pass applicative validation

`Camavel.Validation.Syntax` exposes `let+` and `and+` applicative binding operators so every independent field in a form or JSON payload validates in a single pass and merges all `Field_errors.t` diagnostics together instead of stopping at the first error.

Within a single field pipeline, use `Camavel.Validation.and_then` (monadic chaining) so an absent or blank required field reports one focused error instead of cascading format errors:

- `let+` / `and+`: combines independent fields (`title`, `slug`, `subtitle`, `body`, `version`) and accumulates every error message across fields.
- `Validation.and_then`: sequences dependent checks on one field (for example, decoding the raw string before running `Post_title.parse`).
- `Validation.nested ~prefix` and `Validation.all_indexed ~prefix`: scope errors for nested objects (`author.email`) and arrays (`items.0.slug`).

```ocaml check
let validate_post_patch (raw : Camavel.Form_request.Raw_input.t) :
    Starter_app.Domain.Posts.validated_patch Camavel.Validation.t =
  let module V = Camavel.Validation in
  let module Fr = Camavel.Form_request in
  let open V.Syntax in
  let ( let>= ) = V.and_then in
  let+ title =
    let>= p = Fr.Raw_input.patch_string_field raw "title" in
    V.patch_required_field ~field:"title"
      ~parse:Starter_app.Domain.Posts.Post_title.parse p
  and+ slug =
    let>= p = Fr.Raw_input.patch_string_field raw "slug" in
    V.patch_required_field ~field:"slug"
      ~parse:Starter_app.Domain.Posts.Post_slug.parse p
  and+ subtitle =
    let>= p = Fr.Raw_input.patch_string_field raw "subtitle" in
    Starter_app.Domain.Posts.Post_subtitle.validate_patch ~field:"subtitle" p
  and+ body =
    let>= p = Fr.Raw_input.patch_string_field raw "body" in
    V.patch_required_field ~field:"body"
      ~parse:Starter_app.Domain.Posts.Post_body.parse p
  and+ expected_version = Fr.Raw_input.int32_count_field raw "version" in
  { Starter_app.Domain.Posts.title; slug; subtitle; body; expected_version }
```

## UTF-8 scalar bounds and `.mli` smart types

All character-length validators (`min_chars`, `max_chars`, `trimmed_non_empty`, `optional_trimmed`) count Unicode scalar values via `Camavel.Validation.utf8_char_count` (`Stdlib.String.get_utf_8_uchar`) and reject malformed UTF-8 byte sequences cleanly. Counting scalar values rather than raw bytes matches PostgreSQL `length(text)` and SQLite `length(text)` on accented characters and multi-byte emoji.

The starter application seals validated domain values behind abstract `type t` signatures in `.mli` files under `starter/app/domain/`:

| Domain module | Validation invariant | Serialization / redaction rule |
| --- | --- | --- |
| `Starter_app.Domain.Email` | Trims whitespace, ASCII-lowercases local and domain labels, enforces RFC 5321/5322 web bounds | `to_string`, `domain_part` |
| `Starter_app.Domain.Password_plain` | Preserves spaces verbatim, rejects NUL bytes and invalid UTF-8, `12..128` UTF-8 bytes (matching `Camavel.Auth.Password.min_password_bytes`) | Always prints `<REDACTED>`; omits `to_string` and `Contract.t`; explicit `expose_for_hashing` only |
| `Starter_app.Domain.Team_slug` | Lowercase `[a-z0-9]+(?:-[a-z0-9]+)*`, length `2..48`, rejects reserved segments (`admin`, `api`, `auth`, `_dev`) | Converts to/from `Starter_shared.Ids.Team_slug.t` |
| `Starter_app.Domain.Posts` | `Post_title` (`<= 200` chars), `Post_subtitle` (`<= 180` chars), `Post_slug` (`<= 80` chars), `Post_body` (`<= 65_536` bytes) | Matches database `CHECK` constraints verbatim |

Because each type is abstract in its `.mli` file, OCaml rejects any attempt to pass an unvalidated `string` where a domain type is required:

```ocaml check compile-fail
(* expect-error: This constant has type string but an expression was expected of type Starter_app.Domain.Posts.Post_title.t *)
let (_ : Starter_app.Domain.Posts.Post_title.t) = "Raw unvalidated post title"
```

## Content-negotiated `Form_request`

`Camavel.Form_request` decodes both `application/json` and `application/x-www-form-urlencoded` bodies into `Form_request.Raw_input.t` (or directly via `validate_contract` for typed `Contract.t` schemas), enforcing `max_bytes` before parsing.

When validation fails or a version conflict occurs, `Form_request.invalid_response` and `Form_request.conflict_response` negotiate the response format automatically from the request headers:

- **Inertia v3 and browser forms:** Calls `Camavel_inertia.redirect_with_errors` (`303 See Other` on `PUT`, `PATCH`, `DELETE`, `QUERY`; `302 Found` on `POST`, `GET`), storing `Field_errors.t` under the requested `X-Inertia-Error-Bag` in `Session.t` and setting single-hop `flash.conflict` on stale versions.
- **HTMX 2 fragments (`HX-Request: true`):** Returns HTTP `422 Unprocessable Entity` (or HTTP `409 Conflict`) with `HX-Reswap: outerHTML` and the re-rendered `Camavel_html` form partial.
- **JSON API (`/api/*` or `Accept: application/json` without `X-Inertia` or `HX-Request`):** Returns HTTP `422` (`Form_request.validation_json_envelope`) or HTTP `409` (`Form_request.conflict_json_envelope`).

## Savepoint unique-constraint mapping

Checking uniqueness with `SELECT COUNT(*)` prior to an `INSERT` or `UPDATE` races under concurrent requests. Moreover, catching a PostgreSQL unique violation (`SQLSTATE 23505`) inside an open transaction without a savepoint leaves the transaction in an aborted state (`SQLSTATE 25P02`) where every subsequent query fails.

`Camavel.Validation.savepoint_on_unique_field` (backed by `Camavel_db.Tx.savepoint_on_unique`) wraps the tentative write in a SQL `SAVEPOINT`:

- On PostgreSQL 16, it matches the exact unique constraint name (`~constraint_:"posts_team_slug_key"` or `~constraint_:"users_email_key"`).
- On SQLite 3, it matches the exact unique column list (`~sqlite_columns:["posts.team_slug"; "posts.slug"]` or `~sqlite_columns:["users.email"]`).
- On a match, only the inner savepoint rolls back and the enclosing transaction stays healthy, returning `Error (Field_errors.singleton field message)`. Unrelated constraint failures re-raise unmasked.

```ocaml check
let insert_unique_slug_safely
    (tx : Camavel_db.Tx.t)
    (write : Camavel_db.Tx.t -> ('a, Camavel.Validation.Field_errors.t) result) =
  Camavel.Validation.savepoint_on_unique_field tx
    ~constraint_:"posts_team_slug_key"
    ~sqlite_columns:[ "posts.team_slug"; "posts.slug" ]
    ~field:"slug"
    ~message:"A post with this slug already exists in this team."
    write
```

## End-to-end 3-state `Patch.t` updates

Standard `option` types collapse two distinct user intentions during partial updates: leaving a nullable field untouched versus clearing it to `NULL`. `Camavel_shared.Patch.t` models all three states explicitly (`Keep | Clear | Set of 'a`) across OCaml, JSON, HTML forms, SQL, and TypeScript:

1. **Wire JSON:** Omitted keys decode to `Keep`, explicit `null` decodes to `Clear`, and a value decodes to `Set v`.
2. **HTML / HTMX forms:** `Form_request.Raw_input.patch_string_field` reads `<name>_mode` (`"keep" | "clear" | "set"`) paired with `<name>` via `Camavel_html.Forms.parse_patch_mode`.
3. **Vue 3 TypeScript client:** `camavel contract:generate` emits `Patch<T>`, `VersionConflictPayload<T>`, and the `usePatchForm` composable in `resources/js/generated/patch.ts` (`setField`, `clearField`, `keepField`, `hasChanges`, `rebaseVersion`, `reloadFromServer`).
4. **Static SQL (`Camavel_db.Patch_sql`):** `Patch_sql.encode_nullable` encodes `Keep -> (0l, None)`, `Clear -> (1l, None)`, and `Set v -> (2l, Some v)` for static SQL `CASE ? WHEN 0 THEN col WHEN 1 THEN NULL ELSE ? END`, while `Patch_sql.encode_required` and `encode_required_sqlite` reject `Clear` on non-nullable columns. Keeping the SQL statement shape static allows `camavel db:check` (`PQprepare`) to verify every partial update against PostgreSQL 16.

```ts check
import { clear, keep, set, type Patch } from '@/generated/patch'

export function describeSubtitlePatch(patch: Patch<string>): string {
  switch (patch.kind) {
    case 'keep':
      return 'unchanged'
    case 'clear':
      return 'clear to NULL'
    case 'set':
      return `set to ${patch.value}`
  }
}

export const examplePatches: Patch<string>[] = [
  keep(),
  clear(),
  set('Updated subtitle'),
]
```

## Atomic optimistic concurrency (`409`)

Every editable `posts` row carries an integer `version` column (`Starter_shared.Ids.Int32_count.t`). `Starter_app.Models.Publishing.update_post_tx` executes a single atomic statement:

```sql
UPDATE posts
SET title = CASE WHEN $1 THEN $2 ELSE title END,
    subtitle = CASE $3 WHEN 0 THEN subtitle WHEN 1 THEN NULL ELSE $4 END,
    version = version + 1,
    updated_at = $5
WHERE id = $6::uuid AND version = $7
RETURNING ...
```

When `RETURNING` yields zero rows inside the transaction, `update_post_tx` checks `find_post_tx`:

- If the row no longer exists, it returns ``Error (`Not_found _)``.
- If the row exists with a newer version, it returns ``Error (`Version_conflict { expected_version; actual_version; latest })`` without mutating the row or enqueueing jobs.
- `Form_request.conflict_response` formats the `409` JSON payload (including `expectedVersion`, `actualVersion`, and `latest`) or the Inertia `303` `flash.conflict` redirect so `Posts/Edit.vue` lets the user reload or rebase cleanly via `usePatchForm.reloadFromServer` or `rebaseVersion`.

```ocaml check
let encode_subtitle_and_conflict_envelope
    (subtitle : Starter_app.Domain.Posts.Post_subtitle.t Camavel_shared.Patch.t)
    (post : Starter_app.Domain.Posts.post)
    ~(expected_version : Starter_shared.Ids.Int32_count.t) =
  let sql_param =
    Camavel_db.Patch_sql.encode_nullable
      Starter_app.Domain.Posts.Post_subtitle.to_string subtitle
  in
  let latest_json =
    Camavel_http.Contract_yojson.encode Starter_shared.Posts_contract.post_dto
      (Starter_app.Domain.Posts.to_dto post)
  in
  let conflict : Camavel.Form_request.version_conflict =
    {
      resource = "post";
      id = Starter_shared.Ids.Post_id.to_string post.id;
      expected_version;
      actual_version = post.version;
      latest_json;
      message = "This post was modified by another session.";
    }
  in
  (sql_param, Camavel.Form_request.conflict_json_envelope conflict)
```

Continue with [Chapter 3: Validation, smart types, and Patch](/v0.1/tutorial/03-validation-and-patch) and [Errors and status codes](/v0.1/reference/error-handling).

```vue check
<script setup lang="ts">
import type { PostDto, UpdatePostInput } from '@/generated/types'
import { usePatchForm, type VersionConflictFlash } from '@/generated/patch'

const props = defineProps<{
  post: PostDto
  conflict: VersionConflictFlash | null
}>()

const form = usePatchForm<
  Pick<UpdatePostInput, 'title' | 'subtitle'>,
  { version: number }
>(['title', 'subtitle'], { version: props.post.version })

const rebaseToLatest = () => {
  if (props.conflict) {
    form.rebaseVersion(props.conflict.actualVersion)
  }
}

const discardAndReload = () => {
  if (props.conflict) {
    form.reloadFromServer(props.conflict.actualVersion)
  }
}
</script>

<template>
  <div v-if="conflict">
    <button type="button" @click="rebaseToLatest">Rebase version</button>
    <button type="button" @click="discardAndReload">Reload latest</button>
  </div>
</template>
```
