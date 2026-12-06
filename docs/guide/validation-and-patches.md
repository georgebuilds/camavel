---
title: Validation, smart constructors, and Patch
description: "Guide to applicative Camavel.Validation, Camavel.Form_request negotiation, .mli-abstract smart constructors, unique-constraint race translation, 3-state Patch.t, and optimistic version locking."
---

# Validation, smart constructors, and Patch

Camavel enforces boundary integrity across three layers: single-pass applicative validation (`Camavel.Validation` and `Camavel.Form_request`), `.mli`-abstract domain smart constructors (`Starter_app.Domain`), and end-to-end 3-state `Camavel_shared.Patch.t` partial updates with atomic optimistic `version` locking (`Camavel_db.Patch_sql`).

## Applicative validation and `Camavel.Form_request`

`Camavel.Validation.Syntax` exposes `let+` and `and+` binding operators so independent fields evaluate in one pass and merge every `Field_errors.t` entry without short-circuiting. Single-field pipelines use `Camavel.Validation.and_then` so an empty required value reports one clear required message instead of duplicate format errors.

All length validators (`min_chars`, `max_chars`, `trimmed_non_empty`, `optional_trimmed`) count Unicode scalar values via `Camavel.Validation.utf8_char_count` (`Stdlib.String.get_utf_8_uchar`) and reject invalid UTF-8 sequences cleanly. This matches PostgreSQL `length(text)` and SQLite `length(text)` character semantics on multi-byte text such as accented words and emoji.

`Camavel.Form_request` decodes both `application/json` and `application/x-www-form-urlencoded` requests into a unified `Raw_input.t` and negotiates validation errors (`invalid_response`) and version conflicts (`conflict_response`):

- **JSON API (`/api/*` or `Accept: application/json` without `X-Inertia` or `HX-Request`):** returns HTTP `422 Unprocessable Entity` (`{"error": "validation_failed", "fields": {...}, "firstErrors": {...}}`) or HTTP `409 Conflict` (`{"error": "version_conflict", "expectedVersion": ..., "actualVersion": ..., "latest": {...}}`).
- **HTMX fragments (`HX-Request: true`):** returns HTTP `422` or HTTP `409` HTML partials with `HX-Reswap: outerHTML`.
- **Inertia v3 and standard browser forms:** delegates to `Camavel_inertia.redirect_with_errors` (`303 See Other` on `PUT`, `PATCH`, `DELETE`, and `QUERY`; `302 Found` on `POST` and `GET`), scoping errors under `X-Inertia-Error-Bag` and writing single-hop `flash.conflict` on stale versions.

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

## Abstract `.mli` smart constructors and race-safe uniqueness

The starter application keeps `type t` abstract in `.mli` files under `starter/app/domain/`:

- `Email.t`: trims whitespace, ASCII-lowercases local and domain parts, and enforces practical RFC 5321/5322 bounds.
- `Team_slug.t`: enforces `2..48` lowercase slug characters and rejects reserved routing segments (`admin`, `api`, `auth`, `_dev`).
- `Password_plain.t`: preserves leading, trailing, and internal spaces verbatim, rejects NUL bytes and invalid UTF-8, enforces `8..128` Unicode scalars and at most `1024` bytes, always prints `<REDACTED>` via `pp`, and omits `to_string` and `Contract.t` codecs.
- `Posts.{Post_title, Post_subtitle, Post_slug, Post_body}`: align UTF-8 character and byte limits with database `CHECK` constraints (`200` chars for titles, `180` chars for subtitles, `80` chars for slugs, `65_536` bytes for bodies).

Because `SELECT COUNT(*)` pre-checks race under concurrency, unique inserts and slug updates run inside `Camavel.Validation.savepoint_on_unique_field` (delegating to `Camavel_db.Tx.savepoint_on_unique`). Matching PostgreSQL constraint names (`users_email_key`, `posts_team_slug_key`) or SQLite exact column tuples (`["users.email"]`, `["posts.team_slug"; "posts.slug"]`) rolls back only the inner savepoint without poisoning the outer PostgreSQL transaction with SQLSTATE `25P02`, while unrelated constraint violations still re-raise unmasked.

## 3-state `Patch.t`, `Patch_sql`, and optimistic locking

`Camavel_shared.Patch.t` (`Keep | Clear | Set of 'a`) separates omitted keys (`Keep`), explicit `null` (`Clear`), and replacement values (`Set v`) across OCaml and generated TypeScript (`Patch<T>` and `usePatchForm` with `hasChanges`, `rebaseVersion`, and `reloadFromServer`).

On the database side, `Camavel_db.Patch_sql` encodes `Patch.t` values into constant-shape SQL `CASE` bind parameters (`0 = Keep`, `1 = Clear`, `2 = Set` for nullable columns; boolean or `0`/`1` flags for required columns) inside an atomic `UPDATE ... WHERE id = $1::uuid AND version = $2 RETURNING ...` query. Static SQL shapes stay fully checkable by `camavel db:check`, and stale `version` writes return `Error (\`Version_conflict { expected_version; actual_version; latest })` without mutating rows or enqueuing jobs.

```ocaml check
let encode_nullable_subtitle
    (subtitle : Starter_app.Domain.Posts.Post_subtitle.t Camavel_shared.Patch.t) =
  Camavel_db.Patch_sql.encode_nullable
    Starter_app.Domain.Posts.Post_subtitle.to_string subtitle
```

Continue with [Chapter 3: Validation, smart types, and Patch](/tutorial/03-validation-and-patch) and [Roadmap and status](/reference/roadmap).
