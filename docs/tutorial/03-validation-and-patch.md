---
title: "Chapter 3: Validation, smart types, and Patch"
description: "Pre-1.0 alpha preview of Chapter 3 covering applicative Camavel.Validation, .mli smart constructors, unique constraint mapping, 3-state Patch.t, and 409 version locking."
---

# Chapter 3: Validation, smart types, and `Patch`

::: info Alpha workspace preview
This guide previews upcoming pre-1.0 alpha interfaces for applicative validation, opaque smart types, and partial updates and will be expanded with runnable starter walkthroughs as those modules land on `main`. For the application scaffold, migrations `0001` through `0004`, and `camavel` CLI shipping on `main` today, start with [Getting started](/guide/getting-started) and [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
:::

## What this chapter will cover

Chapter 3 standardizes request validation and optimistic concurrency across Inertia v3, `Camavel_html` + HTMX, and JSON API endpoints:

1. **Applicative error accumulation (`Camavel.Validation.Syntax`):** Collects every field validation error in one pass using `let+` and `and+`.
2. **`.mli`-abstract smart constructors:** Enforces domain invariants for `Email.t`, `Post_title.t`, `Post_subtitle.t`, `Team_slug.t`, and `Password_plain.t` at module boundaries.
3. **Unique-constraint field adapters:** Combines `Camavel_db.Tx.savepoint_on_unique` with `Field_errors.t` so PostgreSQL `23505` and SQLite unique violations render directly beside the conflicting form field.
4. **3-state `Patch.t` and optimistic `version` locking:** Distinguishes `Keep`, `Clear`, and `Set` across `usePatchForm` and server HTML forms, returning structured `409 Conflict` / Inertia error-bag feedback on stale edits.

```ocaml
(* Preview: accumulating multiple smart-constructor checks in one pass *)
let validate_create_post ~title ~slug ~subtitle =
  let open Camavel.Validation.Syntax in
  let+ title = Camavel.Validation.field "title" Post_title.of_string title
  and+ slug = Camavel.Validation.field "slug" Post_slug.of_string slug
  and+ subtitle = Camavel.Validation.optional_field "subtitle" Post_subtitle.of_string subtitle in
  (title, slug, subtitle)
```

See also [Validation, smart constructors, and Patch](/guide/validation-and-patches) and [Chapter 4: Policies and browser security](/tutorial/04-policies-and-security).
