---
title: Validation, smart constructors, and Patch
description: "Pre-1.0 alpha preview of applicative Camavel.Validation, opaque .mli smart constructors, unique-constraint field error adapters, 3-state Patch.t, and optimistic locking."
---

# Validation, smart constructors, and Patch

::: info Alpha workspace preview
This guide previews upcoming pre-1.0 alpha interfaces for validation, smart constructors, and partial updates and will be expanded with runnable starter walkthroughs as those modules land on `main`. For the application scaffold, migrations `0001` through `0004`, and `camavel` CLI shipping on `main` today, start with [Getting started](/guide/getting-started) and [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
:::

## Foundations already on `main`

Several core building blocks are already live in `packages/camavel/`, `packages/camavel_shared/`, and `starter/`:

- `Camavel.Validation` and `Camavel.Validation.Syntax` (`let+` and `and+`) accumulate multiple field errors in a single pass instead of stopping at the first invalid input.
- `Camavel_shared.Patch.t` (`Keep | Clear | Set of 'a`) distinguishes omitted JSON keys from explicit `null` clears across both native OCaml and generated TypeScript (`usePatchForm`).
- `starter/app/domain/posts.ml` models opaque smart types (`Post_title.t`, `Post_slug.t`, `Post_subtitle.t`, `Post_body.t`) and `starter/app/models/publishing.ml` enforces optimistic `version` locking on updates.
- `Camavel_db.Tx.savepoint_on_unique` maps PostgreSQL `23505` and SQLite unique constraint failures cleanly without leaving PostgreSQL transactions in `25P02`.

## Upcoming alpha interfaces

The expanded validation package standardizes these patterns across all controllers and requests:

- **Shared `.mli`-abstract smart constructors:** Reusable `Email.t`, `Password_plain.t`, `Team_slug.t`, `Post_title.t`, and `Post_subtitle.t` types with unified normalization and error messages.
- **Structured `422` JSON and Inertia error-bag adapters:** One responder turns `Field_errors.t` into either JSON `422 Unprocessable Entity` payloads for API routes or `303` error-bag redirects for Inertia forms.
- **Unified `Tx.on_unique` to `Field_errors` mapping and `409 Conflict` helpers:** Direct combinators for binding database uniqueness and optimistic `version` conflicts straight into form error bags.

```ocaml
(* Preview applicative request validation *)
let validate_post_patch ~title ~subtitle =
  let open Camavel.Validation.Syntax in
  let+ title = Camavel.Validation.patch_field ~field:"title" Post_title.of_string title
  and+ subtitle =
    Camavel.Validation.patch_field ~field:"subtitle" Post_subtitle.of_string subtitle
  in
  (title, subtitle)
```

Track progress on [Roadmap and status](/reference/roadmap) and [Chapter 3: Validation, smart types, and Patch](/tutorial/03-validation-and-patch).
