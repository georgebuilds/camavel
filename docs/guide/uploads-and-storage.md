---
title: Uploads and local storage
description: "Pre-1.0 alpha preview of streaming multipart_form-eio uploads, magic-byte MIME sniffing, atomic local storage staging, and authorized attachment downloads."
---

# Uploads and local storage

::: info Alpha workspace preview
This guide previews upcoming pre-1.0 alpha interfaces for streaming file uploads and atomic local storage and will be expanded with runnable starter walkthroughs as those modules land on `main`. For the application scaffold, migrations `0001` through `0004`, and `camavel` CLI shipping on `main` today, start with [Getting started](/guide/getting-started) and [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
:::

## Foundations already on `main`

The repository already ships the storage capability interface, multipart dependencies, and starter attachment schema:

- `Camavel.Storage` defines the pluggable closure record interface on `Camavel.Env.t`, with an in-memory fake in `Camavel_test.Env_mock`.
- `multipart_form` and `multipart_form-eio` are pinned in `camavel.opam.locked` and `dune-project`.
- Migration `0004_add_post_subtitle_and_attachment_ref.sql` creates `post_attachments` with unique `storage_key` and positive `byte_size` constraints.
- `Camavel_http` enforces streaming request byte limits with early `413 Content Too Large` rejection and constant bounded memory.

## Upcoming alpha interfaces

The uploads and local storage module builds on these foundations with:

- **`Camavel_http.Multipart`:** Streaming `multipart_form-eio` parser enforcing per-part and total byte caps, rejecting disguised HTML, SVG, or executable payloads via magic-byte MIME sniffing.
- **`Camavel.Storage.Local`:** Traversal-proof storage keys staged in `storage/app/.tmp/` and promoted atomically via `Eio.Path.rename`, cleaning up temporary files immediately when an upload is cancelled or rejected.
- **Migration `0006` and starter attachment routes:** Adds `sha256_hex`, `visibility`, and `uploaded_by` to `post_attachments`, plus authorized upload, delete, and download endpoints emitting `Content-Disposition: attachment; filename*=UTF-8''...` and `X-Content-Type-Options: nosniff`.

```ocaml
(* Preview streaming upload policy configuration *)
let attachment_policy =
  Camavel_http.Multipart.Policy.make
    ~max_part_bytes:(5 * 1024 * 1024)
    ~max_total_bytes:(10 * 1024 * 1024)
    ~allowed_mimes:[ "image/png"; "image/jpeg"; "application/pdf" ]
    ()
```

Track progress on [Roadmap and status](/reference/roadmap) and [Chapter 5: File uploads and local storage](/tutorial/05-uploads-and-storage).
