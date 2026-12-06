---
title: "Chapter 5: File uploads and local storage"
description: "Pre-1.0 alpha preview of Chapter 5 covering migration 0006, streaming multipart_form-eio uploads, magic-byte sniffing, atomic Storage.Local, and authorized downloads."
---

# Chapter 5: File uploads and local storage

::: info Alpha workspace preview
This guide previews upcoming pre-1.0 alpha interfaces for streaming file uploads and atomic local storage and will be expanded with runnable starter walkthroughs as those modules land on `main`. For the application scaffold, migrations `0001` through `0004`, and `camavel` CLI shipping on `main` today, start with [Getting started](/guide/getting-started) and [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
:::

## What this chapter will cover

Chapter 5 adds safe, bounded-memory file uploads and authorized downloads for post attachments:

1. **Migration `0006_add_attachment_checksum_and_visibility.sql` (+ `.sqlite.sql`):** Adds `sha256_hex`, `visibility` (`'private' | 'team'`), and `uploaded_by` foreign key to `post_attachments`.
2. **Streaming `Camavel_http.Multipart`:** Parses multipart bodies over `multipart_form-eio` with constant RAM, enforcing per-part and total byte caps (`413`) and magic-byte MIME sniffing to block disguised HTML, SVG, or executable uploads.
3. **Atomic `Camavel.Storage.Local`:** Stages uploads in `storage/app/.tmp/`, promotes committed files with `Eio.Path.rename`, rejects path traversal keys, and removes `.tmp` files immediately on cancellation or validation errors.
4. **Authorized attachment downloads:** Checks `Attachment_policy` before streaming files with `Content-Disposition: attachment; filename*=UTF-8''...` and `X-Content-Type-Options: nosniff`.

```ocaml
(* Preview: staging an attachment outside Tx.t before recording metadata *)
let store_attachment env ~principal ~post_id ~part =
  let* staged = Camavel.Storage.Local.put_stream env.storage ~policy part in
  match Models.Publishing.attach_file env.db ~post_id ~uploaded_by:principal.user_id staged with
  | Ok record -> Ok record
  | Error err ->
      Camavel.Storage.Local.delete_best_effort env.storage staged.storage_key;
      Error err
```

See also [Uploads and local storage](/guide/uploads-and-storage) and [Chapter 6: Typed mail and dev capture](/tutorial/06-typed-mail-and-capture).
