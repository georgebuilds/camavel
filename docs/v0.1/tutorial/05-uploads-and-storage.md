---
title: "Chapter 5: File uploads and local storage"
description: "Apply migration 0006, stream multipart/form-data uploads with early 413 caps and 512-byte Mime_sniff, promote Storage.Key.t blobs atomically with compensating cleanup, and serve RFC 5987 downloads."
---

# Chapter 5: File uploads and local storage

## Goal and prerequisites

In this chapter you add post file attachments that stream in constant bounded memory, verify file signatures from the first 512 bytes, store blobs atomically under opaque `Camavel.Storage.Key.t` paths, clean up orphan files automatically on transaction failure or cancellation, and serve authorized downloads with hardened RFC 5987 and `Content-Security-Policy: sandbox` headers. You build on [Chapter 4: Policies and browser security](/v0.1/tutorial/04-policies-and-security).

## Files touched

- `starter/database/migrations/0006_add_attachment_checksum_and_visibility.{sql,sqlite.sql}`
- `starter/shared/posts_contract.{mli,ml}`
- `starter/app/http/requests/upload_attachment.{mli,ml}`
- `starter/app/models/attachments.{mli,ml}`
- `starter/app/http/controllers/post_attachments.{mli,ml}`
- `starter/resources/js/pages/Posts/Edit.vue`

## Step-by-step implementation

### 1. Apply migration `0006` on SQLite 3 and PostgreSQL 16

Migration `0006_add_attachment_checksum_and_visibility.sql` extends `post_attachments` with `sha256_hex` (`64` lowercase hex chars, dropping the temporary backfill default via `ALTER COLUMN sha256_hex DROP DEFAULT`), `visibility` (`'private' | 'team'`), and `uploaded_by` (`ON DELETE SET NULL`, backfilled from `posts.author_id` and indexed via `idx_post_attachments_uploaded_by`). Its `.sqlite.sql` companion performs an atomic table rebuild (`post_attachments_new`) so both catalogs remain 100% structurally identical:

```bash
dune exec camavel -- migrate --json
dune exec camavel -- migrate:check-drift --json
```

### 2. Authorize early and stream `multipart/form-data` with 512-byte `Mime_sniff`

`Starter_app.Http.Controllers.Post_attachments` authorizes `Attachment_policy.upload ~principal ~active_team post` before reading the request body, then calls `Camavel_http.Multipart.parse_request ~limits:Requests.Upload_attachment.upload_limits ~temp_dir req`:

- Limits: `max_files = 1`, `max_fields = 12`, `max_field_bytes = 4096`, `max_file_bytes = 10_485_760L` (10 MiB), `max_total_bytes = 10_616_832`. Exceeding any limit aborts the stream early with HTTP `413` and unlinks `.part` files immediately.
- `Camavel_http.Mime_sniff.sniff` inspects the first 512 bytes against `Mime_sniff.default_allowlist` (`Pdf`, `Png`, `Jpeg`, `Webp`, `Text_plain`), rejecting disguised `<script>`, HTML/SVG/XML polyglots, and native/shebang executables with HTTP `422`.

```ocaml check
let validate_parsed_attachment (parsed : Camavel_http.Multipart.parsed) :
    Starter_app.Http.Requests.Upload_attachment.validated Camavel.Validation.t =
  Starter_app.Http.Requests.Upload_attachment.validate parsed
```

### 3. Promote staged blobs atomically under opaque `Storage.Key.t`

`Camavel.Storage.store_staged env.storage ~namespace:"attachments" staged` generates a CSPRNG UUIDv4 `Camavel.Storage.Key.t` and atomically renames `storage/app/.tmp/<uuid>.part` (`0o600`) into `storage/app/attachments/...`.

Because `Storage.Key.t` intentionally lacks a `Camavel_shared.Contract.t` codec, attempting to expose internal storage keys on a public DTO fails at compile time:

```ocaml check compile-fail
(* expect-error: Type string is not compatible with type Camavel.Storage.Key.t *)
let leaked_storage_key : Camavel.Storage.Key.t Camavel_shared.Contract.t =
  Camavel_shared.Contract.string
```

### 4. Wrap metadata inserts in compensating cleanup outside `Tx.t`

`Post_attachments.persist_promoted_attachment` keeps all filesystem I/O outside `Camavel_db.Tx.t`. Inside `Tx.transaction`, it locks the parent `posts` row (`FOR UPDATE` on PostgreSQL; `BEGIN IMMEDIATE` on SQLite), re-checks `Attachment_policy.upload`, enforces the `20`-attachment cap per post, and inserts the `post_attachments` row. Whenever the transaction returns `Error _`, raises, or is cancelled, a compensating `env.storage.delete` runs inside `Eio.Cancel.protect` so zero orphan blobs remain. Deleting an attachment or its parent post commits the SQL delete first and unlinks blobs strictly post-commit.

```ocaml check
let persist_and_batch_load
    ~(env : Camavel.Env.t)
    ~(principal : Camavel_http.Session.Principal.t)
    ~(post_id : Starter_shared.Ids.Post_id.t)
    ~(storage_key : Camavel.Storage.Key.t)
    ~(validated : Starter_app.Http.Requests.Upload_attachment.validated)
    ~(posts : Starter_app.Domain.Posts.post list) =
  let inserted =
    Starter_app.Http.Controllers.Post_attachments.persist_promoted_attachment
      ~env ~principal ~post_id ~storage_key ~validated ()
  in
  let loaded =
    Camavel_db.Tx.transaction env.db (fun tx ->
        Ok (Starter_app.Models.Attachments.batch_load_for_posts_tx tx posts))
  in
  (inserted, loaded)
```

### 5. Serve authorized RFC 5987 downloads and test faults with `Storage.Fake`

`Post_attachments.download` checks `Attachment_policy.download`, streams bytes via `env.storage.with_stream`, and emits `Camavel_http.Content_disposition.download_headers` (`attachment; filename="..."; filename*=UTF-8''...` with BiDi characters stripped, `X-Content-Type-Options: nosniff`, `Cache-Control: private, no-store`, `Content-Security-Policy: sandbox`, `Cross-Origin-Resource-Policy: same-origin`, and `ETag`).

In feature tests (`starter/test/feature/attachments_feature_test.ml`), `Camavel_test.Test_client.post_multipart` paired with `Camavel.Storage.Fake.fail_next_on` exercises rollback cleanup and download authorization deterministically without disk state.

## Observable checkpoint

1. Run the MIME sniffing, storage confinement, multipart streaming, and attachment feature suites:

```bash
dune runtest starter/test/unit starter/test/http starter/test/feature
```

2. With `camavel dev` running, upload a valid PNG on `/posts/:id/edit` and then upload a file containing `<script>alert(1)</script>` renamed to `evil.pdf`:

- Confirm `evil.pdf` is rejected with HTTP `422` and `ls -A storage/app/.tmp` shows zero leftover `.part` files.
- Download the valid PNG from `GET /posts/:post_id/attachments/:attachment_id/download` and inspect `Content-Disposition: attachment; filename=...; filename*=UTF-8''...`, `X-Content-Type-Options: nosniff`, and `Content-Security-Policy: sandbox`.

## Next chapter and related core concept

Continue to [Chapter 6: Typed mail and dev capture](/v0.1/tutorial/06-typed-mail-and-capture), and review [Uploads and local storage](/v0.1/guide/uploads-and-storage) and [Direct-style Eio, Env.t, and Tx.t](/v0.1/concepts/eio-env-and-tx).
