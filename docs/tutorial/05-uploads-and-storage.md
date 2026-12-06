---
title: "Chapter 5: File uploads and local storage"
description: "Chapter 5 covering migration 0006, streaming multipart_form-eio uploads, 512-byte magic-byte sniffing, atomic Storage.Local promotion, and RFC 5987 authorized downloads."
---

# Chapter 5: File uploads and local storage

Chapter 5 adds bounded-memory streaming file uploads, atomic local storage, and policy-checked RFC 5987 downloads to the starter publishing workspace across Inertia/Vue 3 (`Posts/Edit.vue`), `Camavel_html`/HTMX (`/html/posts/:post_id/edit`), and JSON APIs (`/api/posts/:post_id/attachments`).

## Schema migration `0006`

Migration `0006_add_attachment_checksum_and_visibility.sql` (and its `.sqlite.sql` companion) extends `post_attachments` without modifying migrations `0001` through `0005`:

- `sha256_hex`: 64-character lowercase hexadecimal SHA-256 digest (`NOT NULL` with check constraint).
- `visibility`: `'private'` or `'team'` (default `'team'`).
- `uploaded_by`: nullable foreign key referencing `users(id) ON DELETE SET NULL`, indexed by `idx_post_attachments_uploaded_by`.

Verify schema parity across SQLite 3 and PostgreSQL 16:

```bash
camavel migrate --migrations-dir starter/database/migrations --json
camavel migrate:check-drift --migrations-dir starter/database/migrations --json
camavel db:check --json
```

## Streaming intake, atomic promotion, and compensating rollback

Every upload controller keeps filesystem I/O strictly outside `Camavel_db.Tx.t`:

1. Load the parent post and authorize `Starter_app.Policies.Attachment_policy.can_upload` before calling `Camavel_http.Multipart.parse_request`, so unauthorized callers receive `403 Forbidden` with zero `.part` files written.
2. Parse and sniff the multipart stream into `storage/app/.tmp/<uuid>.part` (`0o600`), computing `sha256_hex` in a single pass.
3. Promote the staged file atomically with `Camavel.Storage.store_staged env.storage ~namespace:"attachments" staged_file`.
4. Re-verify policy and the 20-attachment-per-post limit inside `Camavel_db.Tx.transaction`, inserting the `post_attachments` row. On any transaction error or fiber cancellation, unlink the promoted blob outside `Tx.t` under `Eio.Cancel.protect`.

```ocaml
let store_staged_and_record ~env ~principal ~post_id ~validated =
  match Camavel.Storage.store_staged env.Camavel.Env.storage
          ~namespace:"attachments" validated.Starter_app.Http.Requests.Upload_attachment.file
  with
  | Error err -> Error (`Storage err)
  | Ok (storage_key, _meta) ->
      Starter_app.Http.Controllers.Post_attachments.persist_promoted_attachment
        ~env ~principal ~post_id ~storage_key ~validated ()
      |> Result.map_error (fun err -> `Domain err)
```

## Hardened RFC 5987 streaming downloads

`GET /posts/:post_id/attachments/:attachment_id/download` (and `/api/posts/:post_id/attachments/:attachment_id/download`) authorizes `Attachment_policy.can_download`, verifies the blob exists before committing status `200`, and emits `Camavel_http.Content_disposition.download_headers` (`Content-Disposition: attachment; filename="..."; filename*=UTF-8''...`, `X-Content-Type-Options: nosniff`, `Cache-Control: private, no-store`, `Content-Security-Policy: sandbox`, `Cross-Origin-Resource-Policy: same-origin`, and `ETag`) while streaming file bytes via `Camavel_http.Response.stream`.

See also [Uploads and local storage](/guide/uploads-and-storage) and [Chapter 6: Typed mail and dev capture](/tutorial/06-typed-mail-and-capture).
