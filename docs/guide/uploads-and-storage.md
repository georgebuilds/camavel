---
title: Uploads and local storage
description: "Streaming multipart_form-eio uploads, 512-byte magic-signature MIME sniffing, traversal-proof atomic local storage, and RFC 5987 authorized downloads."
---

# Uploads and local storage

Camavel streams `multipart/form-data` uploads directly to disk with bounded memory, verifies file content from the first 512 bytes rather than trusting client headers or extensions, promotes staging files atomically inside a confined local storage root, and serves authorized downloads with hardened response headers.

## Streaming multipart intake and magic-byte sniffing

`Camavel_http.Multipart.parse_request` consumes `Camavel_http.Request.body_stream` through `multipart_form-eio` on a child `Eio.Switch.t`:

- Enforces five explicit limits (`max_files`, `max_fields`, `max_field_bytes`, `max_file_bytes`, and `max_total_bytes`), returning deterministic `413 Content Too Large` responses with `Connection: close` when exceeded.
- Inspects at most the first 512 bytes with `Camavel_http.Mime_sniff.sniff` before writing past the initial prefix, allowing `application/pdf`, `image/png`, `image/jpeg`, `image/webp`, and valid UTF-8 `text/plain`, while rejecting empty files, disguised HTML/SVG/XML, executable binaries (ELF, PE/MZ, Mach-O, WebAssembly), shebang scripts, and `%PDF-` active-content polyglots.
- Computes an incremental `Digestif.SHA256` hex digest in a single streaming pass into `0o600` `.part` staging files and unlinks staging files immediately on validation errors, limit overflows, or fiber cancellation.

```ocaml
let upload_limits : Camavel_http.Multipart.limits =
  {
    max_files = 1;
    max_fields = 12;
    max_field_bytes = 4096;
    max_file_bytes = 10_485_760L;
    max_total_bytes = 10_616_832;
    allowed_mimes = Camavel_http.Mime_sniff.default_allowlist;
  }
```

## Traversal-proof keys and atomic local storage

`Camavel.Storage` separates server-owned object keys from public wire contracts:

- `Camavel.Storage.Key.t` is an abstract CSPRNG UUIDv4 key generated via `Mirage_crypto_rng` and excluded from `Camavel_shared.Contract.t` so internal storage paths cannot serialize into Inertia props or JSON DTOs.
- `Camavel.Storage.Local` confines operations under `storage/app/` using lexical validation, `Eio.Path.with_subtree`, and `~follow:false` symlink rejection.
- `Camavel.Storage.store_staged` promotes verified `.tmp/<uuid>.part` files into permanent storage via atomic same-filesystem `Eio.Path.rename`, and `Camavel.Storage.Local.sweep_stale_tmp` reclaims stale orphan `.part` files safely.
- `Camavel.Storage.Fake` supports deterministic per-operation fault injection (`fail_next_on`) and `delete_calls` inspection for tests.

## Compensating cleanup and RFC 5987 downloads

Filesystem I/O stays outside `Camavel_db.Tx.t`:

1. Upload controllers verify `Attachment_policy.can_upload` before reading the request body, stream and promote the verified blob outside `Tx.t`, and then insert metadata into `post_attachments` (migration `0006`) inside `Camavel_db.Tx.transaction`. If the database transaction returns an error or cancels, a compensating `storage.delete` call runs under `Eio.Cancel.protect` so zero orphan blobs remain.
2. Delete endpoints commit the database row deletion first and unlink blobs strictly post-commit (including cascading parent post deletions).
3. Download endpoints verify `Attachment_policy.can_download` and blob existence before streaming with `Camavel_http.Content_disposition.download_headers` (`Content-Disposition: attachment; filename="..."; filename*=UTF-8''...`, `X-Content-Type-Options: nosniff`, `Cache-Control: private, no-store`, `Content-Security-Policy: sandbox`, `Cross-Origin-Resource-Policy: same-origin`, and `ETag`).

See also [Chapter 5: File uploads and local storage](/tutorial/05-uploads-and-storage) and [Migrations and schema drift](/guide/migrations).
