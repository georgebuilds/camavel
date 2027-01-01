---
title: Uploads and local storage
description: "Streaming multipart_form-eio uploads, early 413 caps, 512-byte magic-byte Mime_sniff, traversal-proof Storage.Key and atomic Local storage, HKDF-HMAC temporary local-disk URLs, compensating cleanup outside Tx.t, RFC 5987 downloads, and Storage.Fake."
---

# Uploads and local storage

Camavel handles file uploads with bounded memory, content-verified MIME detection, atomic confined disk storage, transaction-safe compensating cleanup, and hardened RFC 5987 downloads.

## Streaming `Multipart` and early `413` caps

`camavel_http` declares `multipart_form >= 0.8.0` and `multipart_form-eio >= 0.8.0`. `Camavel_http.Multipart.parse_request` parses `multipart/form-data` requests directly from `Request.body_stream` using `multipart_form-eio` on a child `Eio.Switch.t`:

1. Normalizes the `Content-Type` header by appending `"\r\n"` before parsing via `Multipart_form.Content_type.of_string` and verifying `multipart/form-data` with a boundary parameter.
2. Runs `Multipart_form_eio.stream ~sw:parse_sw ~bounds:16 ~buffer_size:16_384` paired inside `Eio.Fiber.both` with a promise-abort watcher so stream parse errors or byte-limit cutoffs cancel waiting `Eio.Stream.take` operations immediately without hanging fibers.
3. Enforces all five size limits in `Multipart.limits` (`max_files`, `max_fields`, `max_field_bytes`, `max_file_bytes`, and `max_total_bytes`), streaming file chunks directly into `0o600` temporary files (`<temp_dir>/<uuid>.part`) while computing an incremental `Digestif.SHA256` hex digest so heap RSS stays flat even on multi-MiB uploads. PNG, JPEG, and WebP parts also enforce `max_image_width` and `max_image_height` (8192 pixels each by default).
4. `Multipart.is_payload_too_large` classifies all five overflow variants (`Too_many_files`, `Too_many_fields`, `Field_too_large`, `File_too_large`, `Total_bytes_exceeded`) deterministically for HTTP `413 Content Too Large` responses with `Connection: close`.
5. Registers an `Eio.Switch.on_release (Request.sw req)` hook for every staged file and immediately unlinks all `.part` files on errors or fiber cancellation.

## 512-byte magic-byte `Mime_sniff`

Camavel never trusts client-supplied `Content-Type` headers or filename extensions. Before writing past the initial 512-byte scratch buffer of each file part, `Camavel_http.Mime_sniff.sniff` classifies the payload from its magic signature:

| Verified variant | Canonical MIME | Magic-byte / content rule |
| --- | --- | --- |
| `Pdf` | `application/pdf` | `%PDF-1.` or `%PDF-2.` at offset 0 AND zero `<html`, `<script`, `<svg`, `<!doctype`, or `<iframe` tags before `stream` |
| `Png` | `image/png` | `>= 24` bytes starting with `\x89PNG\r\n\x1a\n` and `IHDR` at bytes `12..15` |
| `Jpeg` | `image/jpeg` | `>= 4` bytes starting with `\xff\xd8\xff` |
| `Webp` | `image/webp` | `>= 12` bytes with `RIFF` at `0..3` and `WEBP` at `8..11` |
| `Text_plain` | `text/plain` | Non-empty valid UTF-8 with zero NUL bytes and zero non-whitespace control bytes |

`Mime_sniff.sniff` explicitly blocks disguised HTML, XHTML, XML, SVG, and PDF/HTML polyglots (`Blocked_active_content`) as well as ELF, PE/MZ, Mach-O, WebAssembly, and `#!` shebang executables (`Blocked_executable`), returning HTTP `422 Unprocessable Entity` before disk writes continue.

### Pure-OCaml image dimensions and decode-safety caps

`Camavel_http.Mime_sniff.image_dimensions` reads declared width and height directly from PNG `IHDR`, JPEG `SOF0` through `SOF2`, and WebP `VP8 ` (lossy), `VP8L` (lossless), or `VP8X` (extended canvas) headers. It uses no image decoder, no pixel allocation, and no C binding, validates segment and RIFF chunk lengths, rejects zero dimensions, and returns `Image_dimensions_exceeded` before application code can decode oversized pixels:

```ocaml check
let inspect_image_header ?max_width ?max_height (prefix : string) =
  match
    Camavel_http.Mime_sniff.image_dimensions ?max_width ?max_height prefix
  with
  | Ok dimensions ->
      Ok (dimensions.width, dimensions.height)
  | Error rejection ->
      Error (Camavel_http.Mime_sniff.rejection_to_user_message rejection)
```

`Multipart.parse_request` retains at most `Mime_sniff.max_image_header_bytes` (64 KiB) of each image while its header is still incomplete, checks every new chunk for an oversized declaration, skips JPEG APP/COM segments and non-image WebP chunks with bounds checks, and requires a complete image header before staging succeeds. Malformed, truncated, or unsupported image headers surface as `Multipart.Mime_rejected` and leave no `.part` files behind.

```ocaml check
let sniff_and_build_download_headers (prefix : string) =
  let limits : Camavel_http.Multipart.limits =
    {
      Camavel_http.Multipart.default_limits with
      max_files = 1;
      max_file_bytes = 10_485_760L;
      max_total_bytes = 10_616_832;
    }
  in
  match
    Camavel_http.Mime_sniff.sniff ~allowlist:limits.allowed_mimes
      ~is_complete:true prefix
  with
  | Error rejection ->
      Error (Camavel_http.Mime_sniff.rejection_to_user_message rejection)
  | Ok verified ->
      let mime_type = Camavel_http.Mime_sniff.to_mime_string verified in
      Ok
        (Camavel_http.Content_disposition.download_headers
           ~filename:"quarterly-report.pdf" ~mime_type ~byte_size:2048L
           ~sha256_hex:
             "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
```

## Traversal-proof `Storage.Key` and `Local`

`Camavel.Storage.Key.t` is an abstract, server-owned CSPRNG UUIDv4 storage key (`Storage.Key.generate ~namespace:"attachments" ()`). `Storage.Key.of_string` rejects NUL bytes, backslashes, control bytes, leading/trailing slashes, empty segments, `.` or `..`, any dot-prefixed segment (blocking `.tmp` access), and characters outside `[A-Za-z0-9._-]`.

`Storage.Key.t` intentionally lacks a `Camavel_shared.Contract.t` codec so internal filesystem keys cannot serialize into Inertia props or JSON API responses at compile time:

```ocaml check compile-fail
(* expect-error: Type string is not compatible with type Camavel.Storage.Key.t *)
let (_ : Camavel.Storage.Key.t Camavel_shared.Contract.t) =
  Camavel_shared.Contract.string
```

`Camavel.Storage.Local.make ~fs ~clock ~root` confines all disk access under `STORAGE_LOCAL_ROOT` (default `storage/app`):

- Creates `<root>` (`0o750`) and `<root>/.tmp` (`0o700`), opening operations inside `Eio.Path.with_subtree` and passing `~follow:false` so kernel path resolution cannot follow symlinks out of `<root>`.
- `Storage.store_staged` promotes a verified `Multipart.staged_file` from `<root>/.tmp/<uuid>.part` into its permanent path via atomic same-filesystem `Eio.Path.rename` and invokes `staged.mark_promoted ()`.
- `Storage.Local.sweep_stale_tmp` reclaims abandoned `*.part` files older than `max_age_s` (default `3600.0` seconds) safely at application boot.

## Temporary local-disk URLs with `Camavel_http.Signed_url`

`Camavel_http.Signed_url` provides the local-disk counterpart to an S3 presigned URL. `Signed_url.temporary` signs the request method, encoded absolute path, sorted query pairs (including duplicates), and an expiry epoch using HMAC-SHA256 with the dedicated `camavel.signed_url.v1` HKDF-SHA256 subkey from `APP_KEY`. `Signed_url.verify_request` recanonicalizes the incoming request, compares raw MACs with `Eqaf.equal`, and accepts the URL strictly while `now < expires`.

Use a server-owned `Storage.Key` in the signed query, not a raw filesystem path. The route must still confine reads through `Storage.Local`, return `Cache-Control: private, no-store`, and apply the application's download policy. A signature proves that Camavel issued the capability URL; it does not make an arbitrary path safe to read. The URL host is intentionally outside the signed representation, so deploy behind the expected HTTPS origin and verify only the request path and query at the application boundary.

```ocaml check
let temporary_local_download ~(app_key : Camavel.Secret.t) ~(now : int64) =
  Camavel_http.Signed_url.temporary ~app_key ~meth:Camavel_http.Method.GET
    ~base_url:"https://app.example.com" ~path:"/media/download"
    ~query:[ ("key", "attachments/hero.png") ] ~now ~ttl_s:300 ()

let verify_local_download
    ~(app_key : Camavel.Secret.t)
    ~(now : int64)
    (req : Camavel_http.Request.t) =
  match Camavel_http.Signed_url.verify_request ~app_key ~now req with
  | Ok () -> Camavel_http.Response.text Camavel_http.Status.ok "verified"
  | Error _ ->
      Camavel_http.Response.text Camavel_http.Status.forbidden
        "invalid or expired URL"
```

`Signed_url.sign` also accepts an explicit `expires` epoch, while `Signed_url.verify` verifies absolute or origin-relative URL strings outside a request handler. The reserved `expires` and `signature` parameters cannot appear in caller-supplied query pairs, and malformed duplicates, non-canonical epochs, invalid Base64URL signatures, and URL fragments are rejected.

## Compensating cleanup outside `Tx.t`

Filesystem writes and object deletes never run inside an open `Camavel_db.Tx.t`:

1. **Upload flow (`Starter_app.Http.Controllers.Post_attachments`):** Checks `Attachment_policy.upload` before reading the request stream, parses and sniffs the multipart payload, promotes the staged file via `Storage.store_staged`, and then enters `Camavel_db.Tx.transaction` to lock the parent `posts` row (`FOR UPDATE` on PostgreSQL; `BEGIN IMMEDIATE` on SQLite), re-check `Attachment_policy.upload`, enforce the `20`-attachment cap (`Models.Attachments.max_attachments_per_post`), and insert the `post_attachments` row. If the transaction returns `Error _`, raises, or cancels, a compensating `env.storage.delete` runs under `Eio.Cancel.protect` so zero orphan blobs remain on disk.
2. **Delete flow:** Commits the SQL `DELETE ... RETURNING storage_key` inside `Tx.t` first, then unlinks the storage blob strictly after commit (`delete_attachment_with_post_commit_unlink` and `Publishing_service.delete_post_with_storage`) so rolled-back deletes never lose live files.

## RFC 5987 downloads and migration `0006`

Migration `0006_add_attachment_checksum_and_visibility.sql` (and its `.sqlite.sql` table-rebuild companion) extends `post_attachments` with:

- `sha256_hex TEXT NOT NULL` (64 lowercase hex characters; temporary backfill default dropped via `ALTER COLUMN sha256_hex DROP DEFAULT` on PostgreSQL so no stale default lingers).
- `visibility TEXT NOT NULL DEFAULT 'team' CHECK (visibility IN ('private', 'team'))`.
- `uploaded_by UUID REFERENCES users(id) ON DELETE SET NULL` (backfilled from `posts.author_id` and indexed by `idx_post_attachments_uploaded_by`).

Download handlers verify `Attachment_policy.download`, open the blob via `env.storage.with_stream`, and emit hardened headers via `Camavel_http.Content_disposition.download_headers`:

- `Content-Disposition: attachment; filename="<ascii_fallback>"; filename*=UTF-8''<rfc5987>` after `sanitize_filename` strips path separators, control characters, and Unicode bidirectional override/isolate codepoints (`U+200E`, `U+200F`, `U+202A..U+202E`, `U+2066..U+2069`).
- `X-Content-Type-Options: nosniff`, `Cache-Control: private, no-store`, `Content-Security-Policy: sandbox`, `Cross-Origin-Resource-Policy: same-origin`, and `ETag: "sha256:<sha256_hex>"`.

## Testing with `Storage.Fake` fault hooks

`Camavel.Storage.Fake` provides an in-memory storage service with deterministic fault injection (`fail_next`, `fail_next_on` for `` `Put | `Put_stream | `Promote | `Get | `With_stream | `Exists | `Delete ``) and audit inspection (`keys`, `inspect`, `delete_calls`). Pair it with `Camavel_test.Test_client.post_multipart` to test streaming uploads, polyglot rejections, and transaction-rollback compensating deletes without touching disk.

```ocaml check
let verify_storage_fake_and_keys () =
  let fake = Camavel.Storage.Fake.make () in
  let storage = Camavel.Storage.Fake.service fake in
  let key = Camavel.Storage.Key.generate ~namespace:"attachments" () in
  let key_str = Camavel.Storage.Key.to_string key in
  let _put_res =
    storage.put ~key:key_str ~content_type:"text/plain" "hello world"
  in
  Camavel.Storage.Fake.fail_next_on fake `Delete (`Io_error "simulated fault");
  let _del_res = storage.delete ~key:key_str in
  (Camavel.Storage.Fake.keys fake, Camavel.Storage.Fake.delete_calls fake)
```

## Optional S3 production driver (`camavel_driver_s3`)

Production deployments that store attachments in Amazon S3, Cloudflare R2, or MinIO opt into the isolated `camavel_driver_s3` package under `drivers/s3/` without adding cloud dependencies to the default starter lockfile.

`Camavel.Storage.Driver` preserves all seven record fields on `Camavel.Storage.t` while attaching optional presigners through an internal mutex-guarded ephemeron table (`Storage.Driver.presign`). Calling `Storage.Driver.presign` on `Storage.Local` returns `Error (`Unsupported_by_driver "local")`, whereas an S3-backed `Storage.t` returns a signed `Storage.presigned_url`:

```ocaml check
let request_presigned_download (storage : Camavel.Storage.t) (key : string) =
  Camavel.Storage.Driver.presign storage ~key ~http_method:`GET
    ~expires_in_s:300 ()
```

Key capabilities of `Camavel_driver_s3`:

- **Pure-OCaml AWS SigV4 (`Camavel_driver_s3.Sigv4`):** Implements RFC 3986 URI and query canonicalization, 4-step HMAC-SHA256 signing key derivation, header signing, presigned `GET` and `PUT` URL signing with `[1, 604800]` second TTL bounds, and multi-chunk `STREAMING-AWS4-HMAC-SHA256-PAYLOAD` chunk signatures without third-party AWS SDKs.
- **AWS S3, Cloudflare R2, and MinIO addressing (`S3_driver.Config`):** Supports virtual-hosted URLs (`https://<bucket>.s3.<region>.amazonaws.com/<key>`), Cloudflare R2 (`S3_driver.Config.cloudflare_r2` with `region = "auto"`), and MinIO path-style endpoints (`S3_driver.Config.minio`) while preserving non-default `:port` suffixes in signed `Host` headers and redacting `Secret.t` credentials in `Config.pp`.
- **Constant-memory streaming `put_stream` and `get_stream`:** Stages unknown-length streams in `64 KiB` chunks into an ephemeral `0o600` scratch file to compute exact `byte_size` and `Digestif.SHA256` while enforcing `?max_bytes`, then sends a fixed-length HTTP/1.1 `PUT` (`Content-Length`, not raw chunked transfer encoding) and unlinks the scratch file under `Fun.protect`. GET applies the configured timeout separately to request setup and each body read. Consumer work is outside that deadline. Short fixed-length responses return an I/O error, and buffered downloads also check the SHA-256 metadata when present.
- **Pluggable TLS wrapper:** Accepts an explicit `?https` two-way Eio flow wrapper so production executables wire `Tls_eio` at startup without pulling TLS packages into the minimum starter switch.

Build and test the isolated S3 overlay from the repository root after running `dune build @install`:

```sh
OCAMLPATH="$PWD/_build/install/default/lib" \
  dune build --profile ci --workspace dune-workspace.s3 --root drivers/s3 \
  @all @install @runtest @check @fmt
```

Continue with [Chapter 5: File uploads and local storage](/v0.4/tutorial/05-uploads-and-storage) and [Migrations and schema drift](/v0.4/guide/migrations).
