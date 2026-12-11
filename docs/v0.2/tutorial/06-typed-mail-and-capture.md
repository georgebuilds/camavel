---
title: "Chapter 6: Typed mail and dev capture"
description: "Apply migration 0007, build dual-body Welcome_mail, Password_reset_mail, and Post_published_mail mailables, inspect deliveries in /_dev/mail, enqueue atomically via Mail.queue tx, and assert with Mail_assertions."
---

# Chapter 6: Typed mail and dev capture

## Goal and prerequisites

In this chapter you add typed dual-body application emails (`Welcome_mail`, `Password_reset_mail`, and `Post_published_mail`), inspect captured deliveries locally in `storage/mail-capture/` and the sandboxed `/_dev/mail` inbox (verifying `404` in production), enqueue mailables atomically inside `Camavel_db.Tx.t` over migration `0007`, and assert deliveries in memory with `Camavel_test.Mail_assertions`. You build on [Chapter 5: File uploads and local storage](/v0.2/tutorial/05-uploads-and-storage).

## Files touched

- `starter/database/migrations/0007_create_mail_outbox_audit.{sql,sqlite.sql}`
- `starter/app/mail/{mail_layout,welcome_mail,password_reset_mail,post_published_mail,mail_registry}.{mli,ml}`
- `starter/app/routes/web.ml`
- `starter/app/services/publishing_service.ml`
- `starter/test/feature/test_mail_outbox_and_inspector.ml`

## Step-by-step implementation

### 1. Apply migration `0007` (`mail_outbox_audit`) on SQLite 3 and PostgreSQL 16

Migration `0007_create_mail_outbox_audit.sql` (with its `.sqlite.sql` companion) creates `mail_outbox_audit` (`id`, unique `job_id`, `mailable_name`, `queue`, `payload_version`, unique `idempotency_key`, `recipient_to`, `subject`, `status IN ('queued', 'sent', 'failed')`, `driver`, `provider_message_id`, `last_error`, `queued_at`, `sent_at`) plus `idx_mail_outbox_audit_status_queued` and `idx_mail_outbox_audit_mailable_queued`:

```bash
dune exec camavel -- migrate --json
dune exec camavel -- migrate:check-drift --json
```

### 2. Build `Welcome_mail`, `Password_reset_mail`, and `Post_published_mail`

All three starter mailables share `Starter_app.Mail.Mail_layout.render_card` (zero-PPX `Camavel_html` 600px HTML5 table layout validating `cta_href` to reject `javascript:` and `data:` URLs) paired with a mandatory plain-text renderer:

- `Starter_app.Mail.Welcome_mail`: greets newly registered accounts.
- `Starter_app.Mail.Password_reset_mail`: builds reset URLs strictly via `Mail_layout.join_base_url ~base_url:ctx.app_url` (anchored to `Config.app_url`), never reading untrusted request `Host` or `X-Forwarded-Host` headers.
- `Starter_app.Mail.Post_published_mail`: notifies team subscribers when a verified author publishes a post.

Because every mailable payload requires a `Camavel_shared.Contract.t`, raw `Camavel.Secret.t` values are rejected at compile time and cannot enter queued mail payloads:

```ocaml check compile-fail
(* expect-error: Type string is not compatible with type Camavel.Secret.t *)
let secret_mailable_payload : Camavel.Secret.t Camavel_shared.Contract.t =
  Camavel_shared.Contract.string
```

### 3. Inspect captured deliveries in `storage/mail-capture/` and `/_dev/mail`

`Starter_app.Routes.Web.dev_entries` mounts `Camavel.Mail.Dev_inspector.router_entries ~config ~fs ()`:

- In `development` and `test`, `Capture_driver` writes paired `.eml` and `.json` files atomically under `storage/mail-capture/`, and `/_dev/mail` renders an inbox with extracted action URLs and a sandboxed `<iframe sandbox="" srcdoc="...">` preview.
- In `APP_ENV=production`, both the router entries and `Dev_inspector.handler` return HTTP `404 Not Found` with `Cache-Control: no-store` without reading disk.

### 4. Enqueue atomically via `Mail.queue tx` and assert with `Mail_assertions`

Inside `Camavel_db.Tx.transaction`, call `Camavel.Mail.queue tx mailable payload` to insert correlated `jobs` and `mail_outbox_audit` rows atomically. Calling synchronous `Camavel.Mail.send_now` while `Camavel_db.Tx.is_active_in_fiber ()` is `true` returns ``Error `Mail_io_inside_transaction`` immediately. Register all starter mailables with `Starter_app.Mail.Mail_registry.register_all` so background workers process queued mail jobs outside `Tx.t` and update `mail_outbox_audit.status = 'sent'`.

```ocaml check
let queue_published_mail_in_tx
    ~(tx : Camavel_db.Tx.t)
    ~(payload : Starter_app.Mail.Post_published_mail.payload) :
    Camavel.Mail.Job_id.t =
  Camavel.Mail.queue tx Starter_app.Mail.Post_published_mail.mailable payload

let register_and_assert_welcome
    ~(registry : Camavel_db.Jobs.Registry.t)
    ~(config : Camavel.Config.t)
    ~(fake : Camavel.Mail.Fake.handle) =
  let mail = Camavel.Mail.Fake.service fake in
  Starter_app.Mail.Mail_registry.register_all registry ~config ~mail;
  Camavel_test.Mail_assertions.assert_nothing_sent fake
```

## Observable checkpoint

1. Run the mail outbox, rollback, CRLF guard, and `/_dev/mail` production-404 feature suite:

```bash
dune runtest starter/test/feature
```

2. Start `camavel dev`, submit `/forgot-password` for a registered account, open `http://127.0.0.1:8000/_dev/mail`, and verify the captured message renders both the sandboxed HTML preview and the extracted `APP_URL`-anchored reset link.
3. Confirm in `test_mail_outbox_and_inspector.ml` that rolling back a transaction that called `Camavel.Mail.queue tx` leaves `0` rows in `jobs` and `0` rows in `mail_outbox_audit`.

## Next chapter and related core concept

Continue to [Chapter 7: Testing and verification](/v0.2/tutorial/07-testing-and-verification), and review [Typed mail and local capture](/v0.2/guide/mail-and-capture) and [Direct-style Eio, Env.t, and Tx.t](/v0.2/concepts/eio-env-and-tx).
