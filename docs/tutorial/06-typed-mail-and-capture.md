---
title: "Chapter 6: Typed mail and dev capture"
description: "Walkthrough of migration 0007, typed Camavel.Mail.Mailable definitions, starter mailables, storage/mail-capture, dev-only /_dev/mail, and transactional queuing."
---

# Chapter 6: Typed mail and dev capture

This chapter covers zero-SMTP local email development, transactional outbox persistence (migration `0007`), and in-memory mail assertions in starter feature tests.

## 1. Starter mailables and shared layout

The starter application ships a reusable zero-PPX HTML layout and three typed mailables under `starter/app/mail/`:

- `Starter_app.Mail.Mail_layout`: Renders a 600px table-based HTML5 card using `Camavel_html`, validating call-to-action URLs through `Camavel_html.unsafe_external_href` and joining configured `Config.app_url` origins without reading untrusted request `Host` headers.
- `Starter_app.Mail.Welcome_mail` (`auth.welcome`): Welcomes newly registered users with a link to `/posts`.
- `Starter_app.Mail.Password_reset_mail` (`auth.password_reset`): Validates one-time reset tokens against `^[A-Za-z0-9_-]{32,128}$` and builds `<app_url>/reset-password?token=...`.
- `Starter_app.Mail.Post_published_mail` (`posts.published`): Enqueued atomically inside `Starter_app.Services.Publishing_service.publish_post` when a verified author publishes a post.
- `Starter_app.Mail.Mail_registry`: Registers all three mailables onto a `Camavel_db.Jobs.Registry.t`.

## 2. Transactional outbox enqueueing (migration `0007`)

Migration `0007_create_mail_outbox_audit.sql` (with its `.sqlite.sql` companion) adds the `mail_outbox_audit` table paired with `jobs`:

```ocaml check
let enqueue_welcome_tx tx (payload : Starter_app.Mail.Welcome_mail.payload) :
    Camavel.Mail.Job_id.t =
  Camavel.Mail.queue tx Starter_app.Mail.Welcome_mail.mailable payload
```

Calling `Camavel.Mail.queue tx` validates envelope addresses and subjects eagerly before inserting into `jobs` (`queue = "mail"`) and `mail_outbox_audit` (`status = 'queued'`). Rolled-back or cancelled transactions do not persist any outbox rows, and repeated enqueues with the same `idempotency_key` return the existing `Camavel.Mail.Job_id.t`.

## 3. Local development capture and `/_dev/mail`

In development and test environments, `Starter_app.Routes.Web.dev_entries` mounts `Camavel.Mail.Dev_inspector` at `/_dev/mail`. Captured messages are written atomically to `MAIL_CAPTURE_DIR` (default `storage/mail-capture`) as paired `.eml` and `.json` files:

- Visit `GET /_dev/mail` to view captured deliveries and extracted clickable links (such as password-reset URLs).
- Visit `GET /_dev/mail/:id` to inspect the HTML body inside `<iframe sandbox="" srcdoc="...">`, switch to `?tab=text` or `?tab=headers`, or download raw RFC 5322 bytes with `?format=eml`.
- Send a CSRF-verified `DELETE /_dev/mail` to clear captured files.
- When `APP_ENV=production`, `/_dev/mail` is not mounted and direct handler calls return HTTP `404 Not Found` with `Cache-Control: no-store`.

## 4. Generating new mailables and testing in memory

Generate a formatted mailable module with:

```sh
camavel make:mail InvoiceReady
```

Verify outgoing deliveries in feature tests with `Camavel_test.Mail_assertions`:

```ocaml check
let verify_password_reset_mail (fake : Camavel.Mail.Fake.handle) : string =
  Camavel_test.Mail_assertions.assert_sent_count 1 fake;
  let msg =
    Camavel_test.Mail_assertions.assert_sent_to
      ~subject_contains:"Reset your password" ~email:"ada@example.com" fake
  in
  Camavel_test.Mail_assertions.assert_both_bodies_present msg;
  Camavel_test.Mail_assertions.find_link_matching
    ~substring:"/reset-password?token=" msg
```

See also [Typed mail and local capture](/guide/mail-and-capture) and [Chapter 7: Testing and verification](/tutorial/07-testing-and-verification).
