---
title: Typed mail and local capture
description: "Pre-1.0 alpha preview of typed Camavel.Mail.Mailable records, Camavel_html HTML plus plain-text templates, storage/mail-capture, /_dev/mail inspector, and transactional queuing."
---

# Typed mail and local capture

::: info Alpha workspace preview
This guide previews upcoming pre-1.0 alpha interfaces for typed mailables and local mail capture and will be expanded with runnable starter walkthroughs as those modules land on `main`. For the application scaffold, migrations `0001` through `0004`, and `camavel` CLI shipping on `main` today, start with [Getting started](/guide/getting-started) and [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
:::

## Foundations already on `main`

Camavel already ships the mail capability record, HTML renderer, and atomic job table needed for safe email delivery:

- `Camavel.Mail` defines the pluggable mail delivery record on `Camavel.Env.t`, paired with `MAIL_CAPTURE_DIR` in `Camavel.Config` (default `storage/mail-capture`).
- `Camavel_html` renders escaped HTML5 email bodies with typed `absolute_href_route` links and zero database or `Env.t` imports.
- `Camavel_db.Jobs.enqueue tx` records durable background jobs inside an active `Camavel_db.Tx.t` transaction so rolled-back writes do not trigger outbound mail.

## Upcoming alpha interfaces

The typed mail module extends these pieces with:

- **`Camavel.Mail.Mailable`:** Typed `'a Mailable.t` definitions combining a `Camavel_html` HTML body, a required plain-text body, and strict CRLF header-injection rejection on subjects and recipients.
- **`Camavel.Mail.Capture_driver` and `/_dev/mail`:** Writes captured deliveries to `storage/mail-capture/*.json` and `*.eml` in development and exposes a dev-only `/_dev/mail` inbox viewer that returns `404` when `APP_ENV=production`.
- **Transactional queuing and test assertions (migration `0007`):** `Camavel.Mail.queue tx mailable payload` enqueues mail delivery atomically inside `Camavel_db.Tx.t`, accompanied by `Camavel_test.Mail_assertions` and starter `Welcome_mail`, `Password_reset_mail`, and `Post_published_mail` templates.

```ocaml
(* Preview transactional mail enqueue *)
let publish_and_notify tx post_id recipient =
  let* () = Models.Publishing.mark_published_tx tx post_id in
  let _job_id = Camavel.Mail.queue tx Post_published_mail.spec { post_id; recipient } in
  Ok ()
```

Track progress on [Roadmap and status](/reference/roadmap) and [Chapter 6: Typed mail and dev capture](/tutorial/06-typed-mail-and-capture).
