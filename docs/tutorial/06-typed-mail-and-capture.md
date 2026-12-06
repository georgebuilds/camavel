---
title: "Chapter 6: Typed mail and dev capture"
description: "Pre-1.0 alpha preview of Chapter 6 covering migration 0007, typed Camavel.Mail.Mailable records, storage/mail-capture, dev-only /_dev/mail, and transactional queuing."
---

# Chapter 6: Typed mail and dev capture

::: info Alpha workspace preview
This guide previews upcoming pre-1.0 alpha interfaces for typed mailables and development mail capture and will be expanded with runnable starter walkthroughs as those modules land on `main`. For the application scaffold, migrations `0001` through `0004`, and `camavel` CLI shipping on `main` today, start with [Getting started](/guide/getting-started) and [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
:::

## What this chapter will cover

Chapter 6 adds zero-SMTP local email development and transactional mail delivery:

1. **Typed `'a Camavel.Mail.Mailable.t` definitions:** Combine a zero-PPX `Camavel_html` HTML template, a mandatory plain-text body, and strict CRLF header-injection validation on subjects and addresses.
2. **Starter mailables:** Implements `Welcome_mail`, `Password_reset_mail`, and `Post_published_mail` with typed `Camavel_html.absolute_href_route` links.
3. **Local capture and `/_dev/mail` inspector:** Captures deliveries into `storage/mail-capture/*.json` and `*.eml` and exposes a dev-only browser preview at `/_dev/mail` that returns `404` when `APP_ENV=production`.
4. **Transactional queuing (migration `0007`):** Enqueues mail deliveries inside `Camavel_db.Tx.t` via `Camavel.Mail.queue` so rolled-back transactions do not dispatch messages, verified with `Camavel_test.Mail_assertions`.

```ocaml
(* Preview: defining a typed Mailable with HTML and plain-text renderers *)
let post_published_mail =
  Camavel.Mail.Mailable.make
    ~name:"post_published"
    ~subject:(fun payload -> "Published: " ^ payload.title)
    ~html:(fun payload -> Views.Mail_html.render_post_published payload)
    ~text:(fun payload -> Printf.sprintf "Published: %s\n%s\n" payload.title payload.url)
```

See also [Typed mail and local capture](/guide/mail-and-capture) and [Chapter 7: Testing and verification](/tutorial/07-testing-and-verification).
