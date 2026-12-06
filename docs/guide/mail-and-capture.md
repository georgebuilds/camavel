---
title: Typed mail and local capture
description: "Typed Camavel.Mail.Mailable definitions, CRLF header-injection protection, atomic storage/mail-capture capture, dev-only /_dev/mail inspector, and transactional outbox queuing."
---

# Typed mail and local capture

Camavel provides a complete application mail subsystem built on zero-PPX `Camavel_html`, dual-mode `Camavel_shared.Contract.t` payload codecs, and cancellation-safe `Camavel_db.Tx.t` transactions, without requiring external SMTP relays or cloud SDKs during local development.

## Typed mailables and header protection

Every outgoing email address, subject line, and custom header is validated against `\r`, `\n`, `\x00`, and ASCII C0/DEL control characters at construction (`Camavel.Mail.Address.make`, `Camavel.Mail.Header.validate_subject`, `Camavel.Mail.Header.validate_custom`, `Camavel.Mail.Envelope.make`) and again at driver dispatch (`Camavel.Mail.validate_message`). Reserved envelope and MIME headers (`From`, `To`, `Cc`, `Bcc`, `Reply-To`, `Subject`, `Date`, `Message-ID`, `MIME-Version`, `Content-Type`, `Content-Transfer-Encoding`, `Return-Path`, `Sender`) cannot be shadowed through custom headers.

Each `'a Camavel.Mail.Mailable.t` combines:

- A `Camavel_shared.Contract.t` payload codec (which excludes `Camavel.Secret.t` at compile time).
- An `envelope` builder returning `(Camavel.Mail.Envelope.t, Camavel.Mail.error) result`.
- A zero-PPX `render_html : Camavel.Mail.Render_context.t -> 'a -> Camavel_html.node` template renderer.
- A required non-empty `render_text : Camavel.Mail.Render_context.t -> 'a -> string` plain-text companion.
- An optional `idempotency_key` function for safe outbox deduplication.

```ocaml check
type invoice_payload = {
  recipient_email : string;
  invoice_number : string;
}

let invoice_contract : invoice_payload Camavel_shared.Contract.t =
  let open Camavel_shared.Contract in
  object_ ~name:"InvoiceMailPayload"
    (Obj.make (fun recipient_email invoice_number ->
         { recipient_email; invoice_number })
    |> Obj.field "recipient_email" string (fun p -> p.recipient_email)
    |> Obj.field "invoice_number" string (fun p -> p.invoice_number))

let invoice_mailable : invoice_payload Camavel.Mail.Mailable.t =
  Camavel.Mail.Mailable.make ~name:"billing.invoice_ready"
    ~contract:invoice_contract
    ~idempotency_key:(fun p -> "invoice:" ^ p.invoice_number)
    ~envelope:(fun p ->
      match Camavel.Mail.Address.make p.recipient_email with
      | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
      | Ok to_addr ->
          Camavel.Mail.Envelope.make ~to_:[ to_addr ]
            ~subject:("Invoice " ^ p.invoice_number ^ " is ready")
            ())
    ~render_html:(fun ctx payload ->
      Camavel_html.(
        html
          [ lang "en" ]
          [
            body []
              [
                h1 [] [ text ("Invoice " ^ payload.invoice_number) ];
                p [] [ text ("Prepared by " ^ ctx.app_name) ];
              ];
          ]))
    ~render_text:(fun ctx p ->
      Printf.sprintf "Invoice %s is ready in %s.\n" p.invoice_number
        ctx.app_name)
    ()
```

Scaffold a new typed mailable in `app/mail/` using `camavel make:mail InvoiceReady`.

## Local capture driver and `/_dev/mail` inspector

In development, `Camavel.Env` wires `Camavel.Mail.Capture_driver` (aliased as `Camavel.Mail.capture_local`) to write paired RFC 5322 + quoted-printable `multipart/alternative` `.eml` files and `schemaVersion: 1` `.json` metadata files atomically via `storage/mail-capture/.tmp/`.

`Camavel.Mail.Dev_inspector` mounts at `/_dev/mail` in non-production environments:

- `GET /_dev/mail`: HTML inbox or `Accept: application/json` summary listing captured messages and extracted `http(s)://` action links.
- `GET /_dev/mail/:id`: Sandboxed `<iframe sandbox="" srcdoc="...">` HTML preview, plain-text tab (`?tab=text`), headers and raw `.eml` tab (`?tab=headers`), or direct `.eml` download (`?format=eml`).
- `DELETE /_dev/mail` (and `POST /_dev/mail/clear` with `_method=DELETE`): CSRF-verified and origin-checked inbox clear.
- When `APP_ENV=production`, both the router mount and `Dev_inspector.handler` short-circuit with HTTP `404 Not Found` and `Cache-Control: no-store` without touching the filesystem.

## Transactional outbox and post-commit delivery

Network and filesystem mail I/O must not execute inside an open database transaction:

- Inside `Camavel_db.Tx.transaction`, call `Camavel.Mail.queue tx mailable payload` (or `Camavel.Mail.queue_later ~available_at tx mailable payload`). It eagerly validates headers and inserts correlated `jobs` (`queue = "mail"`) and `mail_outbox_audit` (migration `0007`) rows atomically on `tx`. If the transaction rolls back or cancels, zero mail jobs persist.
- Outside transactions, call `Camavel.Mail.send_now ~config env.mail mailable payload`. Calling `send_now` while `Camavel_db.Tx.is_active_in_fiber ()` is `true` returns ``Error `Mail_io_inside_transaction`` immediately.
- Queue workers execute `Camavel.Mail.Outbox.job_spec ~config ~mail mailable` outside any open `Tx.t`, updating `mail_outbox_audit` to `'sent'` and deduplicating repeated `idempotency_key` deliveries.

## Feature-test assertions

Use `Camavel_test.Mail_assertions` over `Camavel.Mail.Fake.handle` in Alcotest suites (`assert_nothing_sent`, `assert_sent_count`, `assert_sent_to`, `assert_not_sent_to`, `assert_mailable_sent`, `assert_both_bodies_present`, and `find_link_matching`) to verify outgoing emails and extract one-time reset links in memory.

See also [Chapter 6: Typed mail and dev capture](/tutorial/06-typed-mail-and-capture) and [Environment variables](/reference/configuration).
