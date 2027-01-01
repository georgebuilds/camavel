---
title: Typed mail and local capture
description: "Authoring dual-body Camavel.Mail.Mailable values, CRLF header-injection guards, atomic storage/mail-capture capture, dev-only /_dev/mail inspector, transactional Mail.queue outbox (0007), starter mailables, and Mail_assertions."
---

# Typed mail and local capture

Camavel provides an end-to-end typed application mail subsystem built on zero-PPX `Camavel_html`, dual-mode `Camavel_shared.Contract.t` payload codecs, and cancellation-safe `Camavel_db.Tx.t` transactions, requiring zero external SMTP relays or cloud SDKs during development and testing.

## Authoring typed dual-body `Mailable.t`

Each `'a Camavel.Mail.Mailable.t` bundles everything required to validate, render, and enqueue a notification safely:

- `contract : 'a Camavel_shared.Contract.t`: typed JSON payload codec for transactional job serialization.
- `envelope : 'a -> (Camavel.Mail.Envelope.t, Camavel.Mail.error) result`: constructs validated recipients, subject, and custom headers.
- `render_html : Camavel.Mail.Render_context.t -> 'a -> Camavel_html.node`: zero-PPX HTML5 template renderer.
- `render_text : Camavel.Mail.Render_context.t -> 'a -> string`: mandatory non-empty plain-text companion so every email is emitted as `multipart/alternative`.
- `idempotency_key : ('a -> string) option`: optional deduplication key stored on `mail_outbox_audit`.
- `sensitive : bool`: optional flag (default `false`) for mailables carrying one-time bearer tokens (such as `Password_reset_mail`), requiring `~app_key` when queued so `jobs.payload` is AEAD-encrypted at rest.

Scaffold a new mailable in `app/mail/` with `camavel make:mail InvoiceReady`.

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

Because mailable payloads must declare a `Camavel_shared.Contract.t`, raw `Camavel.Secret.t` values are excluded at compile time and cannot be serialized into `jobs` or email bodies:

```ocaml check compile-fail
(* expect-error: Type string is not compatible with type Camavel.Secret.t *)
let (_ : Camavel.Secret.t Camavel_shared.Contract.t) =
  Camavel_shared.Contract.string
```

## Defense-in-depth CRLF header guards

Email header injection is blocked at both construction time and transport dispatch:

- `Camavel.Mail.Address.make`: validates RFC 5322 email bounds (`3..254` bytes, single `@`, valid local and domain labels) and optional display names (`<= 255` bytes), rejecting `\r`, `\n`, `\x00`, and C0/DEL control bytes.
- `Camavel.Mail.Header.validate_subject` and `Header.validate_custom`: reject `\r`, `\n`, `\x00`, C0/DEL control bytes, header lines longer than `998` bytes, and reserved envelope or MIME header names (`from`, `to`, `cc`, `bcc`, `reply-to`, `subject`, `date`, `message-id`, `mime-version`, `content-type`, `content-transfer-encoding`, `return-path`, `sender`, `x-camavel-capture-id`). `Capture_driver` RFC 2047-encodes non-ASCII header values and folds emitted `.eml` lines to RFC 5322 limits.
- `Camavel.Mail.validate_message`: re-validates recipients, non-empty `text_body`, non-empty `Some html_body`, subjects, and headers across `Mailable.to_message`, `Mail.queue`, `Capture_driver`, and `Mail.Fake`.
- `Camavel.Config.load` also validates `MAIL_FROM_ADDRESS` and `MAIL_FROM_NAME` at boot so malformed mail defaults fail startup immediately.

## Local capture and dev-only `/_dev/mail`

In development, `Camavel.Env` wires `Camavel.Mail.Capture_driver.make` (aliased as `Camavel.Mail.capture_local`) to write paired RFC 5322 + quoted-printable `multipart/alternative` `.eml` files and `schemaVersion: 1` `.json` metadata files into `MAIL_CAPTURE_DIR` (default `storage/mail-capture/`). Files are staged in `.tmp/` with `0o700`/`0o600` permissions and renamed atomically, retaining up to `200` newest entries and extracting every `http(s)://` action link.

`Camavel.Mail.Dev_inspector` mounts a local inbox at `/_dev/mail` in `development` and `test` (restricted to direct loopback clients unless `~allow_remote_dev:true` is passed, and served with a dedicated strict `Content-Security-Policy`):

- `GET /_dev/mail`: HTML inbox or `Accept: application/json` listing with extracted action links.
- `GET /_dev/mail/:id`: strict ID validation (`^[0-9]{8}T[0-9]{9}Z-[0-9a-f]{32}$`), recipient visibility (`To`, `Cc`, `Bcc`, `Reply-To`), sandboxed `<iframe sandbox="" srcdoc="...">` HTML preview with an embedded restrictive meta CSP, plain-text tab (`?tab=text`), raw headers and `.eml` tab (`?tab=headers`), or `.eml` download (`?format=eml`).
- `DELETE /_dev/mail` (and `POST /_dev/mail/clear` with `_method=DELETE`): CSRF-verified and origin-checked inbox clear (failing closed when `Origin` and `Referer` are absent).
- **Tunnels and proxies are refused:** A request that carries `Forwarded`, `X-Forwarded-For`, `X-Forwarded-Host`, `X-Forwarded-Proto`, or `X-Real-IP` receives `403`, even when the proxy runs on your machine. To read captured mail through a tunnel or a dev container proxy, pass `~allow_remote_dev:true` to `router_entries` in `app/routes/web.ml`. Anyone who can reach the tunnel can then read captured mail, including password reset links.
- **Double-gated production `404`:** When `APP_ENV=production`, both `Dev_inspector.router_entries` and `Dev_inspector.handler` short-circuit with HTTP `404 Not Found` and `Cache-Control: no-store` without touching disk.

## Transactional outbox (`Mail.queue` and `0007`)

Synchronous mail transport I/O must not execute while holding an open database transaction:

- Inside `Camavel_db.Tx.transaction`, call `Camavel.Mail.queue tx mailable payload` (or `queue_later ~available_at` / `queue_checked`, passing `~app_key` for `sensitive` mailables). It eagerly validates the envelope and rendered bodies and atomically inserts correlated rows into `jobs` (`queue = "mail"`) and `mail_outbox_audit` (migration `0007_create_mail_outbox_audit.{sql,sqlite.sql}`). When a transaction rolls back or cancels, zero mail jobs or audit rows survive.
- Outside transactions, call `Camavel.Mail.send_now ~config env.mail mailable payload`. `send_now` checks `Camavel_db.Tx.is_active_in_fiber ()` and returns ``Error `Mail_io_inside_transaction`` immediately if called inside an active transaction.
- Queue workers execute `Camavel.Mail.Outbox.job_spec ~config ~mail mailable` outside `Tx.t`, deduplicating repeated `idempotency_key` runs and transitioning `mail_outbox_audit.status` from `'queued'` to `'sent'` or `'failed'`.
- Outbox claims carry a timestamp. Workers postpone a job with a live claim until the claim expires without consuming a retry attempt. A claim at or past `?claim_stale_after_s` (900 seconds by default) is treated as crashed and reclaimed by another worker, so delivery is at-least-once across a crash after the provider accepts a message and before `mark_sent`; that narrow window can deliver a duplicate. Pass `~claim_stale_after_s` to `job_spec` or `register` to tune the timeout, and use idempotency keys to deduplicate ordinary retries.
- `Starter_app.Jobs.Job_registry.build` registers both `Starter_app.Jobs.Notify_post_published.spec` (`queue = "default"`) and all starter mailables (`queue = "mail"`), so `camavel queue:work --queues default,mail` processes application jobs and transactional emails in one worker process.

## Starter mailables and host-header safety

The starter application registers three mailables in `Starter_app.Mail.Mail_registry.register_all` sharing a 600px table layout (`Starter_app.Mail.Mail_layout.render_card`):

1. `Starter_app.Mail.Welcome_mail`: sent on registration with user ID and workspace link.
2. `Starter_app.Mail.Password_reset_mail`: constructs one-time reset URLs exclusively via `Password_reset_mail.reset_url ~app_url:ctx.app_url` (backed by `Mail_layout.join_base_url`), ignoring untrusted request `Host` and `X-Forwarded-Host` headers to prevent host-header poisoning.
3. `Starter_app.Mail.Post_published_mail`: queued atomically when `Publishing_service.publish_post` transitions a draft to published.

## In-memory testing with `Mail_assertions`

`Camavel_test.Mail_assertions` inspects `Camavel.Mail.Fake.handle` deliveries directly in memory (`assert_nothing_sent`, `assert_sent_count`, `assert_sent_to`, `assert_not_sent_to`, `assert_mailable_sent`, `assert_both_bodies_present`, `extract_action_links`, and `find_link_matching`).

```ocaml check
let enqueue_and_assert_reset_mail
    ~(app_key : Camavel.Secret.t)
    ~(tx : Camavel_db.Tx.t)
    ~(fake : Camavel.Mail.Fake.handle)
    ~(payload : Starter_app.Mail.Password_reset_mail.payload) =
  let _in_tx : bool = Camavel_db.Tx.is_active_in_fiber () in
  let job_id : Camavel.Mail.Job_id.t =
    Camavel.Mail.queue ~app_key tx Starter_app.Mail.Password_reset_mail.mailable
      payload
  in
  let _reset_link =
    Starter_app.Mail.Password_reset_mail.reset_url
      ~app_url:"https://app.example.com"
      ~reset_token_plain:payload.reset_token_plain
  in
  let sent =
    Camavel_test.Mail_assertions.assert_mailable_sent
      Starter_app.Mail.Password_reset_mail.mailable
      ~to_email:payload.recipient_email fake
  in
  List.iter Camavel_test.Mail_assertions.assert_both_bodies_present sent;
  (job_id, sent)
```

## Send mail in production

With `APP_ENV=production`, the web server, the queue worker, and the scheduler refuse to start until the application installs a mail transport. Without one, mail would be written to disk and recorded as sent. `MAIL_DRIVER=smtp` does not install a driver by itself. The worker and the scheduler exit with status `3` and the error code `mail_transport_required`.

To send through an SMTP relay with verified TLS:

1. Install the SMTP and TLS drivers:

   ```bash
   opam install camavel_driver_smtp camavel_driver_tls
   ```

2. Add `camavel_driver_smtp` and `camavel_driver_tls` to the `libraries` in `app/dune`, and to the `depends` of your package in `dune-project`:

   ```dune
   (camavel_driver_smtp (and (>= 0.4.0) (< 0.5.0)))
   (camavel_driver_tls (and (>= 0.4.0) (< 0.5.0)))
   ```

3. Replace `app/mail/mail_transport.ml`. The web server, the worker, and the scheduler all use this function:

```ocaml
let make ~net ~clock (config : Camavel.Config.t) : Camavel.Mail.t option =
  let module Smtp = Camavel_driver_smtp.Smtp_driver in
  if
    not
      (Camavel.Config.App_env.equal config.app_env
         Camavel.Config.App_env.Production)
  then None
  else
    let smtp_config =
      match Smtp.Config.decode (Camavel.Config.Source.of_process ()) with
      | Ok smtp_config -> smtp_config
      | Error error -> failwith (Camavel.Config.Boot_error.to_human_string error)
    in
    let tls_upgrader =
      match Camavel_driver_tls.tls_upgrader () with
      | Ok tls_upgrader -> tls_upgrader
      | Error error ->
          failwith (Camavel_driver_tls.Client_tls.error_to_string error)
    in
    Some
      (Smtp.to_mail
         (Smtp.make ~config:smtp_config ~net ~clock ~tls_upgrader ()))
```

4. Run `dune build @install --auto-promote`, then `dune build`. The first command updates `<app>.opam` from `dune-project` and exits with status `1` when it changes the file. Commit that file, because the production Dockerfile installs the drivers from it.
5. Set `SMTP_HOST`, `SMTP_USERNAME`, `SMTP_PASSWORD`, and `MAIL_FROM_ADDRESS` in the production environment. The other settings are in the [configuration reference](/v0.4/reference/configuration). `SMTP_TLS_MODE` defaults to `starttls` on port 587; use `implicit_tls` for port 465.
6. Run a queue worker that processes the `mail` queue.

The connection is refused when the relay's certificate is not trusted by the operating system or does not cover `SMTP_HOST`. For a relay with a private certificate authority, set `SSL_CERT_FILE` to its CA bundle.

**Queued mail needs a running worker.** Password reset messages are written to the outbox in the same transaction as the reset token, so the request does not wait for the relay. Without a worker on the `mail` queue, reset messages stay in the `jobs` table and users do not receive them. The generated `compose.prod.yaml` starts one with `queue:work --queue default,mail`. If you deploy without Compose, run that command under your process manager. In development, the web process delivers queued jobs itself. The exception is a Melange application generated before `0.3.2`: run `camavel queue:work --queue default,mail` next to `camavel dev`.

**Staging without a relay.** Set `CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION=true` to start without a transport. Messages are then written to `MAIL_CAPTURE_DIR` and are not delivered. They can contain password reset links, so do not use this setting where real users sign in.

### Applications generated before `0.3.2`

These applications do not have `app/mail/mail_transport.ml`, and their `bin/main.ml` does not use one. Create the file with the code from step 3, and then change `bin/main.ml` in four places. Replace `My_app_app` with the name of your application library.

1. Add this line before `run_server`:

   ```ocaml
   let make_mail = My_app_app.Mail.Mail_transport.make
   ```

2. In `run_server`, build the transport before `Camavel.Env.with_live`, and pass it as `?mail`:

   ```ocaml
   let mail = Camavel.Env.build_mail ~make_mail ~net:stdenv#net ~clock cfg in
   Camavel.Env.with_live ~sw ~stdenv ~config:cfg ~shutdown ?mail (fun env ->
   ```

3. Add `~make_mail` before the final `()` in the calls to `Camavel.Worker_cli.run_from_argv`, `Camavel.Schedule_cli.run_tick_from_argv`, and `Camavel.Schedule_cli.run_work_from_argv`.
4. Replace `else run_server ()` at the end of the file, so that a missing transport is reported in one line:

   ```ocaml
   else
     try run_server ()
     with Camavel.Env.Mail_transport_required message ->
       prerr_endline message;
       exit 3
   ```

Their `compose.prod.yaml` also does not pass the SMTP settings to the containers. Add these lines to the shared `environment` block, or the containers do not see the values from your `.env` file:

```yaml
SMTP_HOST: ${SMTP_HOST:-}
SMTP_PORT: ${SMTP_PORT:-}
SMTP_TLS_MODE: ${SMTP_TLS_MODE:-}
SMTP_EHLO_DOMAIN: ${SMTP_EHLO_DOMAIN:-}
SMTP_USERNAME: ${SMTP_USERNAME:-}
SMTP_PASSWORD: ${SMTP_PASSWORD:-}
MAIL_HTTP_PROVIDER: ${MAIL_HTTP_PROVIDER:-}
MAIL_HTTP_API_TOKEN: ${MAIL_HTTP_API_TOKEN:-}
```

## Optional SMTP and HTTPS production mail drivers (`camavel_driver_smtp`)

Production deployments replace `Camavel.Mail.Capture_driver` by opting into the isolated `camavel_driver_smtp` package under `drivers/smtp/` (built via `dune-workspace.drivers`). Every external transport wraps its `send` closure through `Camavel.Mail.Driver.make`, which runs `Camavel.Mail.validate_message` before any network I/O begins:

```ocaml check
let wrap_custom_mail_transport
    ~(send :
       Camavel.Mail.message ->
       (Camavel.Mail.receipt, Camavel.Mail.error) result) : Camavel.Mail.t =
  Camavel.Mail.Driver.make ~driver_name:"custom_relay" ~send
```

`Camavel_driver_smtp` provides two production transports behind `Camavel.Mail.Driver.S`:

- **RFC 5321/5322 SMTP client (`Camavel_driver_smtp.Smtp_driver`):** Supports `Starttls_required` (port `587` default: `220 -> EHLO -> STARTTLS -> TLS upgrade -> fresh EHLO -> AUTH PLAIN -> MAIL FROM -> RCPT TO -> DATA -> QUIT`), `Implicit_tls` (port `465`), and `Cleartext_local_only` (loopback-only relay mode that refuses cleartext `AUTH PLAIN` to non-loopback hosts unless `allow_insecure_cleartext_auth = true` is explicitly configured). Immediately after reading `220` on `STARTTLS`, `Smtp_driver` checks that the pre-TLS `Eio.Buf_read` buffer has zero unread bytes (blocking CVE-2011-0411 command injection) and creates a fresh post-TLS buffer before re-issuing `EHLO`.
- **RFC 5322 / RFC 2046 MIME builder (`Camavel_driver_smtp.Mime_builder`):** Emits canonical `\r\n` `multipart/alternative` messages (`text/plain` then `text/html`) with `<= 76`-octet lines via quoted-printable and RFC 2047 UTF-8 encoded-words, strips `Bcc` from all MIME headers while keeping `Bcc` addresses in `RCPT TO`, and dot-stuffs leading-dot lines per RFC 5321 Section 4.5.2.
- **HTTPS JSON transactional mail (`Camavel_driver_smtp.Http_mail_driver`):** Delivers typed messages to Resend (`POST /emails` with `Authorization: Bearer` and `Idempotency-Key`) and Postmark (`POST /email` with `X-Postmark-Server-Token` and `MessageStream`), mapping HTTP `422` errors to `Error (`Invalid_recipient _)` and `401`/`429`/`5xx` failures to `Error (`Transport_failed _)` with API tokens redacted.

Build and test both optional production drivers together from the repository root after running `dune build @install`:

```sh
OCAMLPATH="$PWD/_build/install/default/lib" \
  dune build --profile ci --workspace dune-workspace.drivers --root drivers \
  @all @install @runtest @check @fmt
```

Continue with [Chapter 6: Typed mail and dev capture](/v0.4/tutorial/06-typed-mail-and-capture) and [Chapter 7: Testing and verification](/v0.4/tutorial/07-testing-and-verification).
