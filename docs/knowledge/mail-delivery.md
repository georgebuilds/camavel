---
type: "architecture"
title: "Production mail delivery"
description: "Why production processes require a mail transport and why reset mail is queued."
tags: ["camavel", "mail", "smtp", "queue"]
---

# Production mail delivery

`Camavel.Env.make` and `Camavel.Env.with_live` raise `Mail_transport_required` in production when the application does not supply a transport. The local capture driver returns a success receipt, so a silent fallback would record undelivered mail as sent. `CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION=true` is the explicit staging exception.

Generated applications build the transport in `app/mail/mail_transport.ml`. `bin/main.ml` passes it to the web server, `Worker_cli`, and `Schedule_cli` as a `Camavel.Env.mail_factory`, so that the three processes cannot use different transports. Core packages do not depend on a driver. `Camavel_driver_tls.tls_upgrader` supplies verified TLS to the SMTP and Redis drivers, which do not depend on the TLS package.

Password reset messages are queued in the transaction that stores the reset token (`Camavel.Auth.request_password_reset ~on_issued`). The response does not wait for the relay, and a message cannot exist without its token. Production needs a worker on the `mail` queue, which `compose.prod.yaml` runs. In development, `Dev_worker` runs queued jobs in the web process.

The setup steps are in `docs/guide/mail-and-capture.md`, under "Send mail in production".
