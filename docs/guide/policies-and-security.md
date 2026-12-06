---
title: Policies and security
description: "Pre-1.0 alpha preview of Camavel.Gate authorization, pure resource policies, Trusted_proxy CIDR extraction, and hardened browser security middleware."
---

# Policies and security

::: info Alpha workspace preview
This guide previews upcoming pre-1.0 alpha interfaces for authorization policies and browser security middleware and will be expanded with runnable starter walkthroughs as those modules land on `main`. For the application scaffold, migrations `0001` through `0004`, and `camavel` CLI shipping on `main` today, start with [Getting started](/guide/getting-started) and [Chapter 1: Setup and migrations](/tutorial/01-setup-and-migrations).
:::

## Foundations already on `main`

Camavel already enforces several security boundaries at compile time and request time:

- Access-indexed GADT routes (`Route.Auth.Public`, `Auth.Authenticated`, `Auth.Verified`) prevent binding protected handlers as public routes.
- `Camavel_http.Csrf` validates `_csrf` form fields, `X-CSRF-Token` / `X-XSRF-TOKEN` headers via constant-time `Eqaf.equal`, and `Origin` checks, returning HTTP `419` on mismatch.
- `Camavel.Secret.t` and `Camavel_db.Database_url.t` redact credentials in formatters and block serialization into wire contracts.
- `starter/app/policies/post_policy.ml` demonstrates pure policy predicates testable offline without Eio or a database.

## Upcoming alpha interfaces

The policies and browser security module adds:

- **`Camavel.Gate`:** Structured `allow`, `deny`, and `authorize` helpers that map policy denials consistently into HTTP `403 Forbidden` responses (and `401` / login redirects for unauthenticated requests).
- **Starter `Post_policy` and `Attachment_policy`:** Pure OCaml authorization rules checked both in controllers and inside domain actions.
- **`Camavel_http.Trusted_proxy`:** CIDR-validated `X-Forwarded-For` and `X-Forwarded-Proto` extraction that ignores spoofed proxy headers unless the peer IP matches configured trusted CIDRs.
- **Browser security headers middleware:** Default `Content-Security-Policy`, `X-Content-Type-Options: nosniff`, `Referrer-Policy`, `X-Frame-Options`, `Sec-Fetch-Site` enforcement, and a response/log secret-leak scrubber.

```ocaml
(* Preview pure authorization gate *)
let authorize_edit principal post =
  if Post_policy.can_edit principal post then Camavel.Gate.allow
  else Camavel.Gate.deny "You do not have permission to edit this post."
```

Track progress on [Roadmap and status](/reference/roadmap) and [Chapter 4: Policies and browser security](/tutorial/04-policies-and-security).
