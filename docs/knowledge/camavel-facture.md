---
type: "architecture"
title: "Camavel Facture Billing Add-on"
description: "Package boundary, dual-owner schema, PCI-DSS SAQ A posture, and webhook execution for camavel_facture."
tags: ["camavel", "camavel_facture", "billing", "stripe", "webhooks"]
---

# Camavel Facture Billing Add-on

`camavel_facture` (`Camavel_facture`, under `packages/camavel_facture/`) is an optional first-party MIT billing add-on pinned to `camavel {= version}`. It stays outside the dependency closures of `camavel`, `camavel_test`, and `camavel_cli` and adds zero external opam dependencies.

Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel Holdings Inc.

## Locked Phase 1 invariants

- **Dual billable owners**: `Billable.owner` supports both `User` and `Organization` accounts from Phase 1 via `(owner_kind, owner_id)` and nullable `user_id REFERENCES users(id) ON DELETE SET NULL` in `billing_customers` for GDPR erasure.
- **PCI-DSS v4.0.1 SAQ A boundary**: Payment collection in v1 uses hosted Stripe Checkout (shipped in Phase 1) and Stripe Billing Portal session redirects (planned for Phase 2). No API or schema column accepts raw card numbers (PAN) or CVC values.
- **Stripe client and idempotency**: `Camavel_facture.Stripe` uses an injected `Camavel_http.Client.t`, pins `Stripe-Version` to `2026-09-30.endive`, wraps credentials in `Camavel.Secret.t`, enforces `sk_test_` versus `sk_live_` livemode parity, and persists `billing_checkout_sessions` reservations with `Idempotency-Key` inside `Camavel_db.Tx.t` before outbound HTTP calls.
- **PII-minimized webhooks and execution**: `Stripe.Webhook` verifies signatures with `Camavel_http.Webhook_sig`, records only non-PII metadata in `billing_webhook_events` (without archiving raw JSON payloads), and defaults to transactional `Camavel_db.Jobs` queueing on the `"billing"` queue with an opt-in `Inline_in_request` mode for local development and tests.
- **Compile-time route gating**: `Middleware.billing_scope` accepts only `Middleware.requires`-wrapped entries so a bare `Camavel_http.Router.entry` fails at compile time.
