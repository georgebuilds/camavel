---
type: "architecture"
title: "Camavel Facture Billing Add-on"
description: "Package boundary, dual-owner schema, PCI-DSS SAQ A posture, subscription lifecycle, Billing Portal redirects, 6-state starter UI, and webhook execution for camavel_facture."
tags: ["camavel", "camavel_facture", "billing", "stripe", "webhooks", "portal"]
---

# Camavel Facture Billing Add-on

`camavel_facture` (`Camavel_facture`, under `packages/camavel_facture/`) is an optional first-party MIT billing add-on pinned to `camavel {= version}`. It stays outside the dependency closures of `camavel`, `camavel_test`, and `camavel_cli` and does not add any external opam dependencies.

Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel Holdings Inc.

## Locked Phase 1 invariants

- **Dual billable owners**: `Billable.owner` supports both `User` and `Organization` accounts from Phase 1 via `(owner_kind, owner_id)` and nullable `user_id REFERENCES users(id) ON DELETE SET NULL` in `billing_customers` for GDPR erasure.
- **PCI-DSS v4.0.1 SAQ A boundary**: Payment collection and billing self-service use hosted Stripe Checkout (Phase 1) and hosted Stripe Billing Portal session redirects (Phase 2). Neither the OCaml API nor the database schema accepts raw card numbers (PAN) or CVC values; embedded Payment Element stays deferred to a later phase.
- **Stripe client and idempotency**: `Camavel_facture.Stripe` uses an injected `Camavel_http.Client.t`, pins `Stripe-Version` to `2026-09-30.endive`, wraps credentials in `Camavel.Secret.t`, scrubs secrets before truncation, enforces `sk_test_` versus `sk_live_` livemode parity and `https://` in `Production`, and persists `billing_checkout_sessions` reservations with bounded salted `Idempotency-Key` values inside `Camavel_db.Tx.t` before outbound HTTP calls.
- **PII-minimized webhooks and execution**: `Stripe.Webhook` verifies signatures with `Camavel_http.Webhook_sig`, records only non-PII metadata in `billing_webhook_events` (without archiving raw JSON payloads), and defaults to transactional `Camavel_db.Jobs` queueing on the `"billing"` queue with an opt-in `Inline_in_request` mode for local development and tests.
- **Compile-time route gating**: `Middleware.billing_scope` accepts only `Middleware.requires`-wrapped entries so a bare `Camavel_http.Router.entry` fails at compile time.

## Phase 2 subscription lifecycle, Billing Portal, and starter surface

- **Multi-item subscriptions and lifecycle mutations**: `Stripe.Subscriptions` implements `sync`, `mutate_items`, `swap`, `swap_and_invoice`, `add_price`, `remove_item`, `update_quantity`, `increment_quantity`, `decrement_quantity`, `cancel`, `cancel_at`, `cancel_now`, `resume`, and `end_trial_now`, plus `Customers.set_generic_trial` for cardless generic trials. Every mutating `POST` sends a bounded salted SHA-256 `Idempotency-Key`, uses Basil+ (`2026-09-30.endive`) item-level period fields (`items.data[*].current_period_start` and `current_period_end`), `billing_cycle_anchor[type]=now`, and `expand[]=default_payment_method` / `expand[]=latest_invoice`, and checks customer ownership and `anonymized_at IS NULL` before touching Stripe.
- **Zero-N+1 batched loading and concurrency guards**: `Store.list_subscriptions_for_customer` batches subscription item reads in a single SQL `INNER JOIN` (at most two queries per customer regardless of subscription count). Subscription upserts enforce a terminal-state monotonic guard (`WHERE stripe_status NOT IN ('canceled', 'incomplete_expired')`) so stale out-of-order syncs cannot resurrect canceled subscriptions, and lifecycle mutations serialize through customer row locks (`FOR UPDATE` on PostgreSQL, `BEGIN IMMEDIATE` on SQLite).
- **Hosted Billing Portal redirects**: `Stripe.Portal` creates hosted `POST /v1/billing_portal/sessions` redirects with optional `configuration` overrides, cross-tenant deep-link IDOR checks, `Router.Web.sanitize_intended_target` plus `allowed_return_origins` open-redirect hygiene, `Production` `https://` validation, `Cache-Control: no-store, private`, and Inertia (`409 X-Inertia-Location`), HTMX (`200 HX-Redirect`), and standard browser (`303 Location`) response negotiation.
- **6-state `/settings/billing` starter surface**: The optional starter integration (`starter/shared/billing_contract.ml`, `starter/app/http/controllers/billing.ml`, `starter/app/views/billing_html.ml`, `starter/resources/js/pages/Settings/Billing.vue`, `starter-react/resources/js/pages/Settings/Billing.tsx`, and `starter-melange/frontend/pages/Settings/Billing.mlx`) renders the six billing states (`active`, `trialing`, `confirming`, `past_due`, `grace`, `empty`) with a CSRF-exempt `POST /webhooks/stripe` endpoint, graceful fallback when `~billing` is not configured, and automatic stripping by `camavel new --minimal`. Starter billing tables remain opt-in via `Camavel_facture.Store.Migration` so default starter migration counts stay unchanged for non-billing apps.
