---
title: Stripe billing (camavel_facture)
description: "First-party Stripe billing for Camavel: hosted Checkout reservations, multi-item subscriptions, Billing Portal redirects, invoices, Stripe Tax, Billing Meters, dunning hooks, GDPR privacy, compile-time entitlement scopes, and the camavel-facture operator CLI."
---

<script setup lang="ts">
import { withBase } from 'vitepress'
</script>

# Stripe billing (`camavel_facture`)

`camavel_facture` (**Camavel Facture**, under `packages/camavel_facture/`) is an official optional MIT package providing first-party Stripe billing for Camavel applications: hosted Checkout reservations, multi-item subscriptions, trials, proration swaps, seat quantities, grace-period cancellation and resumption, hosted Stripe Billing Portal self-service, on-demand hosted invoices and receipts, Stripe Tax and customer Tax IDs, Billing Meters usage reporting, transactional dunning hooks and mailables, GDPR billable unlinking, retention pruning, compile-time fail-closed route entitlement scopes, offline test doubles, and the standalone `camavel-facture` operator CLI.

The package is strictly opt-in. It stays outside the dependency closures of `camavel`, `camavel_test`, and `camavel_cli` and adds zero external opam dependencies to the default workspace. Applications that do not charge customers do not compile or link any billing code.

::: info Legal, PCI-DSS, and trademark notices
- **Non-affiliation:** Camavel and Camavel Facture are independent open-source software released under the MIT License and are not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel Holdings Inc.
- **PCI-DSS v4.0.1 SAQ A boundary:** Payment collection and billing self-service in v1 use hosted Stripe Checkout and hosted Stripe Billing Portal redirects only. Raw cardholder data (PAN, CVC/CVV, or magnetic/chip track data) never enters the Camavel server, OCaml API, or database schema. Merchants remain solely responsible for their own PCI-DSS compliance attestation and merchant account obligations.
- **Integration tooling only:** Camavel Facture is an optional Stripe billing add-on provided "AS IS" under the MIT License. It does not claim statutory e-invoicing compliance and does not provide legal, tax, accounting, or financial advice. Stripe remains the system of record for tax calculation, hosted invoices, PDFs, and receipts; merchants remain responsible for tax nexus registration, B2B VAT/GST verification, auto-renewal disclosures, and click-to-cancel obligations in their jurisdictions.
:::

## Installation and TLS boundary

Install the optional add-on alongside the core packages it builds on:

```bash
opam install camavel_facture
```

Add `camavel_facture` to your server library's `(libraries ...)` stanza in `dune`, and add `camavel_facture.testing` to feature test suites that run offline against `Fake_stripe`:

```lisp
(libraries camavel camavel_facture)
```

```lisp
(libraries camavel_test camavel_facture camavel_facture.testing)
```

**Transport and CLI `depopts`:** The `camavel_facture` server library never links TLS packages directly. Instead, your application injects a `Camavel_http.Client.t` at boot (constructed with `Camavel_driver_tls.https_wrapper ()` in production and `Camavel_facture_testing.Fake_stripe.client` in tests). The standalone `camavel-facture` operator executable declares optional `depopts` (`tls`, `tls-eio`, `ca-certs`, `domain-name`, and `ipaddr`) so `camavel-facture customer:reconcile` can call `https://api.stripe.com` directly when those pure-OCaml TLS packages are installed in the switch, while keeping the core runtime closure TLS-free when they are absent.

## Migrations, opt-in query registration, and boot wiring

Camavel Facture owns six additive, dual-dialect tables (`billing_customers`, `billing_subscriptions`, `billing_subscription_items`, `billing_checkout_sessions`, `billing_invoices`, and PII-minimized `billing_webhook_events` without raw webhook JSON storage). Default starter migrations stay untouched for non-billing applications.

1. Apply the embedded dual-dialect migration pair via `Camavel_facture.Store.Migration.{postgres_sql, sqlite_sql, source}`.
2. Call `Camavel_facture.Store.ensure_registered ()` explicitly at startup in applications that have applied the billing migration. Query registration is strictly opt-in (zero queries are registered at module load time; 86 dual-dialect queries register after `ensure_registered ()`) so non-billing apps continue to pass `camavel db:check`.
3. Decode configuration with `Camavel_facture.Config_check.config_of_source`, construct the `Stripe.service` with your injected `Camavel_http.Client.t`, and register the webhook reconciliation job with `Camavel_db.Jobs.Registry`.

```ocaml check
let boot_facture ~source ~pool ~clock ~http_client ~job_registry =
  Camavel_facture.Store.ensure_registered ();
  match Camavel_facture.Config_check.config_of_source ~source () with
  | Error msg -> Error msg
  | Ok config ->
      let service =
        Camavel_facture.Stripe.create ~pool ~clock ~client:http_client ~config
          ()
      in
      Camavel_facture.Stripe.Webhook.register_jobs service job_registry;
      Ok service

let billing_migrations ~directory =
  Camavel_facture.Store.Migration.source ~directory
```

## Production preflight (`Camavel_facture.Config_check`)

`Camavel_facture.Config_check.evaluate` inspects Stripe environment variables from `Camavel.Config.Source.t` without echoing raw secret bytes or prefixes. When `~require_configured:false` (default) and no Stripe variables are present, preflight passes with `configured = false`. When billing is configured or `~require_configured:true` is passed, preflight enforces:

- Both `STRIPE_SECRET_KEY` and `STRIPE_WEBHOOK_SECRET` are present and well-formed.
- Test keys (`sk_test_*`, `rk_test_*`) fail in `Production` unless `CAMAVEL_ALLOW_STRIPE_TEST_KEYS_IN_PRODUCTION=true` is explicitly set for staging (which emits `Warn`).
- Disabling `Stripe-Signature` verification (`STRIPE_DISABLE_WEBHOOK_SIGNATURE_VERIFICATION=true`) fails in `Production`.
- `FACTURE_EXECUTION_MODE=inline` fails in `Production`, requiring durable `Camavel_db.Jobs` queueing (default queue `"billing"`).
- `STRIPE_API_BASE` requires `https://` in `Production` without userinfo or control characters, and `STRIPE_API_VERSION` validates against the pinned `2026-09-30.endive` baseline.

Compose Stripe billing checks directly into `Camavel.Config_check.report` using `append_to_report`:

```ocaml check
let run_combined_preflight ~source ~file_exists ~file_size =
  let core_report =
    Camavel.Config_check.evaluate
      ~target_env:Camavel.Config.App_env.Production ~source ~file_exists
      ~file_size ()
  in
  let facture_report =
    Camavel_facture.Config_check.evaluate
      ~target_env:Camavel_facture.Stripe.Config.Production
      ~require_configured:true ~source ()
  in
  Camavel_facture.Config_check.append_to_report core_report facture_report
```

## Hosted Stripe Checkout and Billing Portal

All payment collection uses hosted Stripe Checkout (`Stripe.Checkout`) and hosted Stripe Billing Portal (`Stripe.Portal`) redirects.

- **Persisted Checkout reservations:** `start_subscription` and `start_payment` insert a `billing_checkout_sessions` row inside `Camavel_db.Tx.t` with a deterministic `Idempotency-Key` before calling `POST /v1/checkout/sessions` (omitting deprecated `payment_method_types` under `2026-09-30.endive`). Double-clicks reuse the open session when `~reuse_open_session:true`, and one-time payments record `expected_amount` and currency for server-side verification on webhook settlement.
- **Redirect-before-webhook reconciliation:** Buyers frequently return from Stripe Checkout before the asynchronous webhook finishes. `Checkout.reconcile_return` reports `Confirmed`, `Pending_webhook`, or `Expired` so the UI renders an honest confirming banner and hides duplicate pay buttons until settlement completes.
- **Replacing an expired reservation:** A reservation can end locally before the session ends at Stripe. Before Facture creates a replacement, it expires the old session at Stripe, so that a customer cannot pay both. The call returns an error when Stripe does not confirm the expiry, or when the old subscription checkout was already paid and its webhook has not arrived.
- **One subscription per owner in the starter:** The starter's checkout route sends an owner who already has a subscription back to `/settings/billing`. Use plan changes for them instead of a second Checkout session.
- **Webhook retries:** A queued webhook job retries failed Stripe calls for about 26 hours, at most one hour apart. When Stripe delivers an event again and the event is not settled, Facture enqueues a new job unless one is still queued or running.
- **Hosted Billing Portal:** `Stripe.Portal.redirect` sanitizes `return_path` via `Camavel_http.Router.Web.sanitize_intended_target`, validates `https://` in `Production`, verifies cross-tenant ownership for deep-link flows (`Payment_method_update`, `Subscription_cancel`, `Subscription_update`), sets `Cache-Control: no-store, private`, and negotiates Inertia (`409 X-Inertia-Location`), HTMX (`200 HX-Redirect`), and standard browser (`303 See Other Location`) redirects. Keep Billing Portal access visible in both active and dunning states so subscribers can update cards or cancel without friction.

```ocaml check
let start_team_checkout service ~owner ~email ~price_id ~app_url =
  let tax_policy =
    Camavel_facture.Stripe.Checkout.tax_policy_automatic ~collect_tax_id:true ()
  in
  Camavel_facture.Stripe.Checkout.start_subscription service ~owner
    ~customer_email:email
    ~items:[ Camavel_facture.Stripe.Checkout.Price { price = price_id; quantity = Some 3 } ]
    ~trial_days:14 ~tax_policy
    ~success_url:(app_url ^ "/settings/billing?checkout=success&session_id={CHECKOUT_SESSION_ID}")
    ~cancel_url:(app_url ^ "/settings/billing?checkout=cancelled")
    ()

let open_cancel_portal service ~owner ~app_url ~subscription_id ~req =
  Camavel_facture.Stripe.Portal.redirect service ~owner ~app_url
    ~return_path:"/settings/billing"
    ~flow:(Camavel_facture.Stripe.Portal.Subscription_cancel subscription_id)
    ~req ()
```

## Multi-item subscriptions, trials, swaps, quantities, and grace periods

`Camavel_facture.Billable.owner` supports both `User` and `Organization` accounts from the same `billing_customers` table. Subscriptions support named tracks (`"default"` plus add-on slots), multi-price items in `billing_subscription_items` loaded without N+1 queries, Basil+ item-level billing periods, customer row locks (`FOR UPDATE` on PostgreSQL, `BEGIN IMMEDIATE` on SQLite), and terminal-state monotonic SQL guards that prevent stale webhooks from resurrecting canceled subscriptions.

- **Trials:** Attach plan trials during Checkout (`~trial_days:14`) or set a cardless generic trial cutoff with `Stripe.Customers.set_generic_trial`. End an active subscription trial immediately with `Stripe.Subscriptions.end_trial_now`.
- **Proration swaps and quantities:** `Stripe.Subscriptions.swap` defaults to `Create_prorations` and `Pending_if_incomplete` so a declined upgrade card does not grant higher-tier entitlements before payment settles. `swap_and_invoice` uses `Always_invoice` and `Error_if_incomplete` for immediate invoicing. Use `mutate_items`, `add_price`, `remove_item`, `update_quantity`, `increment_quantity`, and `decrement_quantity` for multi-item and licensed seat changes.
- **Cancel and grace-period resume:** `cancel` sets `cancel_at_period_end=true` and preserves entitlement while `Subscription.on_grace_period ~now` holds. `cancel_at` schedules cancellation at an explicit future UTC timestamp, `cancel_now` cancels immediately, and `resume` clears the scheduled cancellation while the grace period is still open.

```ocaml check
let upgrade_and_manage_seats service ~owner ~subscription_id ~new_price =
  match
    Camavel_facture.Stripe.Subscriptions.swap_and_invoice service ~owner
      ~subscription_id ~price:new_price ~quantity:5 ()
  with
  | Error _ as err -> err
  | Ok sub ->
      let _ = Camavel_facture.Subscription.on_grace_period in
      Ok sub

let cancel_then_resume service ~owner ~subscription_id =
  match
    Camavel_facture.Stripe.Subscriptions.cancel service ~owner ~subscription_id
      ()
  with
  | Error _ as err -> err
  | Ok _ ->
      Camavel_facture.Stripe.Subscriptions.resume service ~owner
        ~subscription_id ()
```

## Invoices, Stripe Tax, Tax IDs, and Billing Meters

- **Invoices and on-demand hosted redirects:** `billing_invoices` mirrors non-PII totals, tax amounts, numbers, and periods for fast indexed listing via `Store.list_invoices_for_owner`. Expiring Stripe hosted invoice URLs, PDF links, and receipt links are never stored in the database; `Stripe.Invoices.redirect_hosted` verifies ownership on every click, fetches a fresh link from Stripe (`Hosted_invoice`, `Invoice_pdf`, or `Receipt`), validates `https://` in `Production`, and responds with `Cache-Control: no-store, private`.
- **Stripe Tax and customer Tax IDs:** Pass `Checkout.tax_policy_automatic ~collect_tax_id:true ()` to enable `automatic_tax[enabled]=true`, `tax_id_collection[enabled]=true`, and `customer_update[address]=auto`. Manage `tax_exempt` (`none`, `exempt`, `reverse`) and `/v1/customers/{id}/tax_ids` via `Stripe.Tax.{update_customer_tax_exempt, create_tax_id, list_customer_tax_ids, delete_tax_id}`.
- **Billing Meters:** Report metered usage through `Stripe.Meters.record_event` (`POST /v1/billing/meter_events`) with a non-negative `int64` `value`, mandatory caller `identifier`, and UTC timestamp validated inside Stripe's 35-day backdate and 5-minute future skew bounds. Subscription sync resolves each distinct meter ID through `GET /v1/billing/meters/{id}` before opening the write transaction. Grant the Stripe key meter read access for metered subscriptions. When Stripe does not return a meter, the sync continues and keeps the stored event name; temporary failures retry the sync. The stored `meter_event_name` is the event name used to report usage. Subscription writes compare the fetch start time with `stripe_synced_at` to preserve newer snapshots and their items.

```ocaml check
let redirect_to_invoice service ~owner ~invoice_id ~req =
  Camavel_facture.Stripe.Invoices.redirect_hosted service ~owner ~invoice_id
    ~target:Camavel_facture.Stripe.Invoices.Hosted_invoice ~req ()

let record_api_usage service ~owner ~request_id =
  Camavel_facture.Stripe.Meters.record_event service ~owner
    ~event_name:"api_requests" ~value:1250L ~identifier:request_id ()

let add_eu_vat_id service ~owner ~vat_number =
  Camavel_facture.Stripe.Tax.create_tax_id service ~owner ~tax_type:"eu_vat"
    ~value:vat_number ()
```

## Webhooks, dunning hooks, mailables, GDPR privacy, and pruning

`Stripe.Webhook.route` mounts a public, `Camavel_http.Csrf.Exempt_stateless` webhook endpoint enforcing the 256 KiB body cap, `Camavel_http.Webhook_sig` HMAC-SHA256 verification (300-second window), `livemode` parity with the configured key mode, and atomic deduplication into PII-minimized `billing_webhook_events` (no raw JSON payload column). By default it enqueues a durable `Camavel_db.Jobs` job on the `"billing"` queue that fetches the authoritative object from Stripe before updating local rows under locks.

- **Transition-guarded dunning hooks and mailables:** Configure `Stripe.Hooks.t` (`on_checkout_payment_succeeded`, `on_subscription_synced`, `on_invoice_paid`, `on_payment_recovered`, `on_payment_failed`, `on_payment_action_required`, `on_subscription_canceled`). Inside hooks, `Stripe.Reconcile.current_event_id ()` returns the active `evt_*` identifier so `Camavel_facture.Mailables.{payment_receipt, payment_failed, payment_action_required}` derive deterministic `idempotency_key` values and enqueue AEAD-encrypted (`sensitive = true`) emails inside the same `Camavel_db.Tx.t`. User-facing dunning hooks are automatically suppressed for anonymized customers and never fire on terminal canceled subscriptions.
- **GDPR/CCPA `Privacy.unlink_billable`:** Clears `user_id` and cached payment-method display fields (`pm_kind`, `pm_brand`, `pm_last4`, `pm_exp_month`, `pm_exp_year`), replaces `owner_id` with an irreversible tombstone, clears `user_id` on `billing_checkout_sessions`, and sets `anonymized_at` while preserving non-PII financial and invoice audit rows. Delayed `customer.updated` webhooks do not overwrite anonymized records.
- **Retention `Prune`:** Deletes terminal (`processed`, `ignored`) webhook ledger rows older than 90 days (`FACTURE_WEBHOOK_RETENTION_DAYS`) and expired unpaid checkout reservations older than 30 days (`FACTURE_CHECKOUT_RETENTION_DAYS`) while preserving failed webhooks and paid checkout audit history. Schedule it with `Prune.schedule_task ()`.

```ocaml check
let dunning_hooks ~app_key ~resolve_email ~billing_url =
  {
    Camavel_facture.Stripe.Hooks.empty with
    on_payment_failed =
      Some
        (fun tx inv ->
          match
            ( resolve_email tx inv.customer_id,
              Camavel_facture.Stripe.Reconcile.current_event_id () )
          with
          | Some email, Some evt_id ->
              let payload =
                Camavel_facture.Mailables.payment_failed_payload_of_invoice
                  ~recipient_email:email ~billing_url
                  ~event_id:(Camavel_facture.Ids.Event_id.to_string evt_id)
                  inv
              in
              ignore
                (Camavel.Mail.queue ~app_key tx
                   Camavel_facture.Mailables.payment_failed payload);
              Ok ()
          | _ -> Ok ());
  }

let unlink_and_schedule service ~owner =
  let _unlinked : bool =
    Camavel_facture.Stripe.Privacy.unlink_billable service ~owner
  in
  Camavel_facture.Prune.schedule_task ()
```

## Compile-time fail-closed entitlement scopes

Mirroring `Camavel_sanctum.Middleware.token_scope`, `Camavel_facture.Middleware.requires` wraps a `Camavel_http.Router.entry` in an opaque `'env Middleware.entitled` witness, and `Middleware.billing_scope` accepts only entitled entries. Mounting an unguarded route inside `billing_scope` fails at compile time.

```ocaml check
let billing_routes ~service ~webhook_path ~pro_path =
  [
    Camavel_facture.Stripe.Webhook.route ~service webhook_path;
    Camavel_facture.Middleware.billing_scope ~service
      ~owner_of_principal:Camavel_facture.Billable.of_principal
      ~on_unentitled:
        (Camavel_facture.Middleware.redirect_to_upgrade
           ~path:"/settings/billing")
      [
        Camavel_facture.Middleware.requires
          (Camavel_facture.Entitlement.subscribed ~allow_grace:true ())
          (Camavel_http.Router.verified pro_path (fun () _principal () _req ->
               Camavel_http.Response.empty Camavel_http.Status.ok));
      ];
  ]
```

Attempting to mount a bare `Camavel_http.Router.entry` inside `billing_scope` without `Middleware.requires` is rejected by the OCaml type checker:

```ocaml check compile-fail
(* expect-error: Camavel_facture.Middleware.entitled *)
let invalid_billing_scope ~service ~pro_path =
  Camavel_facture.Middleware.billing_scope ~service
    ~owner_of_principal:Camavel_facture.Billable.of_principal
    [
      Camavel_http.Router.verified pro_path (fun () _principal () _req ->
          Camavel_http.Response.empty Camavel_http.Status.ok);
    ]
```

## Incremental adoption for existing Camavel applications

An existing Camavel application with custom Stripe checkout handlers or existing `cus_*` customer IDs can adopt `camavel_facture` incrementally without duplicating Stripe customers or dropping in-flight orders:

1. **Adopt existing Stripe customers (`Stripe.Adopt.adopt_customer` and `adopt_customer_and_reconcile`):** Link existing `(owner, cus_*)` pairs into `billing_customers` without calling `POST /v1/customers`. Use `~verify_with_stripe:true` (default) to verify `livemode` and hydrate non-PII payment method and `tax_exempt` summaries, `~verify_with_stripe:false` for zero-network batch backfills, or `adopt_customer_and_reconcile` to adopt and pull existing subscriptions and invoices in one step.
2. **Adopt in-flight Checkout Sessions (`Stripe.Adopt.adopt_checkout_session`):** Register an already-created `cs_*` session (owned or guest `owner = None`) with `expected_amount` and `client_reference_id` so incoming `checkout.session.completed` webhooks verify totals and invoke `Hooks.on_checkout_payment_succeeded`.
3. **Handle unreserved checkouts and custom webhook events (`Hooks.on_unreserved_checkout_completed` and `Hooks.on_unhandled_webhook_event`):** Catch paid Checkout Sessions created prior to cutover (or via Stripe Payment Links) and process legacy/custom event types such as `charge.refunded` inside the same locked webhook transaction with `Reconcile.current_event_id ()` bound. Prefer mutating local state or enqueueing an application `Camavel_db.Jobs` job inside `tx` rather than performing outbound network I/O while holding a database transaction open.

```ocaml check
let migrate_existing_customer service ~owner ~stripe_customer_id =
  Camavel_facture.Stripe.Adopt.adopt_customer_and_reconcile service ~owner
    ~stripe_customer_id ()

let adopt_legacy_order service ~stripe_session_id ~order_ref ~cents =
  Camavel_facture.Stripe.Adopt.adopt_checkout_session service
    ~stripe_session_id ~mode:Camavel_facture.Store.Payment
    ~client_reference_id:order_ref
    ~expected_amount:(Camavel_facture.Money.usd_cents cents)
    ()

let incremental_migration_hooks ~fulfill_legacy_order ~enqueue_refund_job =
  {
    Camavel_facture.Stripe.Hooks.empty with
    on_unreserved_checkout_completed =
      Some (fun tx payload -> fulfill_legacy_order tx payload);
    on_unhandled_webhook_event =
      Some
        (fun tx evt ->
          if String.equal evt.event_type "charge.refunded" then (
            enqueue_refund_job tx evt.stripe_event_id evt.stripe_object_id;
            Ok `Handled)
          else Ok `Ignored);
  }
```

## Six-state `/settings/billing` starter surface

The full starter wires an optional `/settings/billing` Inertia page (`starter/shared/billing_contract.ml`, `starter/app/http/controllers/billing.ml`, `starter/resources/js/pages/Settings/Billing.vue`, `starter-react/resources/js/pages/Settings/Billing.tsx`, `starter-melange/frontend/pages/Settings/Billing.mlx`, and `starter/app/views/billing_html.ml`) covering all six lifecycle states (`active`, `trialing`, `confirming`, `past_due`, `grace`, `empty`) with zero raw card inputs. `camavel new --minimal` strips the demo billing surface automatically.

```vue check
<script setup lang="ts">
import { computed } from 'vue'
import type { BillingSettingsProps } from '@/generated/types'
import { routes } from '@/generated/routes'

const props = defineProps<BillingSettingsProps>()

const primaryActionUrl = computed(() => {
  switch (props.state.kind) {
    case 'confirming':
      return routes.settingsBilling()
    case 'grace':
      return props.resume_url
    case 'empty':
      return props.checkout_url
    case 'active':
    case 'trialing':
    case 'past_due':
      return props.portal_url
  }
})
</script>

<template>
  <section :data-billing-state="props.state.kind">
    <a :href="primaryActionUrl" v-text="props.state.kind" />
  </section>
</template>
```

## Zero-network testing with `camavel_facture.testing`

`Camavel_facture_testing.Fake_stripe` simulates Stripe Checkout, Customers, Subscriptions, Billing Portal, Invoices, Tax IDs, and Billing Meters completely in memory over `Camavel_http.Client.Fake` and signs webhook requests with `Camavel_http.Webhook_sig.sign`. Feature suites run deterministically against both SQLite 3 and PostgreSQL 16 without live Stripe keys or network access:

```ocaml check
let verify_offline_checkout_flow ~pool ~clock ~user_id ~email =
  let fake = Camavel_facture_testing.Fake_stripe.create ~clock ~livemode:false () in
  let service =
    Camavel_facture.Stripe.create_for_test ~pool ~clock
      ~client:(Camavel_facture_testing.Fake_stripe.client fake)
      ~secret_key:(Camavel_facture_testing.Fake_stripe.secret_key fake)
      ~webhook_secret:(Camavel_facture_testing.Fake_stripe.webhook_secret fake)
      ~execution_mode:Camavel_facture.Stripe.Config.Inline_in_request ()
  in
  let owner = Camavel_facture.Billable.user user_id in
  let price = Camavel_facture.Ids.Price_id.of_string_exn "price_team_monthly" in
  match
    Camavel_facture.Stripe.Checkout.start_subscription service ~owner
      ~customer_email:email
      ~items:[ Camavel_facture.Stripe.Checkout.Price { price; quantity = Some 2 } ]
      ~success_url:"https://app.example.test/settings/billing?checkout=success"
      ~cancel_url:"https://app.example.test/settings/billing?checkout=cancelled"
      ()
  with
  | Error err -> Error (Camavel_facture.Stripe.Checkout.error_to_string err)
  | Ok started ->
      let resp =
        Camavel_facture_testing.Fake_stripe.deliver_checkout_completed fake
          ~service ~session_id:started.stripe_id ()
      in
      let entitled =
        Camavel_facture.Entitlement.check pool
          ~now:(Camavel_facture_testing.Fake_stripe.now fake)
          ~owner
          (Camavel_facture.Entitlement.subscribed ~allow_grace:true ())
      in
      Ok (Camavel_http.Response.status resp, entitled)
```

## Standalone `camavel-facture` operator CLI

Installing `camavel_facture` puts `camavel-facture` on the opam switch's path. Its `cmdliner` modules stay strictly inside `packages/camavel_facture/bin/` and never enter server libraries. Every subcommand supports `--json` (`schemaVersion: 1`) and scrubs Stripe secret keys, webhook secrets, and raw `Authorization` headers from stdout, stderr, logs, and errors:

```bash
camavel-facture config:check --env production --json
camavel-facture customer:reconcile --owner "user:$USER_UUID" --json
camavel-facture customer:reconcile --stripe-customer cus_example --invoice-limit 50 --json
camavel-facture webhook:status --queue billing --window-hours 24 --json
camavel-facture prune --dry-run --webhook-days 90 --checkout-days 30 --json
camavel-facture privacy:unlink --owner "user:$USER_UUID" --json
```

| Command | Purpose |
| --- | --- |
| `config:check` | Runs `Camavel_facture.Config_check.evaluate ~require_configured:true` against environment / `.env` settings and exits `0` on pass or `1` on failure. |
| `customer:reconcile` | Pulls authoritative customer, subscription, item, and invoice state from Stripe (`https://api.stripe.com` requires the pure-OCaml TLS `depopts`). |
| `webhook:status` | Reports `Camavel_db.Jobs` billing queue lag and PII-minimized `billing_webhook_events` status counts over `--window-hours`. |
| `prune` | Previews (`--dry-run`) or deletes aged terminal webhook rows and expired unpaid checkout reservations while preserving failed webhooks and paid audit history. |
| `privacy:unlink` | Executes `Privacy.unlink_billable` for a `user:<uuid>` or `<org_kind>:<org_id>` owner. |

## Related pages

- <a :href="withBase('/api/camavel_facture/index.html')" target="_self"><code>camavel_facture</code> API reference</a>
- [Package isolation and licensing](/v0.4/concepts/packages-and-drivers)
- [Personal access tokens](/v0.4/guide/sanctum-tokens)
- [Deployment and operations](/v0.4/guide/deployment-and-operations)
- [Environment variables](/v0.4/reference/configuration)
