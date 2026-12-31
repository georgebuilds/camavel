(* MIT License. Dual-dialect PostgreSQL 16 and SQLite 3 storage for Camavel Facture. *)

type tax_exempt = None_exempt | Exempt | Reverse

let tax_exempt_to_string = function
  | None_exempt -> "none"
  | Exempt -> "exempt"
  | Reverse -> "reverse"

let tax_exempt_of_string = function
  | "none" -> Some None_exempt
  | "exempt" -> Some Exempt
  | "reverse" -> Some Reverse
  | _ -> None

let equal_tax_exempt a b = a = b
let pp_tax_exempt fmt v = Format.pp_print_string fmt (tax_exempt_to_string v)

type checkout_mode = Subscription | Payment | Setup

let checkout_mode_to_string = function
  | Subscription -> "subscription"
  | Payment -> "payment"
  | Setup -> "setup"

let checkout_mode_of_string = function
  | "subscription" -> Some Subscription
  | "payment" -> Some Payment
  | "setup" -> Some Setup
  | _ -> None

let equal_checkout_mode a b = a = b

let pp_checkout_mode fmt v =
  Format.pp_print_string fmt (checkout_mode_to_string v)

type checkout_status = Reserved | Open | Complete | Expired | Failed

let checkout_status_to_string = function
  | Reserved -> "reserved"
  | Open -> "open"
  | Complete -> "complete"
  | Expired -> "expired"
  | Failed -> "failed"

let checkout_status_of_string = function
  | "reserved" -> Some Reserved
  | "open" -> Some Open
  | "complete" -> Some Complete
  | "expired" -> Some Expired
  | "failed" -> Some Failed
  | _ -> None

let equal_checkout_status a b = a = b

let pp_checkout_status fmt v =
  Format.pp_print_string fmt (checkout_status_to_string v)

type payment_status =
  | Unpaid
  | Paid
  | No_payment_required
  | Payment_failed
  | Refunded

let payment_status_to_string = function
  | Unpaid -> "unpaid"
  | Paid -> "paid"
  | No_payment_required -> "no_payment_required"
  | Payment_failed -> "failed"
  | Refunded -> "refunded"

let payment_status_of_string = function
  | "unpaid" -> Some Unpaid
  | "paid" -> Some Paid
  | "no_payment_required" -> Some No_payment_required
  | "failed" -> Some Payment_failed
  | "refunded" -> Some Refunded
  | _ -> None

let equal_payment_status a b = a = b

let pp_payment_status fmt v =
  Format.pp_print_string fmt (payment_status_to_string v)

type invoice_status =
  | Draft
  | Invoice_open
  | Invoice_paid
  | Uncollectible
  | Void

let invoice_status_to_string = function
  | Draft -> "draft"
  | Invoice_open -> "open"
  | Invoice_paid -> "paid"
  | Uncollectible -> "uncollectible"
  | Void -> "void"

let invoice_status_of_string = function
  | "draft" -> Some Draft
  | "open" -> Some Invoice_open
  | "paid" -> Some Invoice_paid
  | "uncollectible" -> Some Uncollectible
  | "void" -> Some Void
  | _ -> None

let equal_invoice_status a b = a = b

let pp_invoice_status fmt v =
  Format.pp_print_string fmt (invoice_status_to_string v)

type webhook_status =
  | Pending
  | Processing
  | Processed
  | Ignored
  | Webhook_failed

let webhook_status_to_string = function
  | Pending -> "pending"
  | Processing -> "processing"
  | Processed -> "processed"
  | Ignored -> "ignored"
  | Webhook_failed -> "failed"

let webhook_status_of_string = function
  | "pending" -> Some Pending
  | "processing" -> Some Processing
  | "processed" -> Some Processed
  | "ignored" -> Some Ignored
  | "failed" -> Some Webhook_failed
  | _ -> None

let equal_webhook_status a b = a = b

let pp_webhook_status fmt v =
  Format.pp_print_string fmt (webhook_status_to_string v)

type customer = {
  id : string;
  user_id : Camavel_shared.Ids.User_id.t option;
  owner_kind : string;
  owner_id : string;
  stripe_customer_id : Ids.Customer_id.t;
  livemode : bool;
  pm_kind : string option;
  pm_brand : string option;
  pm_last4 : string option;
  pm_exp_month : int option;
  pm_exp_year : int option;
  tax_exempt : tax_exempt;
  trial_ends_at : Ptime.t option;
  anonymized_at : Ptime.t option;
  last_stripe_sync_at : Ptime.t;
  created_at : Ptime.t;
  updated_at : Ptime.t;
}

type checkout_session = {
  id : string;
  customer_id : string option;
  user_id : Camavel_shared.Ids.User_id.t option;
  mode : checkout_mode;
  subscription_name : string option;
  client_reference_id : string option;
  idempotency_key : Ids.Idempotency_key.t;
  request_fingerprint : string option;
  stripe_session_id : Ids.Checkout_session_id.t option;
  stripe_payment_intent_id : Ids.Payment_intent_id.t option;
  status : checkout_status;
  payment_status : payment_status;
  expected_amount_minor : int64 option;
  currency : Money.Currency.t option;
  expires_at : Ptime.t;
  completed_at : Ptime.t option;
  created_at : Ptime.t;
  updated_at : Ptime.t;
}

type invoice = {
  id : string;
  customer_id : string;
  subscription_id : string option;
  stripe_invoice_id : Ids.Invoice_id.t;
  stripe_payment_intent_id : Ids.Payment_intent_id.t option;
  number : string option;
  status : invoice_status;
  currency : Money.Currency.t;
  subtotal_minor : int64;
  tax_minor : int64;
  total_minor : int64;
  amount_due_minor : int64;
  amount_paid_minor : int64;
  period_start : Ptime.t option;
  period_end : Ptime.t option;
  due_at : Ptime.t option;
  paid_at : Ptime.t option;
  created_at : Ptime.t;
}

type webhook_event = {
  id : int64;
  stripe_event_id : Ids.Event_id.t;
  event_type : string;
  api_version : string option;
  livemode : bool;
  stripe_object_id : string option;
  stripe_customer_id : Ids.Customer_id.t option;
  status : webhook_status;
  job_id : int64 option;
  attempts : int;
  failure_code : string option;
  stripe_created_at : Ptime.t;
  received_at : Ptime.t;
  processed_at : Ptime.t option;
}

type subscription_item_input = {
  id : string;
  stripe_item_id : Ids.Subscription_item_id.t;
  stripe_product_id : Ids.Product_id.t;
  stripe_price_id : Ids.Price_id.t;
  billing_scheme : Subscription.billing_scheme;
  meter_event_name : string option;
  quantity : int option;
}

let is_pg_tx tx = Camavel_db.Tx.dialect tx = Camavel_db.Dialect.Postgres
let is_pg_pool pool = Camavel_db.Pool.dialect pool = Camavel_db.Dialect.Postgres
let rfc3339 t = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6 t

let ptime_of_string raw =
  match Ptime.of_rfc3339 raw with
  | Ok (t, _, _) -> Some t
  | Error _ -> (
      match Ptime.of_rfc3339 (raw ^ "Z") with
      | Ok (t, _, _) -> Some t
      | Error _ -> None)

let bool_to_sqlite b = if b then 1 else 0
let bool_of_sqlite n = n <> 0

let parse_opt_result f = function
  | None -> Some None
  | Some raw -> ( match f raw with Ok v -> Some (Some v) | Error _ -> None)

let parse_opt_option f = function
  | None -> Some None
  | Some raw -> ( match f raw with Some v -> Some (Some v) | None -> None)

module Migration = struct
  let postgres_sql =
    {|CREATE TABLE billing_customers (
  id                  UUID PRIMARY KEY,
  user_id             UUID REFERENCES users(id) ON DELETE SET NULL,
  owner_kind          TEXT NOT NULL
                        CONSTRAINT billing_customers_owner_kind_chk
                        CHECK (length(owner_kind) BETWEEN 1 AND 64),
  owner_id            TEXT NOT NULL
                        CONSTRAINT billing_customers_owner_id_chk
                        CHECK (length(owner_id) BETWEEN 1 AND 255),
  stripe_customer_id  TEXT NOT NULL
                        CONSTRAINT billing_customers_stripe_customer_id_key UNIQUE,
  livemode            BOOLEAN NOT NULL,
  pm_kind             TEXT,
  pm_brand            TEXT,
  pm_last4            TEXT
                        CONSTRAINT billing_customers_pm_last4_chk
                        CHECK (pm_last4 IS NULL OR length(pm_last4) = 4),
  pm_exp_month        INTEGER
                        CONSTRAINT billing_customers_pm_exp_month_chk
                        CHECK (pm_exp_month IS NULL OR pm_exp_month BETWEEN 1 AND 12),
  pm_exp_year         INTEGER
                        CONSTRAINT billing_customers_pm_exp_year_chk
                        CHECK (pm_exp_year IS NULL OR pm_exp_year BETWEEN 2000 AND 9999),
  tax_exempt          TEXT NOT NULL DEFAULT 'none'
                        CONSTRAINT billing_customers_tax_exempt_chk
                        CHECK (tax_exempt IN ('none', 'exempt', 'reverse')),
  trial_ends_at       TIMESTAMPTZ,
  anonymized_at       TIMESTAMPTZ,
  last_stripe_sync_at TIMESTAMPTZ NOT NULL,
  created_at          TIMESTAMPTZ NOT NULL,
  updated_at          TIMESTAMPTZ NOT NULL
);

CREATE UNIQUE INDEX uq_billing_customers_active_owner
  ON billing_customers (owner_kind, owner_id)
  WHERE anonymized_at IS NULL;

CREATE INDEX idx_billing_customers_user_id
  ON billing_customers (user_id)
  WHERE user_id IS NOT NULL;

CREATE TABLE billing_subscriptions (
  id                     UUID PRIMARY KEY,
  customer_id            UUID NOT NULL REFERENCES billing_customers(id) ON DELETE RESTRICT,
  subscription_name      TEXT NOT NULL DEFAULT 'default'
                           CONSTRAINT billing_subscriptions_name_chk
                           CHECK (length(subscription_name) BETWEEN 1 AND 80),
  stripe_subscription_id TEXT NOT NULL
                           CONSTRAINT billing_subscriptions_stripe_id_key UNIQUE,
  stripe_status          TEXT NOT NULL
                           CONSTRAINT billing_subscriptions_status_chk
                           CHECK (stripe_status IN ('incomplete', 'incomplete_expired',
                              'trialing', 'active', 'past_due', 'canceled',
                              'unpaid', 'paused')),
  primary_price_id       TEXT,
  quantity               INTEGER
                           CONSTRAINT billing_subscriptions_quantity_chk
                           CHECK (quantity IS NULL OR quantity >= 0),
  currency               TEXT NOT NULL
                           CONSTRAINT billing_subscriptions_currency_chk
                           CHECK (length(currency) = 3),
  trial_ends_at          TIMESTAMPTZ,
  current_period_start   TIMESTAMPTZ,
  current_period_end     TIMESTAMPTZ,
  cancel_at_period_end   BOOLEAN NOT NULL DEFAULT FALSE,
  ends_at                TIMESTAMPTZ,
  canceled_at            TIMESTAMPTZ,
  latest_invoice_id      TEXT,
  stripe_synced_at       TIMESTAMPTZ NOT NULL,
  created_at             TIMESTAMPTZ NOT NULL,
  updated_at             TIMESTAMPTZ NOT NULL
);

CREATE INDEX idx_billing_subscriptions_customer_slot
  ON billing_subscriptions (customer_id, subscription_name, created_at DESC);

CREATE INDEX idx_billing_subscriptions_active_ends
  ON billing_subscriptions (stripe_status, ends_at)
  WHERE stripe_status IN ('active', 'trialing', 'past_due');

CREATE TABLE billing_subscription_items (
  id                UUID PRIMARY KEY,
  subscription_id   UUID NOT NULL REFERENCES billing_subscriptions(id) ON DELETE CASCADE,
  stripe_item_id    TEXT NOT NULL
                      CONSTRAINT billing_subscription_items_stripe_id_key UNIQUE,
  stripe_product_id TEXT NOT NULL,
  stripe_price_id   TEXT NOT NULL,
  billing_scheme    TEXT NOT NULL
                      CONSTRAINT billing_subscription_items_scheme_chk
                      CHECK (billing_scheme IN ('licensed', 'metered')),
  meter_event_name  TEXT,
  quantity          INTEGER
                      CONSTRAINT billing_subscription_items_quantity_chk
                      CHECK (quantity IS NULL OR quantity >= 0),
  created_at        TIMESTAMPTZ NOT NULL,
  updated_at        TIMESTAMPTZ NOT NULL
);

CREATE INDEX idx_billing_sub_items_sub_price
  ON billing_subscription_items (subscription_id, stripe_price_id);

CREATE TABLE billing_checkout_sessions (
  id                       UUID PRIMARY KEY,
  customer_id              UUID REFERENCES billing_customers(id) ON DELETE SET NULL,
  user_id                  UUID REFERENCES users(id) ON DELETE SET NULL,
  mode                     TEXT NOT NULL
                             CONSTRAINT billing_checkout_sessions_mode_chk
                             CHECK (mode IN ('subscription', 'payment', 'setup')),
  subscription_name        TEXT,
  client_reference_id      TEXT,
  idempotency_key          TEXT NOT NULL
                             CONSTRAINT billing_checkout_sessions_idempotency_key_key UNIQUE,
  request_fingerprint      TEXT,
  stripe_session_id        TEXT
                             CONSTRAINT billing_checkout_sessions_stripe_id_key UNIQUE,
  stripe_payment_intent_id TEXT,
  status                   TEXT NOT NULL
                             CONSTRAINT billing_checkout_sessions_status_chk
                             CHECK (status IN ('reserved', 'open', 'complete', 'expired', 'failed')),
  payment_status           TEXT NOT NULL
                             CONSTRAINT billing_checkout_sessions_payment_status_chk
                             CHECK (payment_status IN ('unpaid', 'paid', 'no_payment_required',
                                'failed', 'refunded')),
  expected_amount_minor    BIGINT
                             CONSTRAINT billing_checkout_sessions_expected_amount_chk
                             CHECK (expected_amount_minor IS NULL OR expected_amount_minor >= 0),
  currency                 TEXT
                             CONSTRAINT billing_checkout_sessions_currency_chk
                             CHECK (currency IS NULL OR length(currency) = 3),
  expires_at               TIMESTAMPTZ NOT NULL,
  completed_at             TIMESTAMPTZ,
  created_at               TIMESTAMPTZ NOT NULL,
  updated_at               TIMESTAMPTZ NOT NULL
);

CREATE INDEX idx_billing_checkout_owner_open
  ON billing_checkout_sessions (user_id, status, expires_at)
  WHERE status IN ('reserved', 'open');

CREATE INDEX idx_billing_checkout_customer_open
  ON billing_checkout_sessions (customer_id, status, expires_at)
  WHERE status IN ('reserved', 'open');

CREATE INDEX idx_billing_checkout_prune_expired
  ON billing_checkout_sessions (status, expires_at)
  WHERE status IN ('reserved', 'open', 'expired') AND payment_status = 'unpaid';

CREATE TABLE billing_invoices (
  id                       UUID PRIMARY KEY,
  customer_id              UUID NOT NULL REFERENCES billing_customers(id) ON DELETE RESTRICT,
  subscription_id          UUID REFERENCES billing_subscriptions(id) ON DELETE SET NULL,
  stripe_invoice_id        TEXT NOT NULL
                             CONSTRAINT billing_invoices_stripe_id_key UNIQUE,
  stripe_payment_intent_id TEXT,
  number                   TEXT,
  status                   TEXT NOT NULL
                             CONSTRAINT billing_invoices_status_chk
                             CHECK (status IN ('draft', 'open', 'paid', 'uncollectible', 'void')),
  currency                 TEXT NOT NULL
                             CONSTRAINT billing_invoices_currency_chk
                             CHECK (length(currency) = 3),
  subtotal_minor           BIGINT NOT NULL,
  tax_minor                BIGINT NOT NULL DEFAULT 0,
  total_minor              BIGINT NOT NULL,
  amount_due_minor         BIGINT NOT NULL,
  amount_paid_minor        BIGINT NOT NULL,
  period_start             TIMESTAMPTZ,
  period_end               TIMESTAMPTZ,
  due_at                   TIMESTAMPTZ,
  paid_at                  TIMESTAMPTZ,
  created_at               TIMESTAMPTZ NOT NULL
);

CREATE INDEX idx_billing_invoices_customer_created
  ON billing_invoices (customer_id, created_at DESC);

CREATE TABLE billing_webhook_events (
  id                 BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  stripe_event_id    TEXT NOT NULL
                       CONSTRAINT billing_webhook_events_stripe_event_id_key UNIQUE,
  event_type         TEXT NOT NULL,
  api_version        TEXT,
  livemode           BOOLEAN NOT NULL,
  stripe_object_id   TEXT,
  stripe_customer_id TEXT,
  status             TEXT NOT NULL
                       CONSTRAINT billing_webhook_events_status_chk
                       CHECK (status IN ('pending', 'processing', 'processed',
                          'ignored', 'failed')),
  job_id             BIGINT,
  attempts           INTEGER NOT NULL DEFAULT 0
                       CONSTRAINT billing_webhook_events_attempts_chk
                       CHECK (attempts >= 0),
  failure_code       TEXT,
  stripe_created_at  TIMESTAMPTZ NOT NULL,
  received_at        TIMESTAMPTZ NOT NULL,
  processed_at       TIMESTAMPTZ
);

CREATE INDEX idx_billing_webhook_events_status_received
  ON billing_webhook_events (status, received_at);
|}

  let sqlite_sql =
    {|CREATE TABLE billing_customers (
  id                  TEXT PRIMARY KEY,
  user_id             TEXT REFERENCES users(id) ON DELETE SET NULL,
  owner_kind          TEXT NOT NULL
                        CONSTRAINT billing_customers_owner_kind_chk
                        CHECK (length(owner_kind) BETWEEN 1 AND 64),
  owner_id            TEXT NOT NULL
                        CONSTRAINT billing_customers_owner_id_chk
                        CHECK (length(owner_id) BETWEEN 1 AND 255),
  stripe_customer_id  TEXT NOT NULL
                        CONSTRAINT billing_customers_stripe_customer_id_key UNIQUE,
  livemode            INTEGER NOT NULL
                        CONSTRAINT billing_customers_livemode_chk
                        CHECK (livemode IN (0, 1)),
  pm_kind             TEXT,
  pm_brand            TEXT,
  pm_last4            TEXT
                        CONSTRAINT billing_customers_pm_last4_chk
                        CHECK (pm_last4 IS NULL OR length(pm_last4) = 4),
  pm_exp_month        INTEGER
                        CONSTRAINT billing_customers_pm_exp_month_chk
                        CHECK (pm_exp_month IS NULL OR pm_exp_month BETWEEN 1 AND 12),
  pm_exp_year         INTEGER
                        CONSTRAINT billing_customers_pm_exp_year_chk
                        CHECK (pm_exp_year IS NULL OR pm_exp_year BETWEEN 2000 AND 9999),
  tax_exempt          TEXT NOT NULL DEFAULT 'none'
                        CONSTRAINT billing_customers_tax_exempt_chk
                        CHECK (tax_exempt IN ('none', 'exempt', 'reverse')),
  trial_ends_at       TEXT,
  anonymized_at       TEXT,
  last_stripe_sync_at TEXT NOT NULL,
  created_at          TEXT NOT NULL,
  updated_at          TEXT NOT NULL
);

CREATE UNIQUE INDEX uq_billing_customers_active_owner
  ON billing_customers (owner_kind, owner_id)
  WHERE anonymized_at IS NULL;

CREATE INDEX idx_billing_customers_user_id
  ON billing_customers (user_id)
  WHERE user_id IS NOT NULL;

CREATE TABLE billing_subscriptions (
  id                     TEXT PRIMARY KEY,
  customer_id            TEXT NOT NULL REFERENCES billing_customers(id) ON DELETE RESTRICT,
  subscription_name      TEXT NOT NULL DEFAULT 'default'
                           CONSTRAINT billing_subscriptions_name_chk
                           CHECK (length(subscription_name) BETWEEN 1 AND 80),
  stripe_subscription_id TEXT NOT NULL
                           CONSTRAINT billing_subscriptions_stripe_id_key UNIQUE,
  stripe_status          TEXT NOT NULL
                           CONSTRAINT billing_subscriptions_status_chk
                           CHECK (stripe_status IN ('incomplete', 'incomplete_expired',
                              'trialing', 'active', 'past_due', 'canceled',
                              'unpaid', 'paused')),
  primary_price_id       TEXT,
  quantity               INTEGER
                           CONSTRAINT billing_subscriptions_quantity_chk
                           CHECK (quantity IS NULL OR quantity >= 0),
  currency               TEXT NOT NULL
                           CONSTRAINT billing_subscriptions_currency_chk
                           CHECK (length(currency) = 3),
  trial_ends_at          TEXT,
  current_period_start   TEXT,
  current_period_end     TEXT,
  cancel_at_period_end   INTEGER NOT NULL DEFAULT 0
                           CONSTRAINT billing_subscriptions_cancel_at_period_end_chk
                           CHECK (cancel_at_period_end IN (0, 1)),
  ends_at                TEXT,
  canceled_at            TEXT,
  latest_invoice_id      TEXT,
  stripe_synced_at       TEXT NOT NULL,
  created_at             TEXT NOT NULL,
  updated_at             TEXT NOT NULL
);

CREATE INDEX idx_billing_subscriptions_customer_slot
  ON billing_subscriptions (customer_id, subscription_name, created_at DESC);

CREATE INDEX idx_billing_subscriptions_active_ends
  ON billing_subscriptions (stripe_status, ends_at)
  WHERE stripe_status IN ('active', 'trialing', 'past_due');

CREATE TABLE billing_subscription_items (
  id                TEXT PRIMARY KEY,
  subscription_id   TEXT NOT NULL REFERENCES billing_subscriptions(id) ON DELETE CASCADE,
  stripe_item_id    TEXT NOT NULL
                      CONSTRAINT billing_subscription_items_stripe_id_key UNIQUE,
  stripe_product_id TEXT NOT NULL,
  stripe_price_id   TEXT NOT NULL,
  billing_scheme    TEXT NOT NULL
                      CONSTRAINT billing_subscription_items_scheme_chk
                      CHECK (billing_scheme IN ('licensed', 'metered')),
  meter_event_name  TEXT,
  quantity          INTEGER
                      CONSTRAINT billing_subscription_items_quantity_chk
                      CHECK (quantity IS NULL OR quantity >= 0),
  created_at        TEXT NOT NULL,
  updated_at        TEXT NOT NULL
);

CREATE INDEX idx_billing_sub_items_sub_price
  ON billing_subscription_items (subscription_id, stripe_price_id);

CREATE TABLE billing_checkout_sessions (
  id                       TEXT PRIMARY KEY,
  customer_id              TEXT REFERENCES billing_customers(id) ON DELETE SET NULL,
  user_id                  TEXT REFERENCES users(id) ON DELETE SET NULL,
  mode                     TEXT NOT NULL
                             CONSTRAINT billing_checkout_sessions_mode_chk
                             CHECK (mode IN ('subscription', 'payment', 'setup')),
  subscription_name        TEXT,
  client_reference_id      TEXT,
  idempotency_key          TEXT NOT NULL
                             CONSTRAINT billing_checkout_sessions_idempotency_key_key UNIQUE,
  request_fingerprint      TEXT,
  stripe_session_id        TEXT
                             CONSTRAINT billing_checkout_sessions_stripe_id_key UNIQUE,
  stripe_payment_intent_id TEXT,
  status                   TEXT NOT NULL
                             CONSTRAINT billing_checkout_sessions_status_chk
                             CHECK (status IN ('reserved', 'open', 'complete', 'expired', 'failed')),
  payment_status           TEXT NOT NULL
                             CONSTRAINT billing_checkout_sessions_payment_status_chk
                             CHECK (payment_status IN ('unpaid', 'paid', 'no_payment_required',
                                'failed', 'refunded')),
  expected_amount_minor    INTEGER
                             CONSTRAINT billing_checkout_sessions_expected_amount_chk
                             CHECK (expected_amount_minor IS NULL OR expected_amount_minor >= 0),
  currency                 TEXT
                             CONSTRAINT billing_checkout_sessions_currency_chk
                             CHECK (currency IS NULL OR length(currency) = 3),
  expires_at               TEXT NOT NULL,
  completed_at             TEXT,
  created_at               TEXT NOT NULL,
  updated_at               TEXT NOT NULL
);

CREATE INDEX idx_billing_checkout_owner_open
  ON billing_checkout_sessions (user_id, status, expires_at)
  WHERE status IN ('reserved', 'open');

CREATE INDEX idx_billing_checkout_customer_open
  ON billing_checkout_sessions (customer_id, status, expires_at)
  WHERE status IN ('reserved', 'open');

CREATE INDEX idx_billing_checkout_prune_expired
  ON billing_checkout_sessions (status, expires_at)
  WHERE status IN ('reserved', 'open', 'expired') AND payment_status = 'unpaid';

CREATE TABLE billing_invoices (
  id                       TEXT PRIMARY KEY,
  customer_id              TEXT NOT NULL REFERENCES billing_customers(id) ON DELETE RESTRICT,
  subscription_id          TEXT REFERENCES billing_subscriptions(id) ON DELETE SET NULL,
  stripe_invoice_id        TEXT NOT NULL
                             CONSTRAINT billing_invoices_stripe_id_key UNIQUE,
  stripe_payment_intent_id TEXT,
  number                   TEXT,
  status                   TEXT NOT NULL
                             CONSTRAINT billing_invoices_status_chk
                             CHECK (status IN ('draft', 'open', 'paid', 'uncollectible', 'void')),
  currency                 TEXT NOT NULL
                             CONSTRAINT billing_invoices_currency_chk
                             CHECK (length(currency) = 3),
  subtotal_minor           INTEGER NOT NULL,
  tax_minor                INTEGER NOT NULL DEFAULT 0,
  total_minor              INTEGER NOT NULL,
  amount_due_minor         INTEGER NOT NULL,
  amount_paid_minor        INTEGER NOT NULL,
  period_start             TEXT,
  period_end               TEXT,
  due_at                   TEXT,
  paid_at                  TEXT,
  created_at               TEXT NOT NULL
);

CREATE INDEX idx_billing_invoices_customer_created
  ON billing_invoices (customer_id, created_at DESC);

CREATE TABLE billing_webhook_events (
  id                 INTEGER PRIMARY KEY AUTOINCREMENT,
  stripe_event_id    TEXT NOT NULL
                       CONSTRAINT billing_webhook_events_stripe_event_id_key UNIQUE,
  event_type         TEXT NOT NULL,
  api_version        TEXT,
  livemode           INTEGER NOT NULL
                       CONSTRAINT billing_webhook_events_livemode_chk
                       CHECK (livemode IN (0, 1)),
  stripe_object_id   TEXT,
  stripe_customer_id TEXT,
  status             TEXT NOT NULL
                       CONSTRAINT billing_webhook_events_status_chk
                       CHECK (status IN ('pending', 'processing', 'processed',
                          'ignored', 'failed')),
  job_id             INTEGER,
  attempts           INTEGER NOT NULL DEFAULT 0
                       CONSTRAINT billing_webhook_events_attempts_chk
                       CHECK (attempts >= 0),
  failure_code       TEXT,
  stripe_created_at  TEXT NOT NULL,
  received_at        TEXT NOT NULL,
  processed_at       TEXT
);

CREATE INDEX idx_billing_webhook_events_status_received
  ON billing_webhook_events (status, received_at);
|}

  let source ~directory =
    Camavel_migrations.Migration_source.make ~namespace:"camavel_facture"
      ~directory ()
end

(* === 1. billing_customers === *)

let cust_cols_pg =
  "id::text, user_id::text, owner_kind, owner_id, stripe_customer_id, \
   livemode, pm_kind, pm_brand, pm_last4, pm_exp_month, pm_exp_year, \
   tax_exempt, trial_ends_at, anonymized_at, last_stripe_sync_at, created_at, \
   updated_at"

let cust_cols_sqlite =
  "id, user_id, owner_kind, owner_id, stripe_customer_id, livemode, pm_kind, \
   pm_brand, pm_last4, pm_exp_month, pm_exp_year, tax_exempt, trial_ends_at, \
   anonymized_at, last_stripe_sync_at, created_at, updated_at"

let cust_row_pg =
  Caqti_type.(
    t3
      (t6 string (option string) string string string bool)
      (t6 (option string) (option string) (option string) (option int)
         (option int) string)
      (t5 (option ptime) (option ptime) ptime ptime ptime))

let cust_row_sqlite =
  Caqti_type.(
    t3
      (t6 string (option string) string string string int)
      (t6 (option string) (option string) (option string) (option int)
         (option int) string)
      (t5 (option string) (option string) string string string))

let customer_of_row_pg
    ( (id, user_id_s, owner_kind, owner_id, stripe_cust_s, livemode),
      (pm_kind, pm_brand, pm_last4, pm_exp_month, pm_exp_year, tax_exempt_s),
      (trial_ends_at, anonymized_at, last_stripe_sync_at, created_at, updated_at)
    ) =
  match
    ( parse_opt_result Camavel_shared.Ids.User_id.of_string user_id_s,
      Ids.Customer_id.of_string stripe_cust_s,
      tax_exempt_of_string tax_exempt_s )
  with
  | Some user_id, Ok stripe_customer_id, Some tax_exempt ->
      Some
        {
          id;
          user_id;
          owner_kind;
          owner_id;
          stripe_customer_id;
          livemode;
          pm_kind;
          pm_brand;
          pm_last4;
          pm_exp_month;
          pm_exp_year;
          tax_exempt;
          trial_ends_at;
          anonymized_at;
          last_stripe_sync_at;
          created_at;
          updated_at;
        }
  | _ -> None

let customer_of_row_sqlite
    ( (id, user_id_s, owner_kind, owner_id, stripe_cust_s, livemode),
      (pm_kind, pm_brand, pm_last4, pm_exp_month, pm_exp_year, tax_exempt_s),
      (trial_ends_s, anonymized_s, sync_s, created_s, updated_s) ) =
  match
    ( parse_opt_option ptime_of_string trial_ends_s,
      parse_opt_option ptime_of_string anonymized_s,
      ptime_of_string sync_s,
      ptime_of_string created_s,
      ptime_of_string updated_s )
  with
  | ( Some trial_ends_at,
      Some anonymized_at,
      Some last_stripe_sync_at,
      Some created_at,
      Some updated_at ) ->
      customer_of_row_pg
        ( ( id,
            user_id_s,
            owner_kind,
            owner_id,
            stripe_cust_s,
            bool_of_sqlite livemode ),
          (pm_kind, pm_brand, pm_last4, pm_exp_month, pm_exp_year, tax_exempt_s),
          ( trial_ends_at,
            anonymized_at,
            last_stripe_sync_at,
            created_at,
            updated_at ) )
  | _ -> None

let upsert_customer_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(
      t3
        (t6 string (option string) string string string bool)
        (t6 (option string) (option string) (option string) (option int)
           (option int) string)
        (t4 (option ptime) ptime ptime ptime))
    ->? cust_row_pg
    @@ "INSERT INTO billing_customers (id, user_id, owner_kind, owner_id, \
        stripe_customer_id, livemode, pm_kind, pm_brand, pm_last4, \
        pm_exp_month, pm_exp_year, tax_exempt, trial_ends_at, \
        last_stripe_sync_at, created_at, updated_at) VALUES (?::text::uuid, \
        ?::text::uuid, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?::timestamptz, \
        ?::timestamptz, ?::timestamptz, ?::timestamptz) ON CONFLICT \
        (stripe_customer_id) DO UPDATE SET pm_kind = \
        COALESCE(EXCLUDED.pm_kind, billing_customers.pm_kind), pm_brand = CASE \
        WHEN EXCLUDED.pm_kind IS NOT NULL THEN EXCLUDED.pm_brand ELSE \
        billing_customers.pm_brand END, pm_last4 = CASE WHEN EXCLUDED.pm_kind \
        IS NOT NULL THEN EXCLUDED.pm_last4 ELSE billing_customers.pm_last4 \
        END, pm_exp_month = CASE WHEN EXCLUDED.pm_kind IS NOT NULL THEN \
        EXCLUDED.pm_exp_month ELSE billing_customers.pm_exp_month END, \
        pm_exp_year = CASE WHEN EXCLUDED.pm_kind IS NOT NULL THEN \
        EXCLUDED.pm_exp_year ELSE billing_customers.pm_exp_year END, \
        tax_exempt = EXCLUDED.tax_exempt, trial_ends_at = \
        COALESCE(EXCLUDED.trial_ends_at, billing_customers.trial_ends_at), \
        last_stripe_sync_at = EXCLUDED.last_stripe_sync_at, updated_at = \
        EXCLUDED.updated_at WHERE billing_customers.anonymized_at IS NULL \
        RETURNING " ^ cust_cols_pg)

let upsert_customer_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(
      t3
        (t6 string (option string) string string string int)
        (t6 (option string) (option string) (option string) (option int)
           (option int) string)
        (t4 (option string) string string string))
    ->? cust_row_sqlite
    @@ "INSERT INTO billing_customers (id, user_id, owner_kind, owner_id, \
        stripe_customer_id, livemode, pm_kind, pm_brand, pm_last4, \
        pm_exp_month, pm_exp_year, tax_exempt, trial_ends_at, \
        last_stripe_sync_at, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?, \
        ?, ?, ?, ?, ?, ?, ?, ?, ?, ?) ON CONFLICT (stripe_customer_id) DO \
        UPDATE SET pm_kind = COALESCE(EXCLUDED.pm_kind, \
        billing_customers.pm_kind), pm_brand = CASE WHEN EXCLUDED.pm_kind IS \
        NOT NULL THEN EXCLUDED.pm_brand ELSE billing_customers.pm_brand END, \
        pm_last4 = CASE WHEN EXCLUDED.pm_kind IS NOT NULL THEN \
        EXCLUDED.pm_last4 ELSE billing_customers.pm_last4 END, pm_exp_month = \
        CASE WHEN EXCLUDED.pm_kind IS NOT NULL THEN EXCLUDED.pm_exp_month ELSE \
        billing_customers.pm_exp_month END, pm_exp_year = CASE WHEN \
        EXCLUDED.pm_kind IS NOT NULL THEN EXCLUDED.pm_exp_year ELSE \
        billing_customers.pm_exp_year END, tax_exempt = EXCLUDED.tax_exempt, \
        trial_ends_at = COALESCE(EXCLUDED.trial_ends_at, \
        billing_customers.trial_ends_at), last_stripe_sync_at = \
        EXCLUDED.last_stripe_sync_at, updated_at = EXCLUDED.updated_at WHERE \
        billing_customers.anonymized_at IS NULL RETURNING " ^ cust_cols_sqlite)

let find_customer_by_owner_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->? cust_row_pg)
    @@ "SELECT " ^ cust_cols_pg
    ^ " FROM billing_customers WHERE owner_kind = ? AND owner_id = ? AND \
       anonymized_at IS NULL")

let find_customer_by_owner_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->? cust_row_sqlite)
    @@ "SELECT " ^ cust_cols_sqlite
    ^ " FROM billing_customers WHERE owner_kind = ? AND owner_id = ? AND \
       anonymized_at IS NULL")

let find_customer_by_id_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? cust_row_pg)
    @@ "SELECT " ^ cust_cols_pg
    ^ " FROM billing_customers WHERE id = ?::text::uuid")

let find_customer_by_id_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? cust_row_sqlite)
    @@ "SELECT " ^ cust_cols_sqlite ^ " FROM billing_customers WHERE id = ?")

let find_customer_by_stripe_id_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? cust_row_pg)
    @@ "SELECT " ^ cust_cols_pg
    ^ " FROM billing_customers WHERE stripe_customer_id = ?")

let find_customer_by_stripe_id_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? cust_row_sqlite)
    @@ "SELECT " ^ cust_cols_sqlite
    ^ " FROM billing_customers WHERE stripe_customer_id = ?")

let lock_customer_by_owner_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->? cust_row_pg)
    @@ "SELECT " ^ cust_cols_pg
    ^ " FROM billing_customers WHERE owner_kind = ? AND owner_id = ? AND \
       anonymized_at IS NULL FOR UPDATE")

let lock_customer_by_stripe_id_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? cust_row_pg)
    @@ "SELECT " ^ cust_cols_pg
    ^ " FROM billing_customers WHERE stripe_customer_id = ? FOR UPDATE")

let set_customer_trial_ends_at_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 (option ptime) ptime string string) ->? cust_row_pg)
    @@ "UPDATE billing_customers SET trial_ends_at = ?::timestamptz, \
        updated_at = ?::timestamptz WHERE owner_kind = ? AND owner_id = ? AND \
        anonymized_at IS NULL RETURNING " ^ cust_cols_pg)

let set_customer_trial_ends_at_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 (option string) string string string) ->? cust_row_sqlite)
    @@ "UPDATE billing_customers SET trial_ends_at = ?, updated_at = ? WHERE \
        owner_kind = ? AND owner_id = ? AND anonymized_at IS NULL RETURNING "
    ^ cust_cols_sqlite)

let unlink_billable_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t5 string ptime ptime string string) ->* Caqti_type.string)
    @@ "UPDATE billing_customers SET user_id = NULL, owner_id = ?, pm_kind = \
        NULL, pm_brand = NULL, pm_last4 = NULL, pm_exp_month = NULL, \
        pm_exp_year = NULL, anonymized_at = ?::timestamptz, updated_at = \
        ?::timestamptz WHERE owner_kind = ? AND owner_id = ? AND anonymized_at \
        IS NULL RETURNING id::text")

let unlink_billable_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t5 string string string string string) ->* Caqti_type.string)
    @@ "UPDATE billing_customers SET user_id = NULL, owner_id = ?, pm_kind = \
        NULL, pm_brand = NULL, pm_last4 = NULL, pm_exp_month = NULL, \
        pm_exp_year = NULL, anonymized_at = ?, updated_at = ? WHERE owner_kind \
        = ? AND owner_id = ? AND anonymized_at IS NULL RETURNING id")

let unlink_checkouts_by_customer_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 ptime string) ->. Caqti_type.unit)
    @@ "UPDATE billing_checkout_sessions SET user_id = NULL, updated_at = \
        ?::timestamptz WHERE customer_id = ?::text::uuid AND user_id IS NOT \
        NULL")

let unlink_checkouts_by_customer_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->. Caqti_type.unit)
    @@ "UPDATE billing_checkout_sessions SET user_id = NULL, updated_at = ? \
        WHERE customer_id = ? AND user_id IS NOT NULL")

let unlink_checkouts_by_user_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 ptime string) ->. Caqti_type.unit)
    @@ "UPDATE billing_checkout_sessions SET user_id = NULL, updated_at = \
        ?::timestamptz WHERE user_id = ?::text::uuid")

let unlink_checkouts_by_user_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->. Caqti_type.unit)
    @@ "UPDATE billing_checkout_sessions SET user_id = NULL, updated_at = ? \
        WHERE user_id = ?")

let upsert_customer tx ~id ~owner ~stripe_customer_id ~livemode ?pm_kind
    ?pm_brand ?pm_last4 ?pm_exp_month ?pm_exp_year ?(tax_exempt = None_exempt)
    ?trial_ends_at ~now () =
  let uid =
    Option.map Camavel_shared.Ids.User_id.to_string (Billable.user_id_opt owner)
  in
  let okind = Billable.owner_kind owner in
  let oid = Billable.owner_id owner in
  let scid = Ids.Customer_id.to_string stripe_customer_id in
  let tex = tax_exempt_to_string tax_exempt in
  let raw_opt =
    if is_pg_tx tx then
      Camavel_db.Query.find_opt ~name:"facture.upsert_customer" tx
        upsert_customer_pg_req
        ( (id, uid, okind, oid, scid, livemode),
          (pm_kind, pm_brand, pm_last4, pm_exp_month, pm_exp_year, tex),
          (trial_ends_at, now, now, now) )
      |> fun opt ->
      Option.map
        (fun row ->
          match customer_of_row_pg row with
          | Some c -> c
          | None ->
              failwith "Camavel_facture.Store.upsert_customer: invalid row")
        opt
    else
      let now_s = rfc3339 now in
      Camavel_db.Query.find_opt ~name:"facture.upsert_customer" tx
        upsert_customer_sqlite_req
        ( (id, uid, okind, oid, scid, bool_to_sqlite livemode),
          (pm_kind, pm_brand, pm_last4, pm_exp_month, pm_exp_year, tex),
          (Option.map rfc3339 trial_ends_at, now_s, now_s, now_s) )
      |> fun opt ->
      Option.map
        (fun row ->
          match customer_of_row_sqlite row with
          | Some c -> c
          | None ->
              failwith "Camavel_facture.Store.upsert_customer: invalid row")
        opt
  in
  match raw_opt with Some c -> Ok c | None -> Error `Customer_anonymized

let find_customer_by_owner pool owner =
  let params = (Billable.owner_kind owner, Billable.owner_id owner) in
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.find_opt ~name:"facture.find_customer_by_owner"
      pool find_customer_by_owner_pg_req params
    |> fun opt -> Option.bind opt customer_of_row_pg
  else
    Camavel_db.Query.On_pool.find_opt ~name:"facture.find_customer_by_owner"
      pool find_customer_by_owner_sqlite_req params
    |> fun opt -> Option.bind opt customer_of_row_sqlite

let find_customer_by_owner_tx tx owner =
  let params = (Billable.owner_kind owner, Billable.owner_id owner) in
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.find_customer_by_owner" tx
      find_customer_by_owner_pg_req params
    |> fun opt -> Option.bind opt customer_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.find_customer_by_owner" tx
      find_customer_by_owner_sqlite_req params
    |> fun opt -> Option.bind opt customer_of_row_sqlite

let find_customer_by_id_tx tx id =
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.find_customer_by_id" tx
      find_customer_by_id_pg_req id
    |> fun opt -> Option.bind opt customer_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.find_customer_by_id" tx
      find_customer_by_id_sqlite_req id
    |> fun opt -> Option.bind opt customer_of_row_sqlite

let find_customer_by_stripe_id pool scid =
  let s = Ids.Customer_id.to_string scid in
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.find_opt ~name:"facture.find_customer_by_stripe_id"
      pool find_customer_by_stripe_id_pg_req s
    |> fun opt -> Option.bind opt customer_of_row_pg
  else
    Camavel_db.Query.On_pool.find_opt ~name:"facture.find_customer_by_stripe_id"
      pool find_customer_by_stripe_id_sqlite_req s
    |> fun opt -> Option.bind opt customer_of_row_sqlite

let find_customer_by_stripe_id_tx tx scid =
  let s = Ids.Customer_id.to_string scid in
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.find_customer_by_stripe_id" tx
      find_customer_by_stripe_id_pg_req s
    |> fun opt -> Option.bind opt customer_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.find_customer_by_stripe_id" tx
      find_customer_by_stripe_id_sqlite_req s
    |> fun opt -> Option.bind opt customer_of_row_sqlite

let lock_customer_by_owner_tx tx owner =
  let params = (Billable.owner_kind owner, Billable.owner_id owner) in
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.lock_customer_by_owner" tx
      lock_customer_by_owner_pg_req params
    |> fun opt -> Option.bind opt customer_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.lock_customer_by_owner" tx
      find_customer_by_owner_sqlite_req params
    |> fun opt -> Option.bind opt customer_of_row_sqlite

let lock_customer_by_stripe_id_tx tx scid =
  let s = Ids.Customer_id.to_string scid in
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.lock_customer_by_stripe_id" tx
      lock_customer_by_stripe_id_pg_req s
    |> fun opt -> Option.bind opt customer_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.lock_customer_by_stripe_id" tx
      find_customer_by_stripe_id_sqlite_req s
    |> fun opt -> Option.bind opt customer_of_row_sqlite

let set_customer_trial_ends_at tx ~owner ~trial_ends_at ~now =
  let okind = Billable.owner_kind owner in
  let oid = Billable.owner_id owner in
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.set_customer_trial_ends_at" tx
      set_customer_trial_ends_at_pg_req
      (trial_ends_at, now, okind, oid)
    |> fun opt -> Option.bind opt customer_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.set_customer_trial_ends_at" tx
      set_customer_trial_ends_at_sqlite_req
      (Option.map rfc3339 trial_ends_at, rfc3339 now, okind, oid)
    |> fun opt -> Option.bind opt customer_of_row_sqlite

let unlink_billable tx ~owner ~tombstone ~now =
  let okind = Billable.owner_kind owner in
  let oid = Billable.owner_id owner in
  let changed =
    if is_pg_tx tx then (
      let ids =
        Camavel_db.Query.collect_list ~name:"facture.unlink_billable" tx
          unlink_billable_pg_req
          (tombstone, now, now, okind, oid)
      in
      List.iter
        (fun cid ->
          Camavel_db.Query.exec ~name:"facture.unlink_checkouts_by_customer" tx
            unlink_checkouts_by_customer_pg_req (now, cid))
        ids;
      Option.iter
        (fun uid ->
          Camavel_db.Query.exec ~name:"facture.unlink_checkouts_by_user" tx
            unlink_checkouts_by_user_pg_req
            (now, Camavel_shared.Ids.User_id.to_string uid))
        (Billable.user_id_opt owner);
      ids)
    else
      let now_s = rfc3339 now in
      let ids =
        Camavel_db.Query.collect_list ~name:"facture.unlink_billable" tx
          unlink_billable_sqlite_req
          (tombstone, now_s, now_s, okind, oid)
      in
      List.iter
        (fun cid ->
          Camavel_db.Query.exec ~name:"facture.unlink_checkouts_by_customer" tx
            unlink_checkouts_by_customer_sqlite_req (now_s, cid))
        ids;
      Option.iter
        (fun uid ->
          Camavel_db.Query.exec ~name:"facture.unlink_checkouts_by_user" tx
            unlink_checkouts_by_user_sqlite_req
            (now_s, Camavel_shared.Ids.User_id.to_string uid))
        (Billable.user_id_opt owner);
      ids
  in
  changed <> []

(* === 2. billing_subscriptions & billing_subscription_items === *)

let sub_cols_pg =
  "id::text, customer_id::text, subscription_name, stripe_subscription_id, \
   stripe_status, primary_price_id, quantity, currency, trial_ends_at, \
   current_period_start, current_period_end, cancel_at_period_end, ends_at, \
   canceled_at, latest_invoice_id, stripe_synced_at, created_at, updated_at"

let sub_cols_sqlite =
  "id, customer_id, subscription_name, stripe_subscription_id, stripe_status, \
   primary_price_id, quantity, currency, trial_ends_at, current_period_start, \
   current_period_end, cancel_at_period_end, ends_at, canceled_at, \
   latest_invoice_id, stripe_synced_at, created_at, updated_at"

let sub_row_pg =
  Caqti_type.(
    t3
      (t6 string string string string string (option string))
      (t6 (option int) string (option ptime) (option ptime) (option ptime) bool)
      (t6 (option ptime) (option ptime) (option string) ptime ptime ptime))

let sub_row_sqlite =
  Caqti_type.(
    t3
      (t6 string string string string string (option string))
      (t6 (option int) string (option string) (option string) (option string)
         int)
      (t6 (option string) (option string) (option string) string string string))

let item_cols_pg =
  "id::text, subscription_id::text, stripe_item_id, stripe_product_id, \
   stripe_price_id, billing_scheme, meter_event_name, quantity, created_at, \
   updated_at"

let item_cols_sqlite =
  "id, subscription_id, stripe_item_id, stripe_product_id, stripe_price_id, \
   billing_scheme, meter_event_name, quantity, created_at, updated_at"

let item_row_pg =
  Caqti_type.(
    t2
      (t5 string string string string string)
      (t5 string (option string) (option int) ptime ptime))

let item_row_sqlite =
  Caqti_type.(
    t2
      (t5 string string string string string)
      (t5 string (option string) (option int) string string))

let item_of_row_pg
    ( (id, subscription_id, item_s, prod_s, price_s),
      (scheme_s, meter_event_name, quantity, created_at, updated_at) ) =
  match
    ( Ids.Subscription_item_id.of_string item_s,
      Ids.Product_id.of_string prod_s,
      Ids.Price_id.of_string price_s,
      Subscription.billing_scheme_of_string scheme_s )
  with
  | ( Ok stripe_item_id,
      Ok stripe_product_id,
      Ok stripe_price_id,
      Some billing_scheme ) ->
      Some
        {
          Subscription.id;
          subscription_id;
          stripe_item_id;
          stripe_product_id;
          stripe_price_id;
          billing_scheme;
          meter_event_name;
          quantity;
          created_at;
          updated_at;
        }
  | _ -> None

let item_of_row_sqlite
    ( (id, subscription_id, item_s, prod_s, price_s),
      (scheme_s, meter_event_name, quantity, created_s, updated_s) ) =
  match (ptime_of_string created_s, ptime_of_string updated_s) with
  | Some created_at, Some updated_at ->
      item_of_row_pg
        ( (id, subscription_id, item_s, prod_s, price_s),
          (scheme_s, meter_event_name, quantity, created_at, updated_at) )
  | _ -> None

let sub_of_row_pg ~items
    ( (id, customer_id, subscription_name, sub_id_s, status_s, primary_price_s),
      ( quantity,
        currency_s,
        trial_ends_at,
        current_period_start,
        current_period_end,
        cancel_at_period_end ),
      ( ends_at,
        canceled_at,
        latest_invoice_s,
        stripe_synced_at,
        created_at,
        updated_at ) ) =
  match
    ( Ids.Subscription_id.of_string sub_id_s,
      Subscription.status_of_string status_s,
      parse_opt_result Ids.Price_id.of_string primary_price_s,
      Money.Currency.of_string currency_s,
      parse_opt_result Ids.Invoice_id.of_string latest_invoice_s )
  with
  | ( Ok stripe_subscription_id,
      Some stripe_status,
      Some primary_price_id,
      Ok currency,
      Some latest_invoice_id ) ->
      Some
        {
          Subscription.id;
          customer_id;
          subscription_name;
          stripe_subscription_id;
          stripe_status;
          primary_price_id;
          quantity;
          currency;
          trial_ends_at;
          current_period_start;
          current_period_end;
          cancel_at_period_end;
          ends_at;
          canceled_at;
          latest_invoice_id;
          stripe_synced_at;
          created_at;
          updated_at;
          items;
        }
  | _ -> None

let sub_of_row_sqlite ~items
    ( (id, customer_id, subscription_name, sub_id_s, status_s, primary_price_s),
      ( quantity,
        currency_s,
        trial_s,
        period_start_s,
        period_end_s,
        cancel_at_period_end ),
      (ends_s, canceled_s, latest_invoice_s, synced_s, created_s, updated_s) ) =
  match
    ( parse_opt_option ptime_of_string trial_s,
      parse_opt_option ptime_of_string period_start_s,
      parse_opt_option ptime_of_string period_end_s,
      parse_opt_option ptime_of_string ends_s,
      parse_opt_option ptime_of_string canceled_s,
      ptime_of_string synced_s,
      ptime_of_string created_s,
      ptime_of_string updated_s )
  with
  | ( Some trial_ends_at,
      Some current_period_start,
      Some current_period_end,
      Some ends_at,
      Some canceled_at,
      Some stripe_synced_at,
      Some created_at,
      Some updated_at ) ->
      sub_of_row_pg ~items
        ( ( id,
            customer_id,
            subscription_name,
            sub_id_s,
            status_s,
            primary_price_s ),
          ( quantity,
            currency_s,
            trial_ends_at,
            current_period_start,
            current_period_end,
            bool_of_sqlite cancel_at_period_end ),
          ( ends_at,
            canceled_at,
            latest_invoice_s,
            stripe_synced_at,
            created_at,
            updated_at ) )
  | _ -> None

let upsert_sub_pg_req =
  Caqti_request.Infix.(
    (sub_row_pg ->? sub_row_pg)
    @@ "INSERT INTO billing_subscriptions (id, customer_id, subscription_name, \
        stripe_subscription_id, stripe_status, primary_price_id, quantity, \
        currency, trial_ends_at, current_period_start, current_period_end, \
        cancel_at_period_end, ends_at, canceled_at, latest_invoice_id, \
        stripe_synced_at, created_at, updated_at) VALUES (?::text::uuid, \
        ?::text::uuid, ?, ?, ?, ?, ?, ?, ?::timestamptz, ?::timestamptz, \
        ?::timestamptz, ?, ?::timestamptz, ?::timestamptz, ?, ?::timestamptz, \
        ?::timestamptz, ?::timestamptz) ON CONFLICT (stripe_subscription_id) \
        DO UPDATE SET subscription_name = EXCLUDED.subscription_name, \
        stripe_status = EXCLUDED.stripe_status, primary_price_id = \
        EXCLUDED.primary_price_id, quantity = EXCLUDED.quantity, currency = \
        EXCLUDED.currency, trial_ends_at = EXCLUDED.trial_ends_at, \
        current_period_start = EXCLUDED.current_period_start, \
        current_period_end = EXCLUDED.current_period_end, cancel_at_period_end \
        = EXCLUDED.cancel_at_period_end, ends_at = EXCLUDED.ends_at, \
        canceled_at = EXCLUDED.canceled_at, latest_invoice_id = \
        EXCLUDED.latest_invoice_id, stripe_synced_at = \
        EXCLUDED.stripe_synced_at, updated_at = EXCLUDED.updated_at WHERE \
        billing_subscriptions.stripe_synced_at <= EXCLUDED.stripe_synced_at \
        AND billing_subscriptions.stripe_status NOT IN ('canceled', \
        'incomplete_expired') RETURNING " ^ sub_cols_pg)

let upsert_sub_sqlite_req =
  Caqti_request.Infix.(
    (sub_row_sqlite ->? sub_row_sqlite)
    @@ "INSERT INTO billing_subscriptions (id, customer_id, subscription_name, \
        stripe_subscription_id, stripe_status, primary_price_id, quantity, \
        currency, trial_ends_at, current_period_start, current_period_end, \
        cancel_at_period_end, ends_at, canceled_at, latest_invoice_id, \
        stripe_synced_at, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?, ?, \
        ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?) ON CONFLICT (stripe_subscription_id) \
        DO UPDATE SET subscription_name = EXCLUDED.subscription_name, \
        stripe_status = EXCLUDED.stripe_status, primary_price_id = \
        EXCLUDED.primary_price_id, quantity = EXCLUDED.quantity, currency = \
        EXCLUDED.currency, trial_ends_at = EXCLUDED.trial_ends_at, \
        current_period_start = EXCLUDED.current_period_start, \
        current_period_end = EXCLUDED.current_period_end, cancel_at_period_end \
        = EXCLUDED.cancel_at_period_end, ends_at = EXCLUDED.ends_at, \
        canceled_at = EXCLUDED.canceled_at, latest_invoice_id = \
        EXCLUDED.latest_invoice_id, stripe_synced_at = \
        EXCLUDED.stripe_synced_at, updated_at = EXCLUDED.updated_at WHERE \
        billing_subscriptions.stripe_synced_at <= EXCLUDED.stripe_synced_at \
        AND billing_subscriptions.stripe_status NOT IN ('canceled', \
        'incomplete_expired') RETURNING " ^ sub_cols_sqlite)

let delete_sub_items_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->. Caqti_type.unit)
    @@ "DELETE FROM billing_subscription_items WHERE subscription_id = \
        ?::text::uuid")

let delete_sub_items_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->. Caqti_type.unit)
    @@ "DELETE FROM billing_subscription_items WHERE subscription_id = ?")

let insert_sub_item_pg_req =
  Caqti_request.Infix.(
    (item_row_pg ->. Caqti_type.unit)
    @@ "INSERT INTO billing_subscription_items (id, subscription_id, \
        stripe_item_id, stripe_product_id, stripe_price_id, billing_scheme, \
        meter_event_name, quantity, created_at, updated_at) VALUES \
        (?::text::uuid, ?::text::uuid, ?, ?, ?, ?, ?, ?, ?::timestamptz, \
        ?::timestamptz)")

let insert_sub_item_sqlite_req =
  Caqti_request.Infix.(
    (item_row_sqlite ->. Caqti_type.unit)
    @@ "INSERT INTO billing_subscription_items (id, subscription_id, \
        stripe_item_id, stripe_product_id, stripe_price_id, billing_scheme, \
        meter_event_name, quantity, created_at, updated_at) VALUES (?, ?, ?, \
        ?, ?, ?, ?, ?, ?, ?)")

let list_sub_items_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->* item_row_pg)
    @@ "SELECT " ^ item_cols_pg
    ^ " FROM billing_subscription_items WHERE subscription_id = ?::text::uuid \
       ORDER BY created_at ASC, stripe_item_id ASC")

let list_sub_items_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->* item_row_sqlite)
    @@ "SELECT " ^ item_cols_sqlite
    ^ " FROM billing_subscription_items WHERE subscription_id = ? ORDER BY \
       created_at ASC, stripe_item_id ASC")

let find_sub_by_stripe_id_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? sub_row_pg)
    @@ "SELECT " ^ sub_cols_pg
    ^ " FROM billing_subscriptions WHERE stripe_subscription_id = ?")

let find_sub_by_stripe_id_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? sub_row_sqlite)
    @@ "SELECT " ^ sub_cols_sqlite
    ^ " FROM billing_subscriptions WHERE stripe_subscription_id = ?")

let list_sub_items_for_customer_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->* item_row_pg)
    @@ "SELECT i.id::text, i.subscription_id::text, i.stripe_item_id, \
        i.stripe_product_id, i.stripe_price_id, i.billing_scheme, \
        i.meter_event_name, i.quantity, i.created_at, i.updated_at FROM \
        billing_subscription_items i INNER JOIN billing_subscriptions s ON \
        s.id = i.subscription_id WHERE s.customer_id = ?::text::uuid ORDER BY \
        i.created_at ASC, i.stripe_item_id ASC")

let list_sub_items_for_customer_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->* item_row_sqlite)
    @@ "SELECT i.id, i.subscription_id, i.stripe_item_id, i.stripe_product_id, \
        i.stripe_price_id, i.billing_scheme, i.meter_event_name, i.quantity, \
        i.created_at, i.updated_at FROM billing_subscription_items i INNER \
        JOIN billing_subscriptions s ON s.id = i.subscription_id WHERE \
        s.customer_id = ? ORDER BY i.created_at ASC, i.stripe_item_id ASC")

let find_sub_for_customer_slot_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->? sub_row_pg)
    @@ "SELECT " ^ sub_cols_pg
    ^ " FROM billing_subscriptions WHERE customer_id = ?::text::uuid AND \
       subscription_name = ? ORDER BY created_at DESC LIMIT 1")

let find_sub_for_customer_slot_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->? sub_row_sqlite)
    @@ "SELECT " ^ sub_cols_sqlite
    ^ " FROM billing_subscriptions WHERE customer_id = ? AND subscription_name \
       = ? ORDER BY created_at DESC LIMIT 1")

let list_subs_for_customer_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->* sub_row_pg)
    @@ "SELECT " ^ sub_cols_pg
    ^ " FROM billing_subscriptions WHERE customer_id = ?::text::uuid ORDER BY \
       created_at DESC")

let list_subs_for_customer_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->* sub_row_sqlite)
    @@ "SELECT " ^ sub_cols_sqlite
    ^ " FROM billing_subscriptions WHERE customer_id = ? ORDER BY created_at \
       DESC")

let list_items_tx tx ~subscription_id =
  if is_pg_tx tx then
    Camavel_db.Query.collect_list ~name:"facture.list_sub_items" tx
      list_sub_items_pg_req subscription_id
    |> List.filter_map item_of_row_pg
  else
    Camavel_db.Query.collect_list ~name:"facture.list_sub_items" tx
      list_sub_items_sqlite_req subscription_id
    |> List.filter_map item_of_row_sqlite

(* A metered item can arrive without its event name when Stripe did not return
   the meter. Keep the name stored for the same price. Releases up to 0.3.1
   stored the meter ID there, which is not an event name. *)
let keep_meter_names tx ~subscription_id items =
  let unnamed (it : subscription_item_input) =
    it.billing_scheme = Subscription.Metered
    && Option.is_none it.meter_event_name
  in
  if not (List.exists unnamed items) then items
  else
    let stored = list_items_tx tx ~subscription_id in
    List.map
      (fun (it : subscription_item_input) ->
        if not (unnamed it) then it
        else
          let meter_event_name =
            List.find_map
              (fun (old : Subscription.item) ->
                match old.meter_event_name with
                | Some name
                  when Ids.Price_id.equal old.stripe_price_id it.stripe_price_id
                       && not (String.starts_with ~prefix:"mtr_" name) ->
                    Some name
                | _ -> None)
              stored
          in
          { it with meter_event_name })
      items

let list_items_pool pool ~subscription_id =
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.collect_list ~name:"facture.list_sub_items" pool
      list_sub_items_pg_req subscription_id
    |> List.filter_map item_of_row_pg
  else
    Camavel_db.Query.On_pool.collect_list ~name:"facture.list_sub_items" pool
      list_sub_items_sqlite_req subscription_id
    |> List.filter_map item_of_row_sqlite

let group_items_by_sub (items : Subscription.item list) =
  let tbl : (string, Subscription.item list) Hashtbl.t = Hashtbl.create 16 in
  List.iter
    (fun (it : Subscription.item) ->
      let prev =
        Option.value ~default:[] (Hashtbl.find_opt tbl it.subscription_id)
      in
      Hashtbl.replace tbl it.subscription_id (it :: prev))
    items;
  Hashtbl.filter_map_inplace (fun _ xs -> Some (List.rev xs)) tbl;
  tbl

let find_subscription_by_stripe_id_tx tx sid =
  let s = Ids.Subscription_id.to_string sid in
  let base_opt =
    if is_pg_tx tx then
      Camavel_db.Query.find_opt ~name:"facture.find_sub_by_stripe_id" tx
        find_sub_by_stripe_id_pg_req s
      |> fun opt -> Option.bind opt (sub_of_row_pg ~items:[])
    else
      Camavel_db.Query.find_opt ~name:"facture.find_sub_by_stripe_id" tx
        find_sub_by_stripe_id_sqlite_req s
      |> fun opt -> Option.bind opt (sub_of_row_sqlite ~items:[])
  in
  Option.map
    (fun (sub : Subscription.t) ->
      { sub with items = list_items_tx tx ~subscription_id:sub.id })
    base_opt

let upsert_subscription tx ~id ~customer_id ~subscription_name
    ~stripe_subscription_id ~stripe_status ?primary_price_id ?quantity ~currency
    ?trial_ends_at ?current_period_start ?current_period_end
    ~cancel_at_period_end ?ends_at ?canceled_at ?latest_invoice_id ~items ~now
    () =
  let sub_id_s = Ids.Subscription_id.to_string stripe_subscription_id in
  let status_s = Subscription.status_to_string stripe_status in
  let primary_price_s = Option.map Ids.Price_id.to_string primary_price_id in
  let curr_s = Money.Currency.to_string currency in
  let inv_s = Option.map Ids.Invoice_id.to_string latest_invoice_id in
  let stored_sub_opt =
    if is_pg_tx tx then
      Camavel_db.Query.find_opt ~name:"facture.upsert_subscription" tx
        upsert_sub_pg_req
        ( ( id,
            customer_id,
            subscription_name,
            sub_id_s,
            status_s,
            primary_price_s ),
          ( quantity,
            curr_s,
            trial_ends_at,
            current_period_start,
            current_period_end,
            cancel_at_period_end ),
          (ends_at, canceled_at, inv_s, now, now, now) )
      |> fun opt -> Option.bind opt (sub_of_row_pg ~items:[])
    else
      let now_s = rfc3339 now in
      Camavel_db.Query.find_opt ~name:"facture.upsert_subscription" tx
        upsert_sub_sqlite_req
        ( ( id,
            customer_id,
            subscription_name,
            sub_id_s,
            status_s,
            primary_price_s ),
          ( quantity,
            curr_s,
            Option.map rfc3339 trial_ends_at,
            Option.map rfc3339 current_period_start,
            Option.map rfc3339 current_period_end,
            bool_to_sqlite cancel_at_period_end ),
          ( Option.map rfc3339 ends_at,
            Option.map rfc3339 canceled_at,
            inv_s,
            now_s,
            now_s,
            now_s ) )
      |> fun opt -> Option.bind opt (sub_of_row_sqlite ~items:[])
  in
  match stored_sub_opt with
  | None -> (
      (* Row is newer or already terminal. Preserve
         its state and items monotonically instead of regressing. *)
      match find_subscription_by_stripe_id_tx tx stripe_subscription_id with
      | Some terminal -> terminal
      | None ->
          failwith
            "Camavel_facture.Store.upsert_subscription: invalid stored row")
  | Some stored_sub ->
      let items = keep_meter_names tx ~subscription_id:stored_sub.id items in
      (if is_pg_tx tx then (
         Camavel_db.Query.exec ~name:"facture.delete_sub_items" tx
           delete_sub_items_pg_req stored_sub.id;
         List.iter
           (fun (it : subscription_item_input) ->
             Camavel_db.Query.exec ~name:"facture.insert_sub_item" tx
               insert_sub_item_pg_req
               ( ( it.id,
                   stored_sub.id,
                   Ids.Subscription_item_id.to_string it.stripe_item_id,
                   Ids.Product_id.to_string it.stripe_product_id,
                   Ids.Price_id.to_string it.stripe_price_id ),
                 ( Subscription.billing_scheme_to_string it.billing_scheme,
                   it.meter_event_name,
                   it.quantity,
                   now,
                   now ) ))
           items)
       else
         let now_s = rfc3339 now in
         Camavel_db.Query.exec ~name:"facture.delete_sub_items" tx
           delete_sub_items_sqlite_req stored_sub.id;
         List.iter
           (fun (it : subscription_item_input) ->
             Camavel_db.Query.exec ~name:"facture.insert_sub_item" tx
               insert_sub_item_sqlite_req
               ( ( it.id,
                   stored_sub.id,
                   Ids.Subscription_item_id.to_string it.stripe_item_id,
                   Ids.Product_id.to_string it.stripe_product_id,
                   Ids.Price_id.to_string it.stripe_price_id ),
                 ( Subscription.billing_scheme_to_string it.billing_scheme,
                   it.meter_event_name,
                   it.quantity,
                   now_s,
                   now_s ) ))
           items);
      let loaded_items = list_items_tx tx ~subscription_id:stored_sub.id in
      { stored_sub with items = loaded_items }

let find_subscription_by_stripe_id pool sid =
  let s = Ids.Subscription_id.to_string sid in
  let base_opt =
    if is_pg_pool pool then
      Camavel_db.Query.On_pool.find_opt ~name:"facture.find_sub_by_stripe_id"
        pool find_sub_by_stripe_id_pg_req s
      |> fun opt -> Option.bind opt (sub_of_row_pg ~items:[])
    else
      Camavel_db.Query.On_pool.find_opt ~name:"facture.find_sub_by_stripe_id"
        pool find_sub_by_stripe_id_sqlite_req s
      |> fun opt -> Option.bind opt (sub_of_row_sqlite ~items:[])
  in
  Option.map
    (fun (sub : Subscription.t) ->
      { sub with items = list_items_pool pool ~subscription_id:sub.id })
    base_opt

let find_subscription_for_customer_slot_tx tx ~customer_id ~subscription_name =
  let base_opt =
    if is_pg_tx tx then
      Camavel_db.Query.find_opt ~name:"facture.find_sub_for_customer_slot" tx
        find_sub_for_customer_slot_pg_req
        (customer_id, subscription_name)
      |> fun opt -> Option.bind opt (sub_of_row_pg ~items:[])
    else
      Camavel_db.Query.find_opt ~name:"facture.find_sub_for_customer_slot" tx
        find_sub_for_customer_slot_sqlite_req
        (customer_id, subscription_name)
      |> fun opt -> Option.bind opt (sub_of_row_sqlite ~items:[])
  in
  Option.map
    (fun (sub : Subscription.t) ->
      { sub with items = list_items_tx tx ~subscription_id:sub.id })
    base_opt

let list_subscriptions_for_customer pool ~customer_id =
  let subs =
    if is_pg_pool pool then
      Camavel_db.Query.On_pool.collect_list
        ~name:"facture.list_subs_for_customer" pool
        list_subs_for_customer_pg_req customer_id
      |> List.filter_map (sub_of_row_pg ~items:[])
    else
      Camavel_db.Query.On_pool.collect_list
        ~name:"facture.list_subs_for_customer" pool
        list_subs_for_customer_sqlite_req customer_id
      |> List.filter_map (sub_of_row_sqlite ~items:[])
  in
  match subs with
  | [] -> []
  | _ ->
      let all_items =
        if is_pg_pool pool then
          Camavel_db.Query.On_pool.collect_list
            ~name:"facture.list_sub_items_for_customer" pool
            list_sub_items_for_customer_pg_req customer_id
          |> List.filter_map item_of_row_pg
        else
          Camavel_db.Query.On_pool.collect_list
            ~name:"facture.list_sub_items_for_customer" pool
            list_sub_items_for_customer_sqlite_req customer_id
          |> List.filter_map item_of_row_sqlite
      in
      let by_sub = group_items_by_sub all_items in
      List.map
        (fun (sub : Subscription.t) ->
          let items =
            Option.value ~default:[] (Hashtbl.find_opt by_sub sub.id)
          in
          { sub with items })
        subs

let list_subscriptions_for_customer_tx tx ~customer_id =
  let subs =
    if is_pg_tx tx then
      Camavel_db.Query.collect_list ~name:"facture.list_subs_for_customer" tx
        list_subs_for_customer_pg_req customer_id
      |> List.filter_map (sub_of_row_pg ~items:[])
    else
      Camavel_db.Query.collect_list ~name:"facture.list_subs_for_customer" tx
        list_subs_for_customer_sqlite_req customer_id
      |> List.filter_map (sub_of_row_sqlite ~items:[])
  in
  match subs with
  | [] -> []
  | _ ->
      let all_items =
        if is_pg_tx tx then
          Camavel_db.Query.collect_list
            ~name:"facture.list_sub_items_for_customer" tx
            list_sub_items_for_customer_pg_req customer_id
          |> List.filter_map item_of_row_pg
        else
          Camavel_db.Query.collect_list
            ~name:"facture.list_sub_items_for_customer" tx
            list_sub_items_for_customer_sqlite_req customer_id
          |> List.filter_map item_of_row_sqlite
      in
      let by_sub = group_items_by_sub all_items in
      List.map
        (fun (sub : Subscription.t) ->
          let items =
            Option.value ~default:[] (Hashtbl.find_opt by_sub sub.id)
          in
          { sub with items })
        subs

let list_subscriptions_for_owner pool owner =
  match find_customer_by_owner pool owner with
  | None -> []
  | Some cust -> list_subscriptions_for_customer pool ~customer_id:cust.id

(* === 3. billing_checkout_sessions === *)

let cs_cols_pg =
  "id::text, customer_id::text, user_id::text, mode, subscription_name, \
   client_reference_id, idempotency_key, request_fingerprint, \
   stripe_session_id, stripe_payment_intent_id, status, payment_status, \
   expected_amount_minor, currency, expires_at, completed_at, created_at, \
   updated_at"

let cs_cols_sqlite =
  "id, customer_id, user_id, mode, subscription_name, client_reference_id, \
   idempotency_key, request_fingerprint, stripe_session_id, \
   stripe_payment_intent_id, status, payment_status, expected_amount_minor, \
   currency, expires_at, completed_at, created_at, updated_at"

let cs_row_pg =
  Caqti_type.(
    t3
      (t6 string (option string) (option string) string (option string)
         (option string))
      (t6 string (option string) (option string) (option string) string string)
      (t6 (option int64) (option string) ptime (option ptime) ptime ptime))

let cs_row_sqlite =
  Caqti_type.(
    t3
      (t6 string (option string) (option string) string (option string)
         (option string))
      (t6 string (option string) (option string) (option string) string string)
      (t6 (option int64) (option string) string (option string) string string))

let checkout_of_row_pg
    ( ( id,
        customer_id,
        user_id_s,
        mode_s,
        subscription_name,
        client_reference_id ),
      ( idem_s,
        request_fingerprint,
        stripe_sess_s,
        stripe_pi_s,
        status_s,
        payment_status_s ),
      ( expected_amount_minor,
        currency_s,
        expires_at,
        completed_at,
        created_at,
        updated_at ) ) =
  match
    ( parse_opt_result Camavel_shared.Ids.User_id.of_string user_id_s,
      checkout_mode_of_string mode_s,
      Ids.Idempotency_key.of_string idem_s,
      parse_opt_result Ids.Checkout_session_id.of_string stripe_sess_s,
      parse_opt_result Ids.Payment_intent_id.of_string stripe_pi_s,
      checkout_status_of_string status_s,
      payment_status_of_string payment_status_s,
      parse_opt_result Money.Currency.of_string currency_s )
  with
  | ( Some user_id,
      Some mode,
      Ok idempotency_key,
      Some stripe_session_id,
      Some stripe_payment_intent_id,
      Some status,
      Some payment_status,
      Some currency ) ->
      Some
        {
          id;
          customer_id;
          user_id;
          mode;
          subscription_name;
          client_reference_id;
          idempotency_key;
          request_fingerprint;
          stripe_session_id;
          stripe_payment_intent_id;
          status;
          payment_status;
          expected_amount_minor;
          currency;
          expires_at;
          completed_at;
          created_at;
          updated_at;
        }
  | _ -> None

let checkout_of_row_sqlite
    ( ( id,
        customer_id,
        user_id_s,
        mode_s,
        subscription_name,
        client_reference_id ),
      ( idem_s,
        request_fingerprint,
        stripe_sess_s,
        stripe_pi_s,
        status_s,
        payment_status_s ),
      ( expected_amount_minor,
        currency_s,
        expires_s,
        completed_s,
        created_s,
        updated_s ) ) =
  match
    ( ptime_of_string expires_s,
      parse_opt_option ptime_of_string completed_s,
      ptime_of_string created_s,
      ptime_of_string updated_s )
  with
  | Some expires_at, Some completed_at, Some created_at, Some updated_at ->
      checkout_of_row_pg
        ( ( id,
            customer_id,
            user_id_s,
            mode_s,
            subscription_name,
            client_reference_id ),
          ( idem_s,
            request_fingerprint,
            stripe_sess_s,
            stripe_pi_s,
            status_s,
            payment_status_s ),
          ( expected_amount_minor,
            currency_s,
            expires_at,
            completed_at,
            created_at,
            updated_at ) )
  | _ -> None

let reserve_checkout_pg_req =
  Caqti_request.Infix.(
    (cs_row_pg ->! cs_row_pg)
    @@ "INSERT INTO billing_checkout_sessions (id, customer_id, user_id, mode, \
        subscription_name, client_reference_id, idempotency_key, \
        request_fingerprint, stripe_session_id, stripe_payment_intent_id, \
        status, payment_status, expected_amount_minor, currency, expires_at, \
        completed_at, created_at, updated_at) VALUES (?::text::uuid, \
        ?::text::uuid, ?::text::uuid, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, \
        ?::timestamptz, ?::timestamptz, ?::timestamptz, ?::timestamptz) \
        RETURNING " ^ cs_cols_pg)

let reserve_checkout_sqlite_req =
  Caqti_request.Infix.(
    (cs_row_sqlite ->! cs_row_sqlite)
    @@ "INSERT INTO billing_checkout_sessions (id, customer_id, user_id, mode, \
        subscription_name, client_reference_id, idempotency_key, \
        request_fingerprint, stripe_session_id, stripe_payment_intent_id, \
        status, payment_status, expected_amount_minor, currency, expires_at, \
        completed_at, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?, \
        ?, ?, ?, ?, ?, ?, ?, ?, ?, ?) RETURNING " ^ cs_cols_sqlite)

let find_active_checkout_for_customer_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(
      t2
        (t4 string string (option string) (option string))
        (t3 (option string) (option string) ptime))
    ->? cs_row_pg
    @@ "SELECT " ^ cs_cols_pg
    ^ " FROM billing_checkout_sessions WHERE customer_id = ?::text::uuid AND \
       mode = ? AND (?::text IS NULL OR subscription_name = ?) AND (?::text IS \
       NULL OR request_fingerprint = ?) AND status IN ('reserved', 'open') AND \
       expires_at > ?::timestamptz ORDER BY created_at DESC LIMIT 1")

let find_active_checkout_for_customer_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(
      t2
        (t4 string string (option string) (option string))
        (t3 (option string) (option string) string))
    ->? cs_row_sqlite
    @@ "SELECT " ^ cs_cols_sqlite
    ^ " FROM billing_checkout_sessions WHERE customer_id = ? AND mode = ? AND \
       (? IS NULL OR subscription_name = ?) AND (? IS NULL OR \
       request_fingerprint = ?) AND status IN ('reserved', 'open') AND \
       expires_at > ? ORDER BY created_at DESC LIMIT 1")

let list_lapsed_open_checkouts_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(t2 (t4 string string (option string) (option string)) ptime)
    ->* cs_row_pg
    @@ "SELECT " ^ cs_cols_pg
    ^ " FROM billing_checkout_sessions WHERE customer_id = ?::text::uuid AND \
       mode = ? AND (?::text IS NULL OR subscription_name = ?) AND status = \
       'open' AND stripe_session_id IS NOT NULL AND expires_at <= \
       ?::timestamptz ORDER BY created_at DESC")

let list_lapsed_open_checkouts_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t2 (t4 string string (option string) (option string)) string)
    ->* cs_row_sqlite
    @@ "SELECT " ^ cs_cols_sqlite
    ^ " FROM billing_checkout_sessions WHERE customer_id = ? AND mode = ? AND \
       (? IS NULL OR subscription_name = ?) AND status = 'open' AND \
       stripe_session_id IS NOT NULL AND expires_at <= ? ORDER BY created_at \
       DESC")

let find_latest_open_checkout_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string ptime) ->? cs_row_pg)
    @@ "SELECT " ^ cs_cols_pg
    ^ " FROM billing_checkout_sessions WHERE customer_id = ?::text::uuid AND \
       status IN ('reserved', 'open') AND expires_at > ?::timestamptz ORDER BY \
       created_at DESC LIMIT 1")

let find_latest_open_checkout_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->? cs_row_sqlite)
    @@ "SELECT " ^ cs_cols_sqlite
    ^ " FROM billing_checkout_sessions WHERE customer_id = ? AND status IN \
       ('reserved', 'open') AND expires_at > ? ORDER BY created_at DESC LIMIT \
       1")

let find_checkout_by_idempotency_key_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? cs_row_pg)
    @@ "SELECT " ^ cs_cols_pg
    ^ " FROM billing_checkout_sessions WHERE idempotency_key = ?")

let find_checkout_by_idempotency_key_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? cs_row_sqlite)
    @@ "SELECT " ^ cs_cols_sqlite
    ^ " FROM billing_checkout_sessions WHERE idempotency_key = ?")

let find_checkout_by_id_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? cs_row_pg)
    @@ "SELECT " ^ cs_cols_pg
    ^ " FROM billing_checkout_sessions WHERE id = ?::text::uuid")

let find_checkout_by_id_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? cs_row_sqlite)
    @@ "SELECT " ^ cs_cols_sqlite
    ^ " FROM billing_checkout_sessions WHERE id = ?")

let find_checkout_by_stripe_id_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? cs_row_pg)
    @@ "SELECT " ^ cs_cols_pg
    ^ " FROM billing_checkout_sessions WHERE stripe_session_id = ?")

let find_checkout_by_stripe_id_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? cs_row_sqlite)
    @@ "SELECT " ^ cs_cols_sqlite
    ^ " FROM billing_checkout_sessions WHERE stripe_session_id = ?")

let mark_checkout_open_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 string ptime string) ->? cs_row_pg)
    @@ "UPDATE billing_checkout_sessions SET stripe_session_id = \
        COALESCE(stripe_session_id, ?), status = 'open', updated_at = \
        ?::timestamptz WHERE id = ?::text::uuid AND status = 'reserved' \
        RETURNING " ^ cs_cols_pg)

let mark_checkout_open_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 string string string) ->? cs_row_sqlite)
    @@ "UPDATE billing_checkout_sessions SET stripe_session_id = \
        COALESCE(stripe_session_id, ?), status = 'open', updated_at = ? WHERE \
        id = ? AND status = 'reserved' RETURNING " ^ cs_cols_sqlite)

let mark_checkout_completed_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(t6 (option string) (option string) string ptime ptime string)
    ->! cs_row_pg
    @@ "UPDATE billing_checkout_sessions SET stripe_session_id = COALESCE(?, \
        stripe_session_id), stripe_payment_intent_id = COALESCE(?, \
        stripe_payment_intent_id), status = 'complete', payment_status = ?, \
        completed_at = COALESCE(completed_at, ?::timestamptz), updated_at = \
        ?::timestamptz WHERE id = ?::text::uuid RETURNING " ^ cs_cols_pg)

let mark_checkout_completed_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t6 (option string) (option string) string string string string)
    ->! cs_row_sqlite
    @@ "UPDATE billing_checkout_sessions SET stripe_session_id = COALESCE(?, \
        stripe_session_id), stripe_payment_intent_id = COALESCE(?, \
        stripe_payment_intent_id), status = 'complete', payment_status = ?, \
        completed_at = COALESCE(completed_at, ?), updated_at = ? WHERE id = ? \
        RETURNING " ^ cs_cols_sqlite)

let mark_checkout_status_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 string (option string) ptime string) ->. Caqti_type.unit)
    @@ "UPDATE billing_checkout_sessions SET status = ?, payment_status = \
        COALESCE(?, payment_status), updated_at = ?::timestamptz WHERE id = \
        ?::text::uuid AND status <> 'complete'")

let mark_checkout_status_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 string (option string) string string) ->. Caqti_type.unit)
    @@ "UPDATE billing_checkout_sessions SET status = ?, payment_status = \
        COALESCE(?, payment_status), updated_at = ? WHERE id = ? AND status <> \
        'complete'")

let reserve_checkout tx ~id ?customer_id ?user_id ~mode ?subscription_name
    ?client_reference_id ~idempotency_key ?request_fingerprint
    ?expected_amount_minor ?currency ~expires_at ~now () =
  let uid_s = Option.map Camavel_shared.Ids.User_id.to_string user_id in
  let mode_s = checkout_mode_to_string mode in
  let idem_s = Ids.Idempotency_key.to_string idempotency_key in
  let curr_s = Option.map Money.Currency.to_string currency in
  let row_opt =
    if is_pg_tx tx then
      Camavel_db.Query.find ~name:"facture.reserve_checkout" tx
        reserve_checkout_pg_req
        ( ( id,
            customer_id,
            uid_s,
            mode_s,
            subscription_name,
            client_reference_id ),
          (idem_s, request_fingerprint, None, None, "reserved", "unpaid"),
          (expected_amount_minor, curr_s, expires_at, None, now, now) )
      |> checkout_of_row_pg
    else
      let now_s = rfc3339 now in
      Camavel_db.Query.find ~name:"facture.reserve_checkout" tx
        reserve_checkout_sqlite_req
        ( ( id,
            customer_id,
            uid_s,
            mode_s,
            subscription_name,
            client_reference_id ),
          (idem_s, request_fingerprint, None, None, "reserved", "unpaid"),
          (expected_amount_minor, curr_s, rfc3339 expires_at, None, now_s, now_s)
        )
      |> checkout_of_row_sqlite
  in
  match row_opt with
  | Some cs -> cs
  | None ->
      failwith "Camavel_facture.Store.reserve_checkout: invalid stored row"

let find_active_checkout_for_customer_tx tx ~customer_id ~mode
    ?subscription_name ?request_fingerprint ~now () =
  let mode_s = checkout_mode_to_string mode in
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.find_active_checkout" tx
      find_active_checkout_for_customer_pg_req
      ( (customer_id, mode_s, subscription_name, subscription_name),
        (request_fingerprint, request_fingerprint, now) )
    |> fun opt -> Option.bind opt checkout_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.find_active_checkout" tx
      find_active_checkout_for_customer_sqlite_req
      ( (customer_id, mode_s, subscription_name, subscription_name),
        (request_fingerprint, request_fingerprint, rfc3339 now) )
    |> fun opt -> Option.bind opt checkout_of_row_sqlite

let list_lapsed_open_checkouts pool ~customer_id ~mode ?subscription_name ~now
    () =
  let key =
    ( customer_id,
      checkout_mode_to_string mode,
      subscription_name,
      subscription_name )
  in
  let name = "facture.list_lapsed_open_checkouts" in
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.collect_list ~name pool
      list_lapsed_open_checkouts_pg_req (key, now)
    |> List.filter_map checkout_of_row_pg
  else
    Camavel_db.Query.On_pool.collect_list ~name pool
      list_lapsed_open_checkouts_sqlite_req
      (key, rfc3339 now)
    |> List.filter_map checkout_of_row_sqlite

let find_latest_open_checkout_for_customer pool ~customer_id ~now =
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.find_opt ~name:"facture.find_latest_open_checkout"
      pool find_latest_open_checkout_pg_req (customer_id, now)
    |> fun opt -> Option.bind opt checkout_of_row_pg
  else
    Camavel_db.Query.On_pool.find_opt ~name:"facture.find_latest_open_checkout"
      pool find_latest_open_checkout_sqlite_req
      (customer_id, rfc3339 now)
    |> fun opt -> Option.bind opt checkout_of_row_sqlite

let find_checkout_by_idempotency_key_tx tx key =
  let s = Ids.Idempotency_key.to_string key in
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.find_checkout_by_idempotency_key"
      tx find_checkout_by_idempotency_key_pg_req s
    |> fun opt -> Option.bind opt checkout_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.find_checkout_by_idempotency_key"
      tx find_checkout_by_idempotency_key_sqlite_req s
    |> fun opt -> Option.bind opt checkout_of_row_sqlite

let find_checkout_by_id_tx tx id =
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.find_checkout_by_id" tx
      find_checkout_by_id_pg_req id
    |> fun opt -> Option.bind opt checkout_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.find_checkout_by_id" tx
      find_checkout_by_id_sqlite_req id
    |> fun opt -> Option.bind opt checkout_of_row_sqlite

let find_checkout_by_stripe_id pool csid =
  let s = Ids.Checkout_session_id.to_string csid in
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.find_opt ~name:"facture.find_checkout_by_stripe_id"
      pool find_checkout_by_stripe_id_pg_req s
    |> fun opt -> Option.bind opt checkout_of_row_pg
  else
    Camavel_db.Query.On_pool.find_opt ~name:"facture.find_checkout_by_stripe_id"
      pool find_checkout_by_stripe_id_sqlite_req s
    |> fun opt -> Option.bind opt checkout_of_row_sqlite

let find_checkout_by_stripe_id_tx tx csid =
  let s = Ids.Checkout_session_id.to_string csid in
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.find_checkout_by_stripe_id" tx
      find_checkout_by_stripe_id_pg_req s
    |> fun opt -> Option.bind opt checkout_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.find_checkout_by_stripe_id" tx
      find_checkout_by_stripe_id_sqlite_req s
    |> fun opt -> Option.bind opt checkout_of_row_sqlite

let mark_checkout_open tx ~id ~stripe_session_id ~now =
  let s = Ids.Checkout_session_id.to_string stripe_session_id in
  let opt =
    if is_pg_tx tx then
      Camavel_db.Query.find_opt ~name:"facture.mark_checkout_open" tx
        mark_checkout_open_pg_req (s, now, id)
      |> fun o -> Option.bind o checkout_of_row_pg
    else
      Camavel_db.Query.find_opt ~name:"facture.mark_checkout_open" tx
        mark_checkout_open_sqlite_req
        (s, rfc3339 now, id)
      |> fun o -> Option.bind o checkout_of_row_sqlite
  in
  match opt with
  | Some cs -> cs
  | None -> (
      match find_checkout_by_id_tx tx id with
      | Some existing -> existing
      | None -> failwith "Camavel_facture.Store.mark_checkout_open: missing row"
      )

let mark_checkout_completed tx ~id ?stripe_session_id ?stripe_payment_intent_id
    ~payment_status ~now () =
  let cs_s = Option.map Ids.Checkout_session_id.to_string stripe_session_id in
  let pi_s =
    Option.map Ids.Payment_intent_id.to_string stripe_payment_intent_id
  in
  let ps_s = payment_status_to_string payment_status in
  let opt =
    if is_pg_tx tx then
      Camavel_db.Query.find ~name:"facture.mark_checkout_completed" tx
        mark_checkout_completed_pg_req
        (cs_s, pi_s, ps_s, now, now, id)
      |> checkout_of_row_pg
    else
      let now_s = rfc3339 now in
      Camavel_db.Query.find ~name:"facture.mark_checkout_completed" tx
        mark_checkout_completed_sqlite_req
        (cs_s, pi_s, ps_s, now_s, now_s, id)
      |> checkout_of_row_sqlite
  in
  match opt with
  | Some cs -> cs
  | None ->
      failwith
        "Camavel_facture.Store.mark_checkout_completed: invalid stored row"

let mark_checkout_status tx ~id ~status ?payment_status ~now () =
  let st_s = checkout_status_to_string status in
  let ps_s = Option.map payment_status_to_string payment_status in
  if is_pg_tx tx then
    Camavel_db.Query.exec ~name:"facture.mark_checkout_status" tx
      mark_checkout_status_pg_req (st_s, ps_s, now, id)
  else
    Camavel_db.Query.exec ~name:"facture.mark_checkout_status" tx
      mark_checkout_status_sqlite_req
      (st_s, ps_s, rfc3339 now, id)

(* === 4. billing_invoices === *)

let inv_cols_pg =
  "id::text, customer_id::text, subscription_id::text, stripe_invoice_id, \
   stripe_payment_intent_id, number, status, currency, subtotal_minor, \
   tax_minor, total_minor, amount_due_minor, amount_paid_minor, period_start, \
   period_end, due_at, paid_at, created_at"

let inv_cols_sqlite =
  "id, customer_id, subscription_id, stripe_invoice_id, \
   stripe_payment_intent_id, number, status, currency, subtotal_minor, \
   tax_minor, total_minor, amount_due_minor, amount_paid_minor, period_start, \
   period_end, due_at, paid_at, created_at"

let inv_row_pg =
  Caqti_type.(
    t3
      (t6 string string (option string) string (option string) (option string))
      (t6 string string int64 int64 int64 int64)
      (t6 int64 (option ptime) (option ptime) (option ptime) (option ptime)
         ptime))

let inv_row_sqlite =
  Caqti_type.(
    t3
      (t6 string string (option string) string (option string) (option string))
      (t6 string string int64 int64 int64 int64)
      (t6 int64 (option string) (option string) (option string) (option string)
         string))

let invoice_of_row_pg
    ( (id, customer_id, subscription_id, inv_id_s, pi_id_s, number),
      ( status_s,
        currency_s,
        subtotal_minor,
        tax_minor,
        total_minor,
        amount_due_minor ),
      (amount_paid_minor, period_start, period_end, due_at, paid_at, created_at)
    ) =
  match
    ( Ids.Invoice_id.of_string inv_id_s,
      parse_opt_result Ids.Payment_intent_id.of_string pi_id_s,
      invoice_status_of_string status_s,
      Money.Currency.of_string currency_s )
  with
  | ( Ok stripe_invoice_id,
      Some stripe_payment_intent_id,
      Some status,
      Ok currency ) ->
      Some
        {
          id;
          customer_id;
          subscription_id;
          stripe_invoice_id;
          stripe_payment_intent_id;
          number;
          status;
          currency;
          subtotal_minor;
          tax_minor;
          total_minor;
          amount_due_minor;
          amount_paid_minor;
          period_start;
          period_end;
          due_at;
          paid_at;
          created_at;
        }
  | _ -> None

let invoice_of_row_sqlite
    ( (id, customer_id, subscription_id, inv_id_s, pi_id_s, number),
      ( status_s,
        currency_s,
        subtotal_minor,
        tax_minor,
        total_minor,
        amount_due_minor ),
      (amount_paid_minor, ps_s, pe_s, due_s, paid_s, created_s) ) =
  match
    ( parse_opt_option ptime_of_string ps_s,
      parse_opt_option ptime_of_string pe_s,
      parse_opt_option ptime_of_string due_s,
      parse_opt_option ptime_of_string paid_s,
      ptime_of_string created_s )
  with
  | ( Some period_start,
      Some period_end,
      Some due_at,
      Some paid_at,
      Some created_at ) ->
      invoice_of_row_pg
        ( (id, customer_id, subscription_id, inv_id_s, pi_id_s, number),
          ( status_s,
            currency_s,
            subtotal_minor,
            tax_minor,
            total_minor,
            amount_due_minor ),
          ( amount_paid_minor,
            period_start,
            period_end,
            due_at,
            paid_at,
            created_at ) )
  | _ -> None

let upsert_invoice_pg_req =
  Caqti_request.Infix.(
    (inv_row_pg ->? inv_row_pg)
    @@ "INSERT INTO billing_invoices (id, customer_id, subscription_id, \
        stripe_invoice_id, stripe_payment_intent_id, number, status, currency, \
        subtotal_minor, tax_minor, total_minor, amount_due_minor, \
        amount_paid_minor, period_start, period_end, due_at, paid_at, \
        created_at) VALUES (?::text::uuid, ?::text::uuid, ?::text::uuid, ?, ?, \
        ?, ?, ?, ?, ?, ?, ?, ?, ?::timestamptz, ?::timestamptz, \
        ?::timestamptz, ?::timestamptz, ?::timestamptz) ON CONFLICT \
        (stripe_invoice_id) DO UPDATE SET subscription_id = \
        COALESCE(EXCLUDED.subscription_id, billing_invoices.subscription_id), \
        stripe_payment_intent_id = COALESCE(EXCLUDED.stripe_payment_intent_id, \
        billing_invoices.stripe_payment_intent_id), number = \
        COALESCE(EXCLUDED.number, billing_invoices.number), status = \
        EXCLUDED.status, subtotal_minor = EXCLUDED.subtotal_minor, tax_minor = \
        EXCLUDED.tax_minor, total_minor = EXCLUDED.total_minor, \
        amount_due_minor = EXCLUDED.amount_due_minor, amount_paid_minor = \
        EXCLUDED.amount_paid_minor, period_start = EXCLUDED.period_start, \
        period_end = EXCLUDED.period_end, due_at = EXCLUDED.due_at, paid_at = \
        COALESCE(EXCLUDED.paid_at, billing_invoices.paid_at) WHERE \
        billing_invoices.status NOT IN ('paid', 'void') AND NOT \
        (billing_invoices.status = 'uncollectible' AND EXCLUDED.status IN \
        ('draft', 'open')) AND NOT (billing_invoices.status = 'open' AND \
        EXCLUDED.status = 'draft') RETURNING " ^ inv_cols_pg)

let upsert_invoice_sqlite_req =
  Caqti_request.Infix.(
    (inv_row_sqlite ->? inv_row_sqlite)
    @@ "INSERT INTO billing_invoices (id, customer_id, subscription_id, \
        stripe_invoice_id, stripe_payment_intent_id, number, status, currency, \
        subtotal_minor, tax_minor, total_minor, amount_due_minor, \
        amount_paid_minor, period_start, period_end, due_at, paid_at, \
        created_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, \
        ?) ON CONFLICT (stripe_invoice_id) DO UPDATE SET subscription_id = \
        COALESCE(EXCLUDED.subscription_id, billing_invoices.subscription_id), \
        stripe_payment_intent_id = COALESCE(EXCLUDED.stripe_payment_intent_id, \
        billing_invoices.stripe_payment_intent_id), number = \
        COALESCE(EXCLUDED.number, billing_invoices.number), status = \
        EXCLUDED.status, subtotal_minor = EXCLUDED.subtotal_minor, tax_minor = \
        EXCLUDED.tax_minor, total_minor = EXCLUDED.total_minor, \
        amount_due_minor = EXCLUDED.amount_due_minor, amount_paid_minor = \
        EXCLUDED.amount_paid_minor, period_start = EXCLUDED.period_start, \
        period_end = EXCLUDED.period_end, due_at = EXCLUDED.due_at, paid_at = \
        COALESCE(EXCLUDED.paid_at, billing_invoices.paid_at) WHERE \
        billing_invoices.status NOT IN ('paid', 'void') AND NOT \
        (billing_invoices.status = 'uncollectible' AND EXCLUDED.status IN \
        ('draft', 'open')) AND NOT (billing_invoices.status = 'open' AND \
        EXCLUDED.status = 'draft') RETURNING " ^ inv_cols_sqlite)

let find_invoice_by_stripe_id_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? inv_row_pg)
    @@ "SELECT " ^ inv_cols_pg
    ^ " FROM billing_invoices WHERE stripe_invoice_id = ?")

let find_invoice_by_stripe_id_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? inv_row_sqlite)
    @@ "SELECT " ^ inv_cols_sqlite
    ^ " FROM billing_invoices WHERE stripe_invoice_id = ?")

let list_invoices_for_customer_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string int) ->* inv_row_pg)
    @@ "SELECT " ^ inv_cols_pg
    ^ " FROM billing_invoices WHERE customer_id = ?::text::uuid ORDER BY \
       created_at DESC LIMIT ?")

let list_invoices_for_customer_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string int) ->* inv_row_sqlite)
    @@ "SELECT " ^ inv_cols_sqlite
    ^ " FROM billing_invoices WHERE customer_id = ? ORDER BY created_at DESC \
       LIMIT ?")

let find_invoice_by_stripe_id_tx tx iid =
  let s = Ids.Invoice_id.to_string iid in
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.find_invoice_by_stripe_id" tx
      find_invoice_by_stripe_id_pg_req s
    |> fun opt -> Option.bind opt invoice_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.find_invoice_by_stripe_id" tx
      find_invoice_by_stripe_id_sqlite_req s
    |> fun opt -> Option.bind opt invoice_of_row_sqlite

let upsert_invoice tx ~id ~customer_id ?subscription_id ~stripe_invoice_id
    ?stripe_payment_intent_id ?number ~status ~currency ~subtotal_minor
    ~tax_minor ~total_minor ~amount_due_minor ~amount_paid_minor ?period_start
    ?period_end ?due_at ?paid_at ~created_at () =
  let inv_s = Ids.Invoice_id.to_string stripe_invoice_id in
  let pi_s =
    Option.map Ids.Payment_intent_id.to_string stripe_payment_intent_id
  in
  let st_s = invoice_status_to_string status in
  let curr_s = Money.Currency.to_string currency in
  let opt =
    if is_pg_tx tx then
      Camavel_db.Query.find_opt ~name:"facture.upsert_invoice" tx
        upsert_invoice_pg_req
        ( (id, customer_id, subscription_id, inv_s, pi_s, number),
          ( st_s,
            curr_s,
            subtotal_minor,
            tax_minor,
            total_minor,
            amount_due_minor ),
          ( amount_paid_minor,
            period_start,
            period_end,
            due_at,
            paid_at,
            created_at ) )
      |> fun o -> Option.bind o invoice_of_row_pg
    else
      Camavel_db.Query.find_opt ~name:"facture.upsert_invoice" tx
        upsert_invoice_sqlite_req
        ( (id, customer_id, subscription_id, inv_s, pi_s, number),
          ( st_s,
            curr_s,
            subtotal_minor,
            tax_minor,
            total_minor,
            amount_due_minor ),
          ( amount_paid_minor,
            Option.map rfc3339 period_start,
            Option.map rfc3339 period_end,
            Option.map rfc3339 due_at,
            Option.map rfc3339 paid_at,
            rfc3339 created_at ) )
      |> fun o -> Option.bind o invoice_of_row_sqlite
  in
  match opt with
  | Some inv -> inv
  | None -> (
      match find_invoice_by_stripe_id_tx tx stripe_invoice_id with
      | Some existing -> existing
      | None ->
          failwith "Camavel_facture.Store.upsert_invoice: invalid stored row")

let find_invoice_by_stripe_id pool iid =
  let s = Ids.Invoice_id.to_string iid in
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.find_opt ~name:"facture.find_invoice_by_stripe_id"
      pool find_invoice_by_stripe_id_pg_req s
    |> fun opt -> Option.bind opt invoice_of_row_pg
  else
    Camavel_db.Query.On_pool.find_opt ~name:"facture.find_invoice_by_stripe_id"
      pool find_invoice_by_stripe_id_sqlite_req s
    |> fun opt -> Option.bind opt invoice_of_row_sqlite

let list_invoices_for_customer pool ~customer_id ?(limit = 50) () =
  let limit = max 1 (min 500 limit) in
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.collect_list
      ~name:"facture.list_invoices_for_customer" pool
      list_invoices_for_customer_pg_req (customer_id, limit)
    |> List.filter_map invoice_of_row_pg
  else
    Camavel_db.Query.On_pool.collect_list
      ~name:"facture.list_invoices_for_customer" pool
      list_invoices_for_customer_sqlite_req (customer_id, limit)
    |> List.filter_map invoice_of_row_sqlite

let list_invoices_for_owner pool owner ?(limit = 50) () =
  match find_customer_by_owner pool owner with
  | None -> []
  | Some cust -> list_invoices_for_customer pool ~customer_id:cust.id ~limit ()

(* === 5. billing_webhook_events (PII-minimized, zero raw JSON column) === *)

type webhook_ledger_stats = {
  pending : int;
  processing : int;
  processed_since : int;
  ignored_since : int;
  failed_since : int;
  total : int;
}

let wh_cols =
  "id, stripe_event_id, event_type, api_version, livemode, stripe_object_id, \
   stripe_customer_id, status, job_id, attempts, failure_code, \
   stripe_created_at, received_at, processed_at"

let wh_row_pg =
  Caqti_type.(
    t3
      (t5 int64 string string (option string) bool)
      (t5 (option string) (option string) string (option int64) int)
      (t4 (option string) ptime ptime (option ptime)))

let wh_row_sqlite =
  Caqti_type.(
    t3
      (t5 int64 string string (option string) int)
      (t5 (option string) (option string) string (option int64) int)
      (t4 (option string) string string (option string)))

let webhook_of_row_pg
    ( (id, evt_id_s, event_type, api_version, livemode),
      (stripe_object_id, stripe_cust_s, status_s, job_id, attempts),
      (failure_code, stripe_created_at, received_at, processed_at) ) =
  match
    ( Ids.Event_id.of_string evt_id_s,
      parse_opt_result Ids.Customer_id.of_string stripe_cust_s,
      webhook_status_of_string status_s )
  with
  | Ok stripe_event_id, Some stripe_customer_id, Some status ->
      Some
        {
          id;
          stripe_event_id;
          event_type;
          api_version;
          livemode;
          stripe_object_id;
          stripe_customer_id;
          status;
          job_id;
          attempts;
          failure_code;
          stripe_created_at;
          received_at;
          processed_at;
        }
  | _ -> None

let webhook_of_row_sqlite
    ( (id, evt_id_s, event_type, api_version, livemode),
      (stripe_object_id, stripe_cust_s, status_s, job_id, attempts),
      (failure_code, stripe_created_s, received_s, processed_s) ) =
  match
    ( ptime_of_string stripe_created_s,
      ptime_of_string received_s,
      parse_opt_option ptime_of_string processed_s )
  with
  | Some stripe_created_at, Some received_at, Some processed_at ->
      webhook_of_row_pg
        ( (id, evt_id_s, event_type, api_version, bool_of_sqlite livemode),
          (stripe_object_id, stripe_cust_s, status_s, job_id, attempts),
          (failure_code, stripe_created_at, received_at, processed_at) )
  | _ -> None

let insert_webhook_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(
      t2
        (t4 string string (option string) bool)
        (t4 (option string) (option string) ptime ptime))
    ->? wh_row_pg
    @@ "INSERT INTO billing_webhook_events (stripe_event_id, event_type, \
        api_version, livemode, stripe_object_id, stripe_customer_id, status, \
        stripe_created_at, received_at) VALUES (?, ?, ?, ?, ?, ?, 'pending', \
        ?::timestamptz, ?::timestamptz) ON CONFLICT (stripe_event_id) DO \
        NOTHING RETURNING " ^ wh_cols)

let insert_webhook_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(
      t2
        (t4 string string (option string) int)
        (t4 (option string) (option string) string string))
    ->? wh_row_sqlite
    @@ "INSERT INTO billing_webhook_events (stripe_event_id, event_type, \
        api_version, livemode, stripe_object_id, stripe_customer_id, status, \
        stripe_created_at, received_at) VALUES (?, ?, ?, ?, ?, ?, 'pending', \
        ?, ?) ON CONFLICT (stripe_event_id) DO NOTHING RETURNING " ^ wh_cols)

let find_webhook_by_stripe_id_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? wh_row_pg)
    @@ "SELECT " ^ wh_cols
    ^ " FROM billing_webhook_events WHERE stripe_event_id = ?")

let find_webhook_by_stripe_id_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? wh_row_sqlite)
    @@ "SELECT " ^ wh_cols
    ^ " FROM billing_webhook_events WHERE stripe_event_id = ?")

let lock_webhook_by_id_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.int64 ->? wh_row_pg)
    @@ "SELECT " ^ wh_cols
    ^ " FROM billing_webhook_events WHERE id = ? FOR UPDATE")

let lock_webhook_by_id_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.int64 ->? wh_row_sqlite)
    @@ "SELECT " ^ wh_cols ^ " FROM billing_webhook_events WHERE id = ?")

let set_webhook_job_id_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 int64 int64) ->. Caqti_type.unit)
    @@ "UPDATE billing_webhook_events SET job_id = ? WHERE id = ?")

let job_exists_req =
  Caqti_request.Infix.(
    (Caqti_type.int64 ->? Caqti_type.int) @@ "SELECT 1 FROM jobs WHERE id = ?")

let mark_webhook_processing_req =
  Caqti_request.Infix.(
    (Caqti_type.int64 ->? Caqti_type.int64)
    @@ "UPDATE billing_webhook_events SET status = 'processing', attempts = \
        attempts + 1 WHERE id = ? AND status NOT IN ('processed', 'ignored') \
        RETURNING id")

let mark_webhook_processed_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 ptime int64) ->. Caqti_type.unit)
    @@ "UPDATE billing_webhook_events SET status = 'processed', failure_code = \
        NULL, processed_at = ?::timestamptz WHERE id = ?")

let mark_webhook_processed_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string int64) ->. Caqti_type.unit)
    @@ "UPDATE billing_webhook_events SET status = 'processed', failure_code = \
        NULL, processed_at = ? WHERE id = ?")

let mark_webhook_ignored_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 ptime int64) ->. Caqti_type.unit)
    @@ "UPDATE billing_webhook_events SET status = 'ignored', failure_code = \
        NULL, processed_at = ?::timestamptz WHERE id = ?")

let mark_webhook_ignored_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string int64) ->. Caqti_type.unit)
    @@ "UPDATE billing_webhook_events SET status = 'ignored', failure_code = \
        NULL, processed_at = ? WHERE id = ?")

let mark_webhook_failed_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 string ptime int64) ->. Caqti_type.unit)
    @@ "UPDATE billing_webhook_events SET status = 'failed', failure_code = ?, \
        processed_at = ?::timestamptz WHERE id = ? AND status NOT IN \
        ('processed', 'ignored')")

let mark_webhook_failed_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 string string int64) ->. Caqti_type.unit)
    @@ "UPDATE billing_webhook_events SET status = 'failed', failure_code = ?, \
        processed_at = ? WHERE id = ? AND status NOT IN ('processed', \
        'ignored')")

let has_prior_dunning_webhook_for_invoice_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->! Caqti_type.int64)
    @@ "SELECT COUNT(*) FROM billing_webhook_events WHERE stripe_object_id = ? \
        AND status = 'processed' AND event_type IN ('invoice.payment_failed', \
        'invoice.payment_action_required')")

let find_webhook_event_by_stripe_id pool eid =
  let s = Ids.Event_id.to_string eid in
  if is_pg_pool pool then
    Camavel_db.Query.On_pool.find_opt ~name:"facture.find_webhook_event" pool
      find_webhook_by_stripe_id_pg_req s
    |> fun opt -> Option.bind opt webhook_of_row_pg
  else
    Camavel_db.Query.On_pool.find_opt ~name:"facture.find_webhook_event" pool
      find_webhook_by_stripe_id_sqlite_req s
    |> fun opt -> Option.bind opt webhook_of_row_sqlite

let find_webhook_event_by_stripe_id_tx tx eid =
  let s = Ids.Event_id.to_string eid in
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.find_webhook_event" tx
      find_webhook_by_stripe_id_pg_req s
    |> fun opt -> Option.bind opt webhook_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.find_webhook_event" tx
      find_webhook_by_stripe_id_sqlite_req s
    |> fun opt -> Option.bind opt webhook_of_row_sqlite

let has_prior_dunning_webhook_for_invoice_tx tx invoice_id =
  let count =
    Camavel_db.Query.find ~name:"facture.has_prior_dunning_webhook_for_invoice"
      tx has_prior_dunning_webhook_for_invoice_req
      (Ids.Invoice_id.to_string invoice_id)
  in
  Int64.compare count 0L > 0

let record_webhook_event tx ~stripe_event_id ~event_type ?api_version ~livemode
    ?stripe_object_id ?stripe_customer_id ~stripe_created_at ~received_at () =
  let eid_s = Ids.Event_id.to_string stripe_event_id in
  let cid_s = Option.map Ids.Customer_id.to_string stripe_customer_id in
  let inserted =
    if is_pg_tx tx then
      Camavel_db.Query.find_opt ~name:"facture.insert_webhook_event" tx
        insert_webhook_pg_req
        ( (eid_s, event_type, api_version, livemode),
          (stripe_object_id, cid_s, stripe_created_at, received_at) )
      |> fun opt -> Option.bind opt webhook_of_row_pg
    else
      Camavel_db.Query.find_opt ~name:"facture.insert_webhook_event" tx
        insert_webhook_sqlite_req
        ( (eid_s, event_type, api_version, bool_to_sqlite livemode),
          ( stripe_object_id,
            cid_s,
            rfc3339 stripe_created_at,
            rfc3339 received_at ) )
      |> fun opt -> Option.bind opt webhook_of_row_sqlite
  in
  match inserted with
  | Some evt -> `Recorded evt
  | None -> (
      match find_webhook_event_by_stripe_id_tx tx stripe_event_id with
      | Some existing -> `Duplicate existing
      | None ->
          failwith
            "Camavel_facture.Store.record_webhook_event: conflict row missing")

let lock_webhook_event_by_id_tx tx ~id =
  if is_pg_tx tx then
    Camavel_db.Query.find_opt ~name:"facture.lock_webhook_event_by_id" tx
      lock_webhook_by_id_pg_req id
    |> fun opt -> Option.bind opt webhook_of_row_pg
  else
    Camavel_db.Query.find_opt ~name:"facture.lock_webhook_event_by_id" tx
      lock_webhook_by_id_sqlite_req id
    |> fun opt -> Option.bind opt webhook_of_row_sqlite

let set_webhook_job_id tx ~id ~job_id =
  Camavel_db.Query.exec ~name:"facture.set_webhook_job_id" tx
    set_webhook_job_id_req (job_id, id)

let job_exists tx ~job_id =
  Option.is_some
    (Camavel_db.Query.find_opt ~name:"facture.job_exists" tx job_exists_req
       job_id)

let mark_webhook_processing tx ~id =
  Option.is_some
    (Camavel_db.Query.find_opt ~name:"facture.mark_webhook_processing" tx
       mark_webhook_processing_req id)

let mark_webhook_processed tx ~id ~now =
  if is_pg_tx tx then
    Camavel_db.Query.exec ~name:"facture.mark_webhook_processed" tx
      mark_webhook_processed_pg_req (now, id)
  else
    Camavel_db.Query.exec ~name:"facture.mark_webhook_processed" tx
      mark_webhook_processed_sqlite_req
      (rfc3339 now, id)

let mark_webhook_ignored tx ~id ~now =
  if is_pg_tx tx then
    Camavel_db.Query.exec ~name:"facture.mark_webhook_ignored" tx
      mark_webhook_ignored_pg_req (now, id)
  else
    Camavel_db.Query.exec ~name:"facture.mark_webhook_ignored" tx
      mark_webhook_ignored_sqlite_req
      (rfc3339 now, id)

let mark_webhook_failed tx ~id ~failure_code ~now =
  if is_pg_tx tx then
    Camavel_db.Query.exec ~name:"facture.mark_webhook_failed" tx
      mark_webhook_failed_pg_req (failure_code, now, id)
  else
    Camavel_db.Query.exec ~name:"facture.mark_webhook_failed" tx
      mark_webhook_failed_sqlite_req
      (failure_code, rfc3339 now, id)

let webhook_stats_row = Caqti_type.(t6 int64 int64 int64 int64 int64 int64)

let webhook_ledger_stats_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 ptime ptime ptime) ->! webhook_stats_row)
    @@ "SELECT COALESCE(SUM(CASE WHEN status = 'pending' THEN 1 ELSE 0 END), \
        0), COALESCE(SUM(CASE WHEN status = 'processing' THEN 1 ELSE 0 END), \
        0), COALESCE(SUM(CASE WHEN status = 'processed' AND \
        COALESCE(processed_at, received_at) >= ?::timestamptz THEN 1 ELSE 0 \
        END), 0), COALESCE(SUM(CASE WHEN status = 'ignored' AND \
        COALESCE(processed_at, received_at) >= ?::timestamptz THEN 1 ELSE 0 \
        END), 0), COALESCE(SUM(CASE WHEN status = 'failed' AND \
        COALESCE(processed_at, received_at) >= ?::timestamptz THEN 1 ELSE 0 \
        END), 0), COUNT(*) FROM billing_webhook_events")

let webhook_ledger_stats_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 string string string) ->! webhook_stats_row)
    @@ "SELECT COALESCE(SUM(CASE WHEN status = 'pending' THEN 1 ELSE 0 END), \
        0), COALESCE(SUM(CASE WHEN status = 'processing' THEN 1 ELSE 0 END), \
        0), COALESCE(SUM(CASE WHEN status = 'processed' AND \
        COALESCE(processed_at, received_at) >= ? THEN 1 ELSE 0 END), 0), \
        COALESCE(SUM(CASE WHEN status = 'ignored' AND COALESCE(processed_at, \
        received_at) >= ? THEN 1 ELSE 0 END), 0), COALESCE(SUM(CASE WHEN \
        status = 'failed' AND COALESCE(processed_at, received_at) >= ? THEN 1 \
        ELSE 0 END), 0), COUNT(*) FROM billing_webhook_events")

let webhook_ledger_stats pool ~since =
  let pending, processing, processed_since, ignored_since, failed_since, total =
    if is_pg_pool pool then
      Camavel_db.Query.On_pool.find ~name:"facture.webhook_ledger_stats" pool
        webhook_ledger_stats_pg_req (since, since, since)
    else
      let since_s = rfc3339 since in
      Camavel_db.Query.On_pool.find ~name:"facture.webhook_ledger_stats" pool
        webhook_ledger_stats_sqlite_req
        (since_s, since_s, since_s)
  in
  {
    pending = Int64.to_int pending;
    processing = Int64.to_int processing;
    processed_since = Int64.to_int processed_since;
    ignored_since = Int64.to_int ignored_since;
    failed_since = Int64.to_int failed_since;
    total = Int64.to_int total;
  }

(* === 6. Retention pruning === *)

let retention_cutoff ~now ~retention_days =
  if retention_days < 1 || retention_days > 36_500 then None
  else
    let secs = retention_days * 86_400 in
    Ptime.sub_span now (Ptime.Span.of_int_s secs)

let webhook_prune_predicate cutoff =
  " FROM billing_webhook_events WHERE status IN ('processed', 'ignored') AND \
   COALESCE(processed_at, received_at) < " ^ cutoff

let checkout_prune_predicate cutoff =
  " FROM billing_checkout_sessions WHERE status IN ('reserved', 'open', \
   'expired', 'failed') AND payment_status = 'unpaid' AND expires_at < "
  ^ cutoff

let count_prunable_webhooks_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.ptime ->! Caqti_type.int64)
    @@ "SELECT COUNT(*)"
    ^ webhook_prune_predicate "?::timestamptz")

let count_prunable_webhooks_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->! Caqti_type.int64)
    @@ "SELECT COUNT(*)"
    ^ webhook_prune_predicate "?")

let prune_webhooks_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.ptime ->* Caqti_type.int64)
    @@ "DELETE"
    ^ webhook_prune_predicate "?::timestamptz"
    ^ " RETURNING id")

let prune_webhooks_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->* Caqti_type.int64)
    @@ "DELETE"
    ^ webhook_prune_predicate "?"
    ^ " RETURNING id")

let count_prunable_checkouts_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.ptime ->! Caqti_type.int64)
    @@ "SELECT COUNT(*)"
    ^ checkout_prune_predicate "?::timestamptz")

let count_prunable_checkouts_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->! Caqti_type.int64)
    @@ "SELECT COUNT(*)"
    ^ checkout_prune_predicate "?")

let prune_checkouts_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.ptime ->* Caqti_type.string)
    @@ "DELETE"
    ^ checkout_prune_predicate "?::timestamptz"
    ^ " RETURNING id::text")

let prune_checkouts_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->* Caqti_type.string)
    @@ "DELETE"
    ^ checkout_prune_predicate "?"
    ^ " RETURNING id")

let count_prunable_webhook_events pool ~cutoff =
  Int64.to_int
    (if is_pg_pool pool then
       Camavel_db.Query.On_pool.find ~name:"facture.count_prunable_webhooks"
         pool count_prunable_webhooks_pg_req cutoff
     else
       Camavel_db.Query.On_pool.find ~name:"facture.count_prunable_webhooks"
         pool count_prunable_webhooks_sqlite_req (rfc3339 cutoff))

let prune_webhook_events_tx tx ~cutoff =
  if is_pg_tx tx then
    Camavel_db.Query.count_rows ~name:"facture.prune_webhook_events" tx
      prune_webhooks_pg_req cutoff
  else
    Camavel_db.Query.count_rows ~name:"facture.prune_webhook_events" tx
      prune_webhooks_sqlite_req (rfc3339 cutoff)

let count_prunable_expired_checkouts pool ~cutoff =
  Int64.to_int
    (if is_pg_pool pool then
       Camavel_db.Query.On_pool.find ~name:"facture.count_prunable_checkouts"
         pool count_prunable_checkouts_pg_req cutoff
     else
       Camavel_db.Query.On_pool.find ~name:"facture.count_prunable_checkouts"
         pool count_prunable_checkouts_sqlite_req (rfc3339 cutoff))

let prune_expired_checkouts_tx tx ~cutoff =
  if is_pg_tx tx then
    Camavel_db.Query.count_rows ~name:"facture.prune_expired_checkouts" tx
      prune_checkouts_pg_req cutoff
  else
    Camavel_db.Query.count_rows ~name:"facture.prune_expired_checkouts" tx
      prune_checkouts_sqlite_req (rfc3339 cutoff)

let ensure_registered () =
  let module_path = "packages/camavel_facture/store.ml" in
  let reg dialects name req =
    ignore (Camavel_db.Query_registry.register ~dialects ~name ~module_path req)
  in
  reg `Postgres_only "Camavel_facture.Store.upsert_customer_pg"
    upsert_customer_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.upsert_customer_sqlite"
    upsert_customer_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.find_customer_by_owner_pg"
    find_customer_by_owner_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.find_customer_by_owner_sqlite"
    find_customer_by_owner_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.find_customer_by_id_pg"
    find_customer_by_id_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.find_customer_by_id_sqlite"
    find_customer_by_id_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.find_customer_by_stripe_id_pg"
    find_customer_by_stripe_id_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.find_customer_by_stripe_id_sqlite"
    find_customer_by_stripe_id_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.lock_customer_by_owner_pg"
    lock_customer_by_owner_pg_req;
  reg `Postgres_only "Camavel_facture.Store.lock_customer_by_stripe_id_pg"
    lock_customer_by_stripe_id_pg_req;
  reg `Postgres_only "Camavel_facture.Store.set_customer_trial_ends_at_pg"
    set_customer_trial_ends_at_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.set_customer_trial_ends_at_sqlite"
    set_customer_trial_ends_at_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.unlink_billable_pg"
    unlink_billable_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.unlink_billable_sqlite"
    unlink_billable_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.unlink_checkouts_by_customer_pg"
    unlink_checkouts_by_customer_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.unlink_checkouts_by_customer_sqlite"
    unlink_checkouts_by_customer_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.unlink_checkouts_by_user_pg"
    unlink_checkouts_by_user_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.unlink_checkouts_by_user_sqlite"
    unlink_checkouts_by_user_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.upsert_subscription_pg"
    upsert_sub_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.upsert_subscription_sqlite"
    upsert_sub_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.delete_sub_items_pg"
    delete_sub_items_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.delete_sub_items_sqlite"
    delete_sub_items_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.insert_sub_item_pg"
    insert_sub_item_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.insert_sub_item_sqlite"
    insert_sub_item_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.list_sub_items_pg"
    list_sub_items_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.list_sub_items_sqlite"
    list_sub_items_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.find_sub_by_stripe_id_pg"
    find_sub_by_stripe_id_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.find_sub_by_stripe_id_sqlite"
    find_sub_by_stripe_id_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.list_sub_items_for_customer_pg"
    list_sub_items_for_customer_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.list_sub_items_for_customer_sqlite"
    list_sub_items_for_customer_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.find_sub_for_customer_slot_pg"
    find_sub_for_customer_slot_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.find_sub_for_customer_slot_sqlite"
    find_sub_for_customer_slot_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.list_subs_for_customer_pg"
    list_subs_for_customer_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.list_subs_for_customer_sqlite"
    list_subs_for_customer_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.reserve_checkout_pg"
    reserve_checkout_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.reserve_checkout_sqlite"
    reserve_checkout_sqlite_req;
  reg `Postgres_only
    "Camavel_facture.Store.find_active_checkout_for_customer_pg"
    find_active_checkout_for_customer_pg_req;
  reg `Sqlite_only
    "Camavel_facture.Store.find_active_checkout_for_customer_sqlite"
    find_active_checkout_for_customer_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.find_latest_open_checkout_pg"
    find_latest_open_checkout_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.find_latest_open_checkout_sqlite"
    find_latest_open_checkout_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.find_checkout_by_idempotency_key_pg"
    find_checkout_by_idempotency_key_pg_req;
  reg `Sqlite_only
    "Camavel_facture.Store.find_checkout_by_idempotency_key_sqlite"
    find_checkout_by_idempotency_key_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.find_checkout_by_id_pg"
    find_checkout_by_id_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.find_checkout_by_id_sqlite"
    find_checkout_by_id_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.find_checkout_by_stripe_id_pg"
    find_checkout_by_stripe_id_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.find_checkout_by_stripe_id_sqlite"
    find_checkout_by_stripe_id_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.mark_checkout_open_pg"
    mark_checkout_open_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.mark_checkout_open_sqlite"
    mark_checkout_open_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.mark_checkout_completed_pg"
    mark_checkout_completed_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.mark_checkout_completed_sqlite"
    mark_checkout_completed_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.mark_checkout_status_pg"
    mark_checkout_status_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.mark_checkout_status_sqlite"
    mark_checkout_status_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.upsert_invoice_pg"
    upsert_invoice_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.upsert_invoice_sqlite"
    upsert_invoice_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.find_invoice_by_stripe_id_pg"
    find_invoice_by_stripe_id_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.find_invoice_by_stripe_id_sqlite"
    find_invoice_by_stripe_id_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.list_invoices_for_customer_pg"
    list_invoices_for_customer_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.list_invoices_for_customer_sqlite"
    list_invoices_for_customer_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.insert_webhook_pg"
    insert_webhook_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.insert_webhook_sqlite"
    insert_webhook_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.find_webhook_by_stripe_id_pg"
    find_webhook_by_stripe_id_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.find_webhook_by_stripe_id_sqlite"
    find_webhook_by_stripe_id_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.lock_webhook_by_id_pg"
    lock_webhook_by_id_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.lock_webhook_by_id_sqlite"
    lock_webhook_by_id_sqlite_req;
  reg `Both "Camavel_facture.Store.set_webhook_job_id" set_webhook_job_id_req;
  reg `Both "Camavel_facture.Store.job_exists" job_exists_req;
  reg `Postgres_only "Camavel_facture.Store.list_lapsed_open_checkouts_pg"
    list_lapsed_open_checkouts_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.list_lapsed_open_checkouts_sqlite"
    list_lapsed_open_checkouts_sqlite_req;
  reg `Both "Camavel_facture.Store.mark_webhook_processing"
    mark_webhook_processing_req;
  reg `Postgres_only "Camavel_facture.Store.mark_webhook_processed_pg"
    mark_webhook_processed_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.mark_webhook_processed_sqlite"
    mark_webhook_processed_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.mark_webhook_ignored_pg"
    mark_webhook_ignored_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.mark_webhook_ignored_sqlite"
    mark_webhook_ignored_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.mark_webhook_failed_pg"
    mark_webhook_failed_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.mark_webhook_failed_sqlite"
    mark_webhook_failed_sqlite_req;
  reg `Both "Camavel_facture.Store.has_prior_dunning_webhook_for_invoice"
    has_prior_dunning_webhook_for_invoice_req;
  reg `Postgres_only "Camavel_facture.Store.webhook_ledger_stats_pg"
    webhook_ledger_stats_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.webhook_ledger_stats_sqlite"
    webhook_ledger_stats_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.count_prunable_webhooks_pg"
    count_prunable_webhooks_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.count_prunable_webhooks_sqlite"
    count_prunable_webhooks_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.prune_webhooks_pg"
    prune_webhooks_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.prune_webhooks_sqlite"
    prune_webhooks_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.count_prunable_checkouts_pg"
    count_prunable_checkouts_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.count_prunable_checkouts_sqlite"
    count_prunable_checkouts_sqlite_req;
  reg `Postgres_only "Camavel_facture.Store.prune_checkouts_pg"
    prune_checkouts_pg_req;
  reg `Sqlite_only "Camavel_facture.Store.prune_checkouts_sqlite"
    prune_checkouts_sqlite_req
