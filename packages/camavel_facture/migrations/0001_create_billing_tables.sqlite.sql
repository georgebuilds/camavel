CREATE TABLE billing_customers (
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
