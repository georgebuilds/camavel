(** Dual-dialect PostgreSQL 16 and SQLite 3 storage for Camavel Facture.

    Owns the six additive [billing_*] tables: [billing_customers],
    [billing_subscriptions], [billing_subscription_items],
    [billing_checkout_sessions], [billing_invoices], and PII-minimized
    [billing_webhook_events] (which does not store raw webhook JSON payloads).
*)

(** {1 Enumerations} *)

type tax_exempt = None_exempt | Exempt | Reverse

val tax_exempt_to_string : tax_exempt -> string
val tax_exempt_of_string : string -> tax_exempt option
val equal_tax_exempt : tax_exempt -> tax_exempt -> bool
val pp_tax_exempt : Format.formatter -> tax_exempt -> unit

type checkout_mode = Subscription | Payment | Setup

val checkout_mode_to_string : checkout_mode -> string
val checkout_mode_of_string : string -> checkout_mode option
val equal_checkout_mode : checkout_mode -> checkout_mode -> bool
val pp_checkout_mode : Format.formatter -> checkout_mode -> unit

type checkout_status = Reserved | Open | Complete | Expired | Failed

val checkout_status_to_string : checkout_status -> string
val checkout_status_of_string : string -> checkout_status option
val equal_checkout_status : checkout_status -> checkout_status -> bool
val pp_checkout_status : Format.formatter -> checkout_status -> unit

type payment_status =
  | Unpaid
  | Paid
  | No_payment_required
  | Payment_failed
  | Refunded

val payment_status_to_string : payment_status -> string
val payment_status_of_string : string -> payment_status option
val equal_payment_status : payment_status -> payment_status -> bool
val pp_payment_status : Format.formatter -> payment_status -> unit

type invoice_status =
  | Draft
  | Invoice_open
  | Invoice_paid
  | Uncollectible
  | Void

val invoice_status_to_string : invoice_status -> string
val invoice_status_of_string : string -> invoice_status option
val equal_invoice_status : invoice_status -> invoice_status -> bool
val pp_invoice_status : Format.formatter -> invoice_status -> unit

type webhook_status =
  | Pending
  | Processing
  | Processed
  | Ignored
  | Webhook_failed

val webhook_status_to_string : webhook_status -> string
val webhook_status_of_string : string -> webhook_status option
val equal_webhook_status : webhook_status -> webhook_status -> bool
val pp_webhook_status : Format.formatter -> webhook_status -> unit

(** {1 Records} *)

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

(** {1 Migrations} *)

module Migration : sig
  val postgres_sql : string
  val sqlite_sql : string
  val source : directory:string -> Camavel_migrations.Migration_source.t
end

(** {1 Customer operations} *)

val upsert_customer :
  Camavel_db.Tx.t ->
  id:string ->
  owner:Billable.owner ->
  stripe_customer_id:Ids.Customer_id.t ->
  livemode:bool ->
  ?pm_kind:string ->
  ?pm_brand:string ->
  ?pm_last4:string ->
  ?pm_exp_month:int ->
  ?pm_exp_year:int ->
  ?tax_exempt:tax_exempt ->
  ?trial_ends_at:Ptime.t ->
  now:Ptime.t ->
  unit ->
  (customer, [ `Customer_anonymized ]) result
(** Inserts or updates an active [billing_customers] row. On conflict with an
    already-anonymized [stripe_customer_id], leaves the tombstone untouched and
    returns [Error `Customer_anonymized]. *)

val find_customer_by_owner :
  Camavel_db.Pool.t -> Billable.owner -> customer option

val find_customer_by_owner_tx :
  Camavel_db.Tx.t -> Billable.owner -> customer option

val find_customer_by_id_tx : Camavel_db.Tx.t -> string -> customer option

val find_customer_by_stripe_id :
  Camavel_db.Pool.t -> Ids.Customer_id.t -> customer option

val find_customer_by_stripe_id_tx :
  Camavel_db.Tx.t -> Ids.Customer_id.t -> customer option

val lock_customer_by_owner_tx :
  Camavel_db.Tx.t -> Billable.owner -> customer option
(** Acquires a row lock on the active ([anonymized_at IS NULL]) customer row for
    [owner] on PostgreSQL ([FOR UPDATE]) or inside SQLite's [BEGIN IMMEDIATE]
    write lock. *)

val lock_customer_by_stripe_id_tx :
  Camavel_db.Tx.t -> Ids.Customer_id.t -> customer option
(** Acquires a row lock on PostgreSQL ([FOR UPDATE]) or participates in SQLite's
    write lock ([BEGIN IMMEDIATE]) before mutating customer/subscription state.
*)

val set_customer_trial_ends_at :
  Camavel_db.Tx.t ->
  owner:Billable.owner ->
  trial_ends_at:Ptime.t option ->
  now:Ptime.t ->
  customer option
(** Updates or clears the cardless generic [trial_ends_at] cutoff on the active
    ([anonymized_at IS NULL]) customer row for [owner]. Returns [None] if the
    customer does not exist or has been anonymized. *)

val unlink_billable :
  Camavel_db.Tx.t ->
  owner:Billable.owner ->
  tombstone:string ->
  now:Ptime.t ->
  bool
(** Anonymizes the active customer row for [owner]: clears [user_id] and cached
    display payment-method fields ([pm_*]), clears [user_id] on associated
    [billing_checkout_sessions], replaces [owner_id] with [tombstone], and
    records [anonymized_at = now]. Preserves non-PII financial references and
    allows the original owner to re-register later. *)

(** {1 Subscription operations} *)

type subscription_item_input = {
  id : string;
  stripe_item_id : Ids.Subscription_item_id.t;
  stripe_product_id : Ids.Product_id.t;
  stripe_price_id : Ids.Price_id.t;
  billing_scheme : Subscription.billing_scheme;
  meter_event_name : string option;
  quantity : int option;
}

val upsert_subscription :
  Camavel_db.Tx.t ->
  id:string ->
  customer_id:string ->
  subscription_name:string ->
  stripe_subscription_id:Ids.Subscription_id.t ->
  stripe_status:Subscription.status ->
  ?primary_price_id:Ids.Price_id.t ->
  ?quantity:int ->
  currency:Money.Currency.t ->
  ?trial_ends_at:Ptime.t ->
  ?current_period_start:Ptime.t ->
  ?current_period_end:Ptime.t ->
  cancel_at_period_end:bool ->
  ?ends_at:Ptime.t ->
  ?canceled_at:Ptime.t ->
  ?latest_invoice_id:Ids.Invoice_id.t ->
  items:subscription_item_input list ->
  now:Ptime.t ->
  unit ->
  Subscription.t

val find_subscription_by_stripe_id :
  Camavel_db.Pool.t -> Ids.Subscription_id.t -> Subscription.t option

val find_subscription_by_stripe_id_tx :
  Camavel_db.Tx.t -> Ids.Subscription_id.t -> Subscription.t option

val list_subscriptions_for_customer :
  Camavel_db.Pool.t -> customer_id:string -> Subscription.t list
(** Lists all subscriptions for [customer_id] with their items hydrated in at
    most two queries (never N+1). *)

val list_subscriptions_for_customer_tx :
  Camavel_db.Tx.t -> customer_id:string -> Subscription.t list
(** Transactional variant of {!list_subscriptions_for_customer} (at most two
    queries, never N+1). *)

val list_subscriptions_for_owner :
  Camavel_db.Pool.t -> Billable.owner -> Subscription.t list

val find_subscription_for_customer_slot_tx :
  Camavel_db.Tx.t ->
  customer_id:string ->
  subscription_name:string ->
  Subscription.t option
(** Returns the newest subscription row for [(customer_id, subscription_name)]
    with its items hydrated. *)

(** {1 Checkout reservation operations} *)

val reserve_checkout :
  Camavel_db.Tx.t ->
  id:string ->
  ?customer_id:string ->
  ?user_id:Camavel_shared.Ids.User_id.t ->
  mode:checkout_mode ->
  ?subscription_name:string ->
  ?client_reference_id:string ->
  idempotency_key:Ids.Idempotency_key.t ->
  ?request_fingerprint:string ->
  ?expected_amount_minor:int64 ->
  ?currency:Money.Currency.t ->
  expires_at:Ptime.t ->
  now:Ptime.t ->
  unit ->
  checkout_session

val list_lapsed_open_checkouts :
  Camavel_db.Pool.t ->
  customer_id:string ->
  mode:checkout_mode ->
  ?subscription_name:string ->
  now:Ptime.t ->
  unit ->
  checkout_session list
(** Lists checkouts that are still [Open] although their local [expires_at] has
    passed. Stripe can accept a payment for them until they are expired there.
*)

val find_active_checkout_for_customer_tx :
  Camavel_db.Tx.t ->
  customer_id:string ->
  mode:checkout_mode ->
  ?subscription_name:string ->
  ?request_fingerprint:string ->
  now:Ptime.t ->
  unit ->
  checkout_session option

val find_latest_open_checkout_for_customer :
  Camavel_db.Pool.t ->
  customer_id:string ->
  now:Ptime.t ->
  checkout_session option
(** Returns the most recent unexpired [Reserved] or [Open] checkout session for
    [customer_id], if any. *)

val find_checkout_by_idempotency_key_tx :
  Camavel_db.Tx.t -> Ids.Idempotency_key.t -> checkout_session option

val find_checkout_by_id_tx :
  Camavel_db.Tx.t -> string -> checkout_session option

val find_checkout_by_stripe_id :
  Camavel_db.Pool.t -> Ids.Checkout_session_id.t -> checkout_session option

val find_checkout_by_stripe_id_tx :
  Camavel_db.Tx.t -> Ids.Checkout_session_id.t -> checkout_session option

val mark_checkout_open :
  Camavel_db.Tx.t ->
  id:string ->
  stripe_session_id:Ids.Checkout_session_id.t ->
  now:Ptime.t ->
  checkout_session
(** Transitions a [Reserved] checkout row to [Open] and records
    [stripe_session_id]. If a concurrent webhook already transitioned the row to
    [Complete] or another non-[Reserved] state, returns the current row without
    regressing its status. *)

val mark_checkout_completed :
  Camavel_db.Tx.t ->
  id:string ->
  ?stripe_session_id:Ids.Checkout_session_id.t ->
  ?stripe_payment_intent_id:Ids.Payment_intent_id.t ->
  payment_status:payment_status ->
  now:Ptime.t ->
  unit ->
  checkout_session

val mark_checkout_status :
  Camavel_db.Tx.t ->
  id:string ->
  status:checkout_status ->
  ?payment_status:payment_status ->
  now:Ptime.t ->
  unit ->
  unit
(** Updates checkout status unless the row is already [Complete]. *)

(** {1 Invoice operations} *)

val upsert_invoice :
  Camavel_db.Tx.t ->
  id:string ->
  customer_id:string ->
  ?subscription_id:string ->
  stripe_invoice_id:Ids.Invoice_id.t ->
  ?stripe_payment_intent_id:Ids.Payment_intent_id.t ->
  ?number:string ->
  status:invoice_status ->
  currency:Money.Currency.t ->
  subtotal_minor:int64 ->
  tax_minor:int64 ->
  total_minor:int64 ->
  amount_due_minor:int64 ->
  amount_paid_minor:int64 ->
  ?period_start:Ptime.t ->
  ?period_end:Ptime.t ->
  ?due_at:Ptime.t ->
  ?paid_at:Ptime.t ->
  created_at:Ptime.t ->
  unit ->
  invoice

val find_invoice_by_stripe_id :
  Camavel_db.Pool.t -> Ids.Invoice_id.t -> invoice option

val find_invoice_by_stripe_id_tx :
  Camavel_db.Tx.t -> Ids.Invoice_id.t -> invoice option

val list_invoices_for_customer :
  Camavel_db.Pool.t -> customer_id:string -> ?limit:int -> unit -> invoice list

val list_invoices_for_owner :
  Camavel_db.Pool.t -> Billable.owner -> ?limit:int -> unit -> invoice list
(** Lists invoices for the active ([anonymized_at IS NULL]) customer row of
    [owner]. Returns [[]] if the owner has no active billing customer. *)

(** {1 PII-minimized webhook ledger operations} *)

type webhook_ledger_stats = {
  pending : int;
  processing : int;
  processed_since : int;
  ignored_since : int;
  failed_since : int;
  total : int;
}

val record_webhook_event :
  Camavel_db.Tx.t ->
  stripe_event_id:Ids.Event_id.t ->
  event_type:string ->
  ?api_version:string ->
  livemode:bool ->
  ?stripe_object_id:string ->
  ?stripe_customer_id:Ids.Customer_id.t ->
  stripe_created_at:Ptime.t ->
  received_at:Ptime.t ->
  unit ->
  [ `Recorded of webhook_event | `Duplicate of webhook_event ]

val lock_webhook_event_by_id_tx :
  Camavel_db.Tx.t -> id:int64 -> webhook_event option
(** Locks the [billing_webhook_events] row ([FOR UPDATE] on PostgreSQL, inside
    [BEGIN IMMEDIATE] on SQLite) so concurrent workers cannot double-apply
    reconciliation or double-fire transactional hooks. *)

val set_webhook_job_id : Camavel_db.Tx.t -> id:int64 -> job_id:int64 -> unit

val job_exists : Camavel_db.Tx.t -> job_id:int64 -> bool
(** [true] while the job is queued or running. Completed and failed jobs are not
    in the [jobs] table. *)

val mark_webhook_processing : Camavel_db.Tx.t -> id:int64 -> bool
(** Atomically marks the row [Processing] and increments [attempts] only when
    [status NOT IN ('processed', 'ignored')]. Returns [false] when already
    processed or ignored. *)

val mark_webhook_processed : Camavel_db.Tx.t -> id:int64 -> now:Ptime.t -> unit
val mark_webhook_ignored : Camavel_db.Tx.t -> id:int64 -> now:Ptime.t -> unit

val mark_webhook_failed :
  Camavel_db.Tx.t -> id:int64 -> failure_code:string -> now:Ptime.t -> unit

val find_webhook_event_by_stripe_id :
  Camavel_db.Pool.t -> Ids.Event_id.t -> webhook_event option

val find_webhook_event_by_stripe_id_tx :
  Camavel_db.Tx.t -> Ids.Event_id.t -> webhook_event option

val has_prior_dunning_webhook_for_invoice_tx :
  Camavel_db.Tx.t -> Ids.Invoice_id.t -> bool
(** Returns [true] when [billing_webhook_events] already contains a processed
    [invoice.payment_failed] or [invoice.payment_action_required] event for the
    given [stripe_invoice_id]. Used by reconciliation to detect payment recovery
    accurately without false-firing on normal renewals. *)

val webhook_ledger_stats :
  Camavel_db.Pool.t -> since:Ptime.t -> webhook_ledger_stats
(** Aggregates current pending/processing counts and processed/ignored/failed
    counts since [since] in a single dual-dialect SQL query. *)

(** {1 Retention pruning} *)

val retention_cutoff : now:Ptime.t -> retention_days:int -> Ptime.t option
(** Computes [now - retention_days * 86400s], returning [None] for non-positive
    or overflowing [retention_days]. *)

val count_prunable_webhook_events : Camavel_db.Pool.t -> cutoff:Ptime.t -> int
(** Counts terminal ([processed] or [ignored]) webhook ledger rows older than
    [cutoff]. *)

val prune_webhook_events_tx : Camavel_db.Tx.t -> cutoff:Ptime.t -> int
(** Deletes terminal ([processed] or [ignored]) webhook ledger rows older than
    [cutoff], leaving [pending], [processing], and [failed] rows untouched. *)

val count_prunable_expired_checkouts :
  Camavel_db.Pool.t -> cutoff:Ptime.t -> int
(** Counts unpaid checkout reservations ([payment_status = 'unpaid'] and
    [status IN ('reserved', 'open', 'expired', 'failed')]) whose [expires_at] is
    older than [cutoff]. Paid or completed checkout rows are never eligible. *)

val prune_expired_checkouts_tx : Camavel_db.Tx.t -> cutoff:Ptime.t -> int
(** Deletes unpaid expired checkout reservations older than [cutoff], preserving
    all paid and completed order audit rows. *)

val ensure_registered : unit -> unit
(** Registers all [Camavel_facture.Store] Caqti queries in
    [Camavel_db.Query_registry] for [camavel db:check]. Call this in
    applications or tests that have applied {!Migration} tables so applications
    without billing migrations do not fail [db:check]. *)
