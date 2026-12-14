(** Stripe provider integration for Camavel Facture.

    Communicates with [https://api.stripe.com] exclusively through an injected
    [Camavel_http.Client.t] with [Stripe-Version] pinned to [2026-09-30.endive].
    All payment collection uses hosted Stripe Checkout and Stripe Billing Portal
    redirects to keep host applications inside PCI-DSS v4.0.1 SAQ A; no API in
    this module accepts raw card numbers (PAN), CVC/CVV, or track data.

    Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel
    Holdings Inc. *)

(** {1 Configuration and transport} *)

module Config : sig
  type key_mode = Stripe_client.key_mode = Test | Live

  type environment = Stripe_client.environment =
    | Development
    | Test_env
    | Staging
    | Production

  type execution_mode = Stripe_client.execution_mode =
    | Jobs_queue of { queue : string }
    | Inline_in_request

  type error = Stripe_client.config_error =
    | Invalid_secret_key_prefix
    | Test_key_forbidden_in_production
    | Webhook_verification_disabled_in_production
    | Inline_execution_forbidden_in_production
    | Invalid_webhook_tolerance of int
    | Invalid_webhook_max_body_bytes of int
    | Invalid_api_version of string
    | Invalid_api_base of string
    | Invalid_queue_name of string

  type t = Stripe_client.config

  val default_api_version : string
  val default_api_base : string
  val default_webhook_queue : string
  val default_webhook_tolerance_s : int
  val default_webhook_max_body_bytes : int

  val make :
    secret_key:Camavel.Secret.t ->
    webhook_secret:Camavel.Secret.t ->
    ?api_version:string ->
    ?api_base:string ->
    ?environment:environment ->
    ?execution_mode:execution_mode ->
    ?webhook_tolerance_s:int ->
    ?webhook_max_body_bytes:int ->
    ?allow_test_keys_in_production:bool ->
    ?disable_webhook_signature_verification:bool ->
    unit ->
    (t, error) result

  val key_mode : t -> key_mode
  val livemode : t -> bool
  val api_version : t -> string
  val api_base : t -> string
  val environment : t -> environment
  val execution_mode : t -> execution_mode
  val webhook_tolerance_s : t -> int
  val webhook_max_body_bytes : t -> int
  val webhook_verification_enabled : t -> bool
  val pp : Format.formatter -> t -> unit
  val pp_error : Format.formatter -> error -> unit
  val error_to_string : error -> string
end

module Client = Stripe_client

(** {1 Transactional reconciliation hooks} *)

module Hooks : sig
  type checkout_completed = {
    checkout : Store.checkout_session;
    stripe_session_id : Ids.Checkout_session_id.t;
    stripe_customer_id : Ids.Customer_id.t option;
    amount_total_minor : int64 option;
    currency : Money.Currency.t option;
    payment_status : Store.payment_status;
    client_reference_id : string option;
  }

  type t = {
    on_checkout_payment_succeeded :
      (Camavel_db.Tx.t -> checkout_completed -> (unit, string) result) option;
    on_subscription_synced :
      (Camavel_db.Tx.t -> Subscription.t -> (unit, string) result) option;
    on_invoice_paid :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_payment_failed :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_payment_action_required :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_subscription_canceled :
      (Camavel_db.Tx.t -> Subscription.t -> (unit, string) result) option;
  }

  val empty : t
end

(** {1 Service handle} *)

type service

val create :
  pool:Camavel_db.Pool.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  client:Camavel_http.Client.t ->
  config:Config.t ->
  ?hooks:Hooks.t ->
  unit ->
  service

val create_for_test :
  pool:Camavel_db.Pool.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  client:Camavel_http.Client.t ->
  ?secret_key:Camavel.Secret.t ->
  ?webhook_secret:Camavel.Secret.t ->
  ?execution_mode:Config.execution_mode ->
  ?hooks:Hooks.t ->
  unit ->
  service
(** Convenience constructor for offline tests. Defaults to a synthetic
    [sk_test_*] key, [whsec_*] webhook secret, [Test_env], and
    [Jobs_queue { queue = "billing" }]. *)

val pool : service -> Camavel_db.Pool.t
val clock : service -> float Eio.Time.clock_ty Eio.Resource.t
val config : service -> Config.t
val client : service -> Client.t

(** {1 Customers} *)

module Customers : sig
  val ensure :
    service ->
    owner:Billable.owner ->
    ?email:string ->
    ?name:string ->
    unit ->
    (Store.customer, Client.api_error) result
  (** Returns the active local [billing_customers] row for [owner], or creates
      one in Stripe with a per-attempt UUIDv7-salted SHA-256 [Idempotency-Key]
      and upserts it locally. *)

  val set_generic_trial :
    service ->
    owner:Billable.owner ->
    trial_ends_at:Ptime.t option ->
    (Store.customer, [ `Customer_not_found | `Invalid_trial_end ]) result
  (** Sets or clears a cardless generic trial cutoff on the active
      ([anonymized_at IS NULL]) local customer row for [owner] under a customer
      row lock. Rejects timestamps at or before the current clock time. *)
end

(** {1 Hosted Stripe Checkout reservations} *)

module Checkout : sig
  type tax_setting = Disabled | Enabled

  type line_item =
    | Price of { price : Ids.Price_id.t; quantity : int option }
    | Inline_price_data of {
        name : string;
        unit_amount : Money.t;
        quantity : int;
      }

  type started_session = {
    reservation : Store.checkout_session;
    stripe_id : Ids.Checkout_session_id.t;
    url : string;
    reused : bool;
  }

  type return_status =
    | Confirmed of Store.checkout_session
    | Pending_webhook of Store.checkout_session
    | Expired of Store.checkout_session
    | Not_found
    | Owner_mismatch

  type error = Invalid_input of string | Stripe_api of Client.api_error

  val pp_error : Format.formatter -> error -> unit
  val error_to_string : error -> string

  val default_session_ttl_s : int
  (** Default checkout reservation TTL ([1_800] seconds / 30 minutes). *)

  val start_subscription :
    service ->
    owner:Billable.owner ->
    ?customer_email:string ->
    ?subscription_name:string ->
    items:line_item list ->
    ?trial_days:int ->
    ?automatic_tax:tax_setting ->
    ?tax_id_collection:tax_setting ->
    ?payment_method_configuration:string ->
    ?client_reference_id:string ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    ?reuse_open_session:bool ->
    ?ttl_s:int ->
    success_url:string ->
    cancel_url:string ->
    unit ->
    (started_session, error) result
  (** Reserves a [billing_checkout_sessions] row inside [Camavel_db.Tx.t] before
      calling [POST /v1/checkout/sessions] with the persisted [Idempotency-Key],
      omitting deprecated [payment_method_types]. *)

  val start_payment :
    service ->
    owner:Billable.owner ->
    ?customer_email:string ->
    items:line_item list ->
    ?expected_amount:Money.t ->
    ?automatic_tax:tax_setting ->
    ?tax_id_collection:tax_setting ->
    ?payment_method_configuration:string ->
    ?client_reference_id:string ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    ?reuse_open_session:bool ->
    ?ttl_s:int ->
    success_url:string ->
    cancel_url:string ->
    unit ->
    (started_session, error) result
  (** Reserves a one-time payment Checkout Session inside [Camavel_db.Tx.t]
      recording [expected_amount] and currency for server-side verification on
      webhook fulfillment. *)

  val reconcile_return :
    service ->
    owner:Billable.owner ->
    session_id:Ids.Checkout_session_id.t ->
    return_status
  (** Checks local checkout state when the browser returns from Stripe Checkout
      before or after webhook settlement. *)
end

(** {1 Multi-item subscription mutations and lifecycle} *)

module Subscriptions : sig
  type proration_behavior = Create_prorations | Always_invoice | No_proration

  val proration_behavior_to_string : proration_behavior -> string

  val equal_proration_behavior :
    proration_behavior -> proration_behavior -> bool

  val pp_proration_behavior : Format.formatter -> proration_behavior -> unit

  type payment_behavior =
    | Allow_incomplete
    | Default_incomplete
    | Error_if_incomplete
    | Pending_if_incomplete

  val payment_behavior_to_string : payment_behavior -> string
  val equal_payment_behavior : payment_behavior -> payment_behavior -> bool
  val pp_payment_behavior : Format.formatter -> payment_behavior -> unit

  type billing_cycle_anchor = Unchanged | Now

  val billing_cycle_anchor_to_string : billing_cycle_anchor -> string

  val equal_billing_cycle_anchor :
    billing_cycle_anchor -> billing_cycle_anchor -> bool

  val pp_billing_cycle_anchor : Format.formatter -> billing_cycle_anchor -> unit

  type trial_end = Keep_trial | End_now | Until of Ptime.t

  type item_mutation =
    | Add_price of { price : Ids.Price_id.t; quantity : int option }
    | Update_item of {
        item_id : Ids.Subscription_item_id.t;
        price : Ids.Price_id.t option;
        quantity : int option;
      }
    | Remove_item of {
        item_id : Ids.Subscription_item_id.t;
        clear_usage : bool;
      }

  type error =
    | Invalid_input of string
    | Not_found
    | Owner_mismatch
    | Customer_anonymized
    | Not_on_grace_period
    | Already_canceled
    | Stripe_api of Client.api_error

  val pp_error : Format.formatter -> error -> unit
  val error_to_string : error -> string

  val sync :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    (Subscription.t, error) result
  (** Fetches the authoritative subscription snapshot from Stripe (with
      [expand[]=latest_invoice] and [expand[]=default_payment_method]), verifies
      ownership and livemode, locks the customer row, and persists the updated
      subscription and items. *)

  val mutate_items :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    mutations:item_mutation list ->
    ?proration_behavior:proration_behavior ->
    ?payment_behavior:payment_behavior ->
    ?billing_cycle_anchor:billing_cycle_anchor ->
    ?trial_end:trial_end ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Subscription.t, error) result
  (** Applies one or more item additions, updates, or removals atomically via
      [POST /v1/subscriptions/{id}] using an explicit [Idempotency-Key], then
      persists the canonical Stripe response under a customer row lock. Defaults
      to [Create_prorations] and [Pending_if_incomplete]. *)

  val swap :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    ?item_id:Ids.Subscription_item_id.t ->
    price:Ids.Price_id.t ->
    ?quantity:int ->
    ?proration_behavior:proration_behavior ->
    ?payment_behavior:payment_behavior ->
    ?billing_cycle_anchor:billing_cycle_anchor ->
    ?trial_end:trial_end ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Subscription.t, error) result
  (** Swaps the price of a single-item subscription (or the targeted [item_id]
      on a multi-item subscription). Defaults to [Create_prorations] and
      [Pending_if_incomplete] so failed upgrade cards do not grant higher-tier
      entitlements before payment settles. *)

  val swap_and_invoice :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    ?item_id:Ids.Subscription_item_id.t ->
    price:Ids.Price_id.t ->
    ?quantity:int ->
    ?billing_cycle_anchor:billing_cycle_anchor ->
    ?trial_end:trial_end ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Subscription.t, error) result
  (** Convenience wrapper for {!swap} with [Always_invoice] and
      [Error_if_incomplete] so failed upgrades immediately return an error
      without modifying entitlements. *)

  val add_price :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    price:Ids.Price_id.t ->
    ?quantity:int ->
    ?proration_behavior:proration_behavior ->
    ?payment_behavior:payment_behavior ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Subscription.t, error) result
  (** Adds an additional price item to an existing subscription. *)

  val remove_item :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    item_id:Ids.Subscription_item_id.t ->
    ?clear_usage:bool ->
    ?proration_behavior:proration_behavior ->
    ?payment_behavior:payment_behavior ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Subscription.t, error) result
  (** Removes an item from a multi-item subscription. *)

  val update_quantity :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    ?item_id:Ids.Subscription_item_id.t ->
    ?price:Ids.Price_id.t ->
    quantity:int ->
    ?proration_behavior:proration_behavior ->
    ?payment_behavior:payment_behavior ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Subscription.t, error) result
  (** Sets the licensed seat quantity for the targeted item (or the sole item on
      a single-item subscription). *)

  val increment_quantity :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    ?item_id:Ids.Subscription_item_id.t ->
    ?price:Ids.Price_id.t ->
    ?by:int ->
    ?proration_behavior:proration_behavior ->
    ?payment_behavior:payment_behavior ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Subscription.t, error) result
  (** Increments licensed seat quantity by [by] (default [1]). *)

  val decrement_quantity :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    ?item_id:Ids.Subscription_item_id.t ->
    ?price:Ids.Price_id.t ->
    ?by:int ->
    ?proration_behavior:proration_behavior ->
    ?payment_behavior:payment_behavior ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Subscription.t, error) result
  (** Decrements licensed seat quantity by [by] (default [1]), rejecting updates
      that would drop quantity below [1]. *)

  val cancel :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Subscription.t, error) result
  (** Schedules cancellation at period end ([cancel_at_period_end=true]),
      preserving grace-period entitlement until [ends_at]. *)

  val cancel_at :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    at:Ptime.t ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Subscription.t, error) result
  (** Schedules cancellation at an explicit future UTC timestamp [at]. *)

  val cancel_now :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    ?invoice_now:bool ->
    ?prorate:bool ->
    unit ->
    (Subscription.t, error) result
  (** Immediately cancels the subscription via [DELETE /v1/subscriptions/{id}]
      and invokes [on_subscription_canceled] inside the persistence transaction.
  *)

  val resume :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Subscription.t, error) result
  (** Resumes a subscription currently in its grace period
      ([Subscription.on_grace_period ~now]), clearing [cancel_at_period_end]
      without requiring a new Checkout Session. Returns
      [Error Not_on_grace_period] if the cutoff has already passed or
      cancellation was not scheduled. *)

  val end_trial_now :
    service ->
    owner:Billable.owner ->
    subscription_id:Ids.Subscription_id.t ->
    ?proration_behavior:proration_behavior ->
    ?payment_behavior:payment_behavior ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Subscription.t, error) result
  (** Ends an active subscription trial immediately ([trial_end=now]). *)
end

(** {1 Hosted Stripe Billing Portal redirects} *)

module Portal : sig
  type flow =
    | Payment_method_update
    | Subscription_cancel of Ids.Subscription_id.t
    | Subscription_update of Ids.Subscription_id.t

  type session = {
    id : Ids.Portal_session_id.t;
    url : string;
    return_url : string;
    customer_id : Ids.Customer_id.t;
    configuration_id : Ids.Portal_configuration_id.t option;
    livemode : bool;
  }

  type error =
    | Invalid_input of string
    | Customer_not_found
    | Customer_anonymized
    | Subscription_not_found
    | Owner_mismatch
    | Stripe_api of Client.api_error

  val pp_error : Format.formatter -> error -> unit
  val error_to_string : error -> string

  val sanitize_return_url :
    service -> app_url:string -> return_path:string -> (string, error) result
  (** Validates [return_path] via
      [Camavel_http.Router.Web.sanitize_intended_target] against open redirects
      and joins it onto [app_url] (requiring [https://] in [Production]). *)

  val create_session :
    service ->
    owner:Billable.owner ->
    return_url:string ->
    ?allowed_return_origins:string list ->
    ?configuration:Ids.Portal_configuration_id.t ->
    ?flow:flow ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (session, error) result
  (** Creates a hosted Stripe Billing Portal session via
      [POST /v1/billing_portal/sessions] with [Idempotency-Key], [return_url]
      hygiene, optional [configuration] override, and ownership-verified
      deep-link [flow_data]. Omitting [allowed_return_origins] skips origin
      allowlisting; passing an explicit empty list ([Some []]) fails closed with
      [Error (Invalid_input _)]. *)

  val redirect_response :
    ?req:Camavel_http.Request.t -> session -> Camavel_http.Response.t
  (** Converts a Portal {!session} into a browser redirect response with
      [Cache-Control: no-store, private]: [409] with [X-Inertia-Location] for
      Inertia requests, [200] with [HX-Redirect] for HTMX requests, or
      [303 See Other] with [Location] for standard browser requests. *)

  val redirect :
    service ->
    owner:Billable.owner ->
    app_url:string ->
    return_path:string ->
    ?configuration:Ids.Portal_configuration_id.t ->
    ?flow:flow ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    ?req:Camavel_http.Request.t ->
    unit ->
    (Camavel_http.Response.t, error) result
  (** Sanitizes [return_path], creates a hosted Billing Portal session, and
      returns {!redirect_response}. *)
end

(** {1 Canonical Stripe pull reconciliation} *)

module Reconcile : sig
  type outcome = Processed | Ignored | Failed of string

  val reconcile_event :
    service -> Store.webhook_event -> (outcome, string) result
  (** Fetches the authoritative object from Stripe for [event], locks the
      customer row, verifies livemode and expected payment totals, upserts local
      tables, invokes transactional {!Hooks}, and updates the webhook ledger. *)

  val reconcile_event_by_stripe_id :
    service -> Ids.Event_id.t -> (outcome, string) result
end

(** {1 Signed webhooks and durable Jobs queueing} *)

module Webhook : sig
  type reconcile_job_payload = { event_id : Ids.Event_id.t }

  val job_name : string
  (** Equal to ["facture.reconcile_webhook_event"]. *)

  val job_spec : service -> reconcile_job_payload Camavel_db.Jobs.spec
  (** Durable [Camavel_db.Jobs] specification running on the configured billing
      queue (default ["billing"]). *)

  val register_jobs : service -> Camavel_db.Jobs.Registry.t -> unit
  (** Registers {!job_spec} on [registry] for [Camavel_db.Worker]. *)

  val handle : service -> Camavel_http.Request.t -> Camavel_http.Response.t
  (** Verifies [Stripe-Signature] via [Camavel_http.Webhook_sig] (default 300s
      window, 256 KiB cap), parses only non-PII envelope fields, enforces
      [livemode] parity, deduplicates into [billing_webhook_events], and either
      enqueues a transactional [Camavel_db.Jobs] job (default) or executes
      inline when [Inline_in_request] is configured. *)

  val route :
    service:service ->
    (unit, Camavel_shared.Route.Auth.public) Camavel_shared.Route.t ->
    'env Camavel_http.Router.entry
  (** Mounts {!handle} as a public [Camavel_http.Csrf.Exempt_stateless] route
      enforcing [config.webhook_max_body_bytes]. *)
end

(** {1 GDPR / CCPA privacy helpers} *)

module Privacy : sig
  val unlink_billable : service -> owner:Billable.owner -> bool
  (** Anonymizes the active local customer row for [owner], clearing [user_id]
      and cached payment-method display fields while preserving non-PII
      financial records. *)
end
