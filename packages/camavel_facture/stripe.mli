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

  type unreserved_checkout_completed = {
    stripe_session_id : Ids.Checkout_session_id.t;
    stripe_customer_id : Ids.Customer_id.t option;
    stripe_payment_intent_id : Ids.Payment_intent_id.t option;
    mode : Store.checkout_mode;
    amount_total_minor : int64 option;
    currency : Money.Currency.t option;
    payment_status : Store.payment_status;
    client_reference_id : string option;
    metadata : (string * string) list;
  }
  (** Payload delivered to [on_unreserved_checkout_completed] when a valid,
      livemode-matched, paid Checkout Session webhook arrives for a session not
      pre-reserved in [billing_checkout_sessions] (for example, an in-flight
      session created by legacy app code before cutover or a Stripe Payment
      Link). *)

  type t = {
    on_checkout_payment_succeeded :
      (Camavel_db.Tx.t -> checkout_completed -> (unit, string) result) option;
    on_unreserved_checkout_completed :
      (Camavel_db.Tx.t ->
      unreserved_checkout_completed ->
      (unit, string) result)
      option;
    on_subscription_synced :
      (Camavel_db.Tx.t -> Subscription.t -> (unit, string) result) option;
    on_invoice_paid :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_payment_recovered :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_payment_failed :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_payment_action_required :
      (Camavel_db.Tx.t -> Store.invoice -> (unit, string) result) option;
    on_subscription_canceled :
      (Camavel_db.Tx.t -> Subscription.t -> (unit, string) result) option;
    on_unhandled_webhook_event :
      (Camavel_db.Tx.t ->
      Store.webhook_event ->
      ([ `Handled | `Ignored ], string) result)
      option;
        (** Optional transactional fallback for verified, livemode-matched,
            deduplicated Stripe webhook event types not reconciled natively by
            [Camavel_facture] (such as [charge.refunded] or
            [payment_intent.succeeded] from existing app code). Runs inside the
            locked webhook transaction with {!Reconcile.current_event_id} bound;
            prefer updating local state or enqueueing an application
            [Camavel_db.Jobs] job inside [tx] rather than performing network I/O
            while holding the database transaction open. *)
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

  type tax_policy = {
    automatic_tax : tax_setting;
    tax_id_collection : tax_setting;
    customer_update_address : bool;
    customer_update_name : bool;
  }

  val tax_policy_disabled : tax_policy

  val tax_policy_automatic :
    ?collect_tax_id:bool -> ?update_name:bool -> unit -> tax_policy
  (** Convenience builder enabling [automatic_tax] and
      [customer_update[address]=auto], optionally enabling [tax_id_collection]
      and [customer_update[name]=auto]. *)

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
    ?tax_policy:tax_policy ->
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
      omitting deprecated [payment_method_types].

      [ttl_s] limits a session locally and can be shorter than the minimum that
      Stripe accepts. Before a replacement is created, sessions of the same
      customer, mode and subscription name that passed this limit are expired at
      Stripe. The call returns an error when Stripe cannot confirm that, or when
      such a subscription checkout was already paid and its webhook has not
      arrived. *)

  val start_payment :
    service ->
    owner:Billable.owner ->
    ?customer_email:string ->
    items:line_item list ->
    ?expected_amount:Money.t ->
    ?tax_policy:tax_policy ->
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
      before or after webhook settlement. When the local limit of an open
      session has passed, the session is expired at Stripe first. A session that
      Stripe reports as paid returns [Pending_webhook]. *)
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

(** {1 Hosted invoices and receipts} *)

module Invoices : sig
  type link_target = Hosted_invoice | Invoice_pdf | Receipt

  val link_target_to_string : link_target -> string
  val equal_link_target : link_target -> link_target -> bool
  val pp_link_target : Format.formatter -> link_target -> unit

  type hosted_links = {
    invoice_id : Ids.Invoice_id.t;
    hosted_invoice_url : string option;
    invoice_pdf_url : string option;
    receipt_url : string option;
    status : Store.invoice_status;
    livemode : bool;
  }

  type error =
    | Invalid_input of string
    | Customer_not_found
    | Customer_anonymized
    | Invoice_not_found
    | Owner_mismatch
    | Link_unavailable of link_target
    | Stripe_api of Client.api_error

  val pp_error : Format.formatter -> error -> unit
  val error_to_string : error -> string

  val sync :
    service ->
    owner:Billable.owner ->
    invoice_id:Ids.Invoice_id.t ->
    (Store.invoice, error) result
  (** Fetches the authoritative invoice snapshot from Stripe via
      [GET /v1/invoices/{id}], verifies livemode and customer ownership, and
      upserts the non-PII summary into [billing_invoices] under a customer row
      lock. *)

  val sync_customer_invoices :
    service ->
    owner:Billable.owner ->
    ?limit:int ->
    unit ->
    (Store.invoice list, error) result
  (** Lists and synchronizes up to [limit] (1..100, default 25) invoices for
      [owner] via [GET /v1/invoices?customer=...], preserving Stripe as the
      system of record for tax totals and hosted PDFs. *)

  val fetch_hosted_links :
    service ->
    owner:Billable.owner ->
    invoice_id:Ids.Invoice_id.t ->
    (hosted_links, error) result
  (** Verifies ownership of [invoice_id] for [owner], retrieves fresh
      non-expired hosted invoice, PDF, and receipt URLs from Stripe (without
      persisting expiring signed URLs locally), and validates every URL against
      control characters and [Production] [https://] rules. *)

  val redirect_response :
    ?req:Camavel_http.Request.t -> string -> Camavel_http.Response.t
  (** Converts a validated hosted URL into a redirect response with
      [Cache-Control: no-store, private]: [409 X-Inertia-Location],
      [200 HX-Redirect], or [303 See Other Location]. *)

  val redirect_hosted :
    service ->
    owner:Billable.owner ->
    invoice_id:Ids.Invoice_id.t ->
    ?target:link_target ->
    ?req:Camavel_http.Request.t ->
    unit ->
    (Camavel_http.Response.t, error) result
  (** Verifies ownership, fetches fresh hosted URLs via {!fetch_hosted_links},
      and responds with {!redirect_response} for [target] (default
      [Hosted_invoice]). *)
end

(** {1 Stripe Tax and customer Tax IDs} *)

module Tax : sig
  (** Technical integration helpers for Stripe Tax customer exemption flags and
      customer Tax IDs ([/v1/customers/{id}/tax_ids]). Provides integration
      tooling only and does not provide legal, tax, or statutory e-invoicing
      compliance advice. *)

  type verification_status = Pending | Verified | Unverified | Unavailable

  val verification_status_to_string : verification_status -> string
  val verification_status_of_string : string -> verification_status option

  val equal_verification_status :
    verification_status -> verification_status -> bool

  val pp_verification_status : Format.formatter -> verification_status -> unit

  type tax_id = {
    id : Ids.Tax_id_id.t;
    customer_id : Ids.Customer_id.t;
    tax_type : string;
    value : string;
    country : string option;
    verification_status : verification_status option;
    livemode : bool;
  }

  type error =
    | Invalid_input of string
    | Customer_not_found
    | Customer_anonymized
    | Tax_id_not_found
    | Owner_mismatch
    | Stripe_api of Client.api_error

  val pp_error : Format.formatter -> error -> unit
  val error_to_string : error -> string

  val update_customer_tax_exempt :
    service ->
    owner:Billable.owner ->
    tax_exempt:Store.tax_exempt ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (Store.customer, error) result
  (** Updates [tax_exempt] ([none], [exempt], or [reverse]) on Stripe via
      [POST /v1/customers/{id}] with a bounded salted [Idempotency-Key] and
      persists the updated status under a customer row lock. *)

  val create_tax_id :
    service ->
    owner:Billable.owner ->
    tax_type:string ->
    value:string ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (tax_id, error) result
  (** Creates a customer Tax ID via [POST /v1/customers/{id}/tax_ids] with a
      bounded salted [Idempotency-Key] and URL-encoded customer ID. *)

  val list_customer_tax_ids :
    service ->
    owner:Billable.owner ->
    ?limit:int ->
    unit ->
    (tax_id list, error) result
  (** Lists customer Tax IDs via [GET /v1/customers/{id}/tax_ids]. *)

  val delete_tax_id :
    service ->
    owner:Billable.owner ->
    tax_id:Ids.Tax_id_id.t ->
    unit ->
    (bool, error) result
  (** Deletes a customer Tax ID via
      [DELETE /v1/customers/{id}/tax_ids/{tax_id}]. *)
end

(** {1 Billing Meters usage reporting} *)

module Meters : sig
  val max_backdate_days : int
  (** Maximum allowed backdated event age ([35] days per Stripe Billing Meters).
  *)

  val max_future_skew_s : int
  (** Maximum allowed future timestamp skew ([300] seconds / 5 minutes). *)

  type recorded_event = {
    identifier : string;
    event_name : string;
    stripe_customer_id : Ids.Customer_id.t;
    value : int64;
    timestamp : Ptime.t;
    livemode : bool;
  }

  type error =
    | Invalid_input of string
    | Customer_not_found
    | Customer_anonymized
    | Duplicate_identifier of string
    | Stripe_api of Client.api_error

  val pp_error : Format.formatter -> error -> unit
  val error_to_string : error -> string

  val record_event :
    service ->
    owner:Billable.owner ->
    event_name:string ->
    value:int64 ->
    identifier:string ->
    ?timestamp:Ptime.t ->
    ?extra_payload:(string * string) list ->
    ?idempotency_key:Ids.Idempotency_key.t ->
    unit ->
    (recorded_event, error) result
  (** Reports a metered usage event via [POST /v1/billing/meter_events] with
      [event_name], [payload[stripe_customer_id]], non-negative [int64]
      [payload[value]], validated UTC [timestamp] within Stripe's 35-day
      backdate and 5-minute future window, and mandatory caller [identifier]. *)
end

(** {1 Canonical Stripe pull reconciliation} *)

module Reconcile : sig
  type outcome = Processed | Ignored | Failed of string

  type customer_reconcile_report = {
    stripe_customer_id : Ids.Customer_id.t;
    livemode : bool;
    subscriptions_updated : int;
    items_synced : int;
    invoices_synced : int;
    active_status : Subscription.status option;
    current_period_end : Ptime.t option;
  }

  type reconcile_customer_error =
    | Customer_not_found
    | Customer_anonymized
    | Stripe_api of Client.api_error
    | Decode_failed of string

  val pp_reconcile_customer_error :
    Format.formatter -> reconcile_customer_error -> unit

  val reconcile_customer_error_to_string : reconcile_customer_error -> string

  val current_event_id : unit -> Ids.Event_id.t option
  (** Returns the Stripe webhook [Event_id.t] currently executing inside
      transactional reconciliation hooks, suitable for constructing idempotency
      keys in {!Mailables}. *)

  val reconcile_event :
    service -> Store.webhook_event -> (outcome, string) result
  (** Fetches the authoritative object from Stripe for [event], locks the
      customer row, verifies livemode and expected payment totals, upserts local
      tables, invokes transactional {!Hooks} strictly on valid state
      transitions, and updates the webhook ledger. *)

  val reconcile_event_by_stripe_id :
    service -> Ids.Event_id.t -> (outcome, string) result

  val reconcile_customer :
    service ->
    owner:Billable.owner ->
    ?invoice_limit:int ->
    unit ->
    (customer_reconcile_report, reconcile_customer_error) result
  (** Performs a full canonical pull of the customer, all subscriptions/items,
      and recent invoices from Stripe for [owner], updating local tables under
      customer row locks. *)

  val reconcile_customer_by_stripe_id :
    service ->
    stripe_customer_id:Ids.Customer_id.t ->
    ?invoice_limit:int ->
    unit ->
    (customer_reconcile_report, reconcile_customer_error) result
  (** Like {!reconcile_customer}, resolving the local customer by Stripe [cus_*]
      identifier. *)
end

(** {1 Signed webhooks and durable Jobs queueing} *)

module Webhook : sig
  type reconcile_job_payload = { event_id : Ids.Event_id.t }

  val job_name : string
  (** Equal to ["facture.reconcile_webhook_event"]. *)

  val job_spec : service -> reconcile_job_payload Camavel_db.Jobs.spec
  (** Durable [Camavel_db.Jobs] specification running on the configured billing
      queue (default ["billing"]). A failed Stripe call is retried for about 26
      hours, at most one hour apart. *)

  val register_jobs : service -> Camavel_db.Jobs.Registry.t -> unit
  (** Registers {!job_spec} on [registry] for [Camavel_db.Worker]. *)

  val handle : service -> Camavel_http.Request.t -> Camavel_http.Response.t
  (** Verifies [Stripe-Signature] via [Camavel_http.Webhook_sig] (default 300s
      window, 256 KiB cap), parses only non-PII envelope fields, enforces
      [livemode] parity, deduplicates into [billing_webhook_events], and either
      enqueues a transactional [Camavel_db.Jobs] job (default) or executes
      inline when [Inline_in_request] is configured.

      When Stripe delivers an event again and the event is not settled, a new
      job is enqueued unless its job is still queued or running. *)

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

(** {1 Incremental adoption helpers for existing Stripe apps} *)

module Adopt : sig
  (** Helpers for existing Camavel applications migrating incrementally from
      custom app-level Stripe code into [Camavel_facture] without duplicating
      Stripe customers or losing in-flight Checkout Sessions. *)

  type customer_adoption =
    | Adopted of Store.customer
    | Already_linked of Store.customer

  type adopt_customer_error =
    | Owner_already_linked of Ids.Customer_id.t
    | Stripe_customer_already_linked
    | Customer_anonymized
    | Livemode_mismatch
    | Customer_deleted_in_stripe
    | Stripe_api of Client.api_error
    | Decode_failed of string

  val pp_adopt_customer_error : Format.formatter -> adopt_customer_error -> unit
  val adopt_customer_error_to_string : adopt_customer_error -> string

  val adopt_customer :
    service ->
    owner:Billable.owner ->
    stripe_customer_id:Ids.Customer_id.t ->
    ?verify_with_stripe:bool ->
    unit ->
    (customer_adoption, adopt_customer_error) result
  (** Links an existing Stripe [cus_*] identifier to [owner] in
      [billing_customers] without creating a duplicate customer in Stripe.

      When [verify_with_stripe = true] (default), fetches the canonical customer
      snapshot from Stripe before opening the database transaction, rejects
      deleted or livemode-mismatched customers, and caches non-PII payment
      method summary and [tax_exempt] fields. Pass [~verify_with_stripe:false]
      for fast offline batch backfills. Idempotent when
      [(owner, stripe_customer_id)] is already linked. *)

  val adopt_customer_and_reconcile :
    service ->
    owner:Billable.owner ->
    stripe_customer_id:Ids.Customer_id.t ->
    ?invoice_limit:int ->
    unit ->
    ( customer_adoption * Reconcile.customer_reconcile_report,
      adopt_customer_error )
    result
  (** Adopts an existing Stripe [cus_*] customer via {!adopt_customer} with
      Stripe verification enabled and immediately pulls its subscriptions,
      subscription items, and recent invoices via
      {!Reconcile.reconcile_customer}. *)

  type checkout_adoption =
    | Adopted_checkout of Store.checkout_session
    | Already_tracked of Store.checkout_session

  type adopt_checkout_error =
    | Invalid_input of string
    | Customer_not_found
    | Customer_anonymized
    | Checkout_already_linked_to_different_owner

  val pp_adopt_checkout_error : Format.formatter -> adopt_checkout_error -> unit
  val adopt_checkout_error_to_string : adopt_checkout_error -> string

  val adopt_checkout_session :
    service ->
    stripe_session_id:Ids.Checkout_session_id.t ->
    mode:Store.checkout_mode ->
    ?owner:Billable.owner ->
    ?subscription_name:string ->
    ?client_reference_id:string ->
    ?expected_amount:Money.t ->
    ?expires_at:Ptime.t ->
    unit ->
    (checkout_adoption, adopt_checkout_error) result
  (** Registers an already-created in-flight Stripe Checkout Session ([cs_*]) in
      [billing_checkout_sessions] as [Open] so webhook reconciliation verifies
      [expected_amount] and currency and invokes
      [Hooks.on_checkout_payment_succeeded] cleanly. Passing [?owner] links the
      adopted session to the owner's active [billing_customers] row; omitting
      [owner] supports guest one-time orders. Idempotent on repeated calls for
      the same [stripe_session_id]. *)
end
