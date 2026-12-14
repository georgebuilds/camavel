(** Stripe provider integration for Camavel Facture.

    Communicates with [https://api.stripe.com] exclusively through an injected
    [Camavel_http.Client.t] with [Stripe-Version] pinned to [2026-09-30.endive].
    All payment collection uses hosted Stripe Checkout redirects to keep host
    applications inside PCI-DSS v4.0.1 SAQ A; no API in this module accepts raw
    card numbers (PAN), CVC/CVV, or track data.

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
