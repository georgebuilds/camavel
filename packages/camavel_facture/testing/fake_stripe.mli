(** Deterministic offline Stripe API fake and signed webhook harness for
    [camavel_facture].

    Runs entirely in-memory over [Camavel_http.Client.Fake] with zero network
    access. Enforces [Idempotency-Key] deduplication on [POST] requests and
    signs webhook requests using [Camavel_http.Webhook_sig.sign].

    Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel
    Holdings Inc. *)

type t

val create :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?livemode:bool ->
  ?secret_key:Camavel.Secret.t ->
  ?webhook_secret:Camavel.Secret.t ->
  unit ->
  t

val client : t -> Camavel_http.Client.t
val secret_key : t -> Camavel.Secret.t
val webhook_secret : t -> Camavel.Secret.t
val livemode : t -> bool
val now : t -> Ptime.t
val recorded_requests : t -> Camavel_http.Client.recorded_request list
val clear_recorded : t -> unit

val fail_next_checkout_create :
  t -> Camavel_http.Client.Fake.stub_outcome -> unit
(** Injects a one-shot failure (timeout, HTTP error, or exception) for the next
    [POST /v1/checkout/sessions] request. *)

val fail_next_get : t -> Camavel_http.Client.Fake.stub_outcome -> unit
(** Injects a one-shot failure for the next Stripe [GET] request. *)

val set_checkout_json :
  t -> id:Camavel_facture.Ids.Checkout_session_id.t -> Yojson.Safe.t -> unit

val set_subscription_json :
  t -> id:Camavel_facture.Ids.Subscription_id.t -> Yojson.Safe.t -> unit

val set_customer_json :
  t -> id:Camavel_facture.Ids.Customer_id.t -> Yojson.Safe.t -> unit

val set_invoice_json :
  t -> id:Camavel_facture.Ids.Invoice_id.t -> Yojson.Safe.t -> unit

val subscription_json :
  id:Camavel_facture.Ids.Subscription_id.t ->
  customer_id:Camavel_facture.Ids.Customer_id.t ->
  ?livemode:bool ->
  ?subscription_name:string ->
  status:string ->
  ?currency:string ->
  ?price_id:Camavel_facture.Ids.Price_id.t ->
  ?product_id:Camavel_facture.Ids.Product_id.t ->
  ?item_id:Camavel_facture.Ids.Subscription_item_id.t ->
  ?quantity:int ->
  ?trial_end_s:int64 ->
  ?current_period_start_s:int64 ->
  ?current_period_end_s:int64 ->
  ?cancel_at_period_end:bool ->
  ?canceled_at_s:int64 ->
  ?ended_at_s:int64 ->
  ?latest_invoice_id:Camavel_facture.Ids.Invoice_id.t ->
  unit ->
  Yojson.Safe.t
(** Constructs a canonical Stripe Subscription JSON payload for deterministic
    test setup. *)

val sign_webhook_request :
  t ->
  ?timestamp:int64 ->
  ?secret:Camavel.Secret.t ->
  ?event_id:Camavel_facture.Ids.Event_id.t ->
  ?livemode:bool ->
  ?api_version:string ->
  event_type:string ->
  object_id:string ->
  ?customer_id:Camavel_facture.Ids.Customer_id.t ->
  ?extra_object_fields:(string * Yojson.Safe.t) list ->
  unit ->
  Camavel_http.Request.t

val deliver_event :
  t ->
  service:Camavel_facture.Stripe.service ->
  ?timestamp:int64 ->
  ?secret:Camavel.Secret.t ->
  ?event_id:Camavel_facture.Ids.Event_id.t ->
  ?livemode:bool ->
  event_type:string ->
  object_id:string ->
  ?customer_id:Camavel_facture.Ids.Customer_id.t ->
  unit ->
  Camavel_http.Response.t

val deliver_checkout_completed :
  t ->
  service:Camavel_facture.Stripe.service ->
  session_id:Camavel_facture.Ids.Checkout_session_id.t ->
  ?payment_status:string ->
  ?amount_total_minor:int64 ->
  ?currency:string ->
  ?subscription_status:string ->
  ?trial_end_s:int64 ->
  ?event_id:Camavel_facture.Ids.Event_id.t ->
  unit ->
  Camavel_http.Response.t
(** Transitions the fake checkout session (and associated subscription when
    [mode = "subscription"]) to completed state, then delivers a canonically
    signed [checkout.session.completed] webhook to [service]. *)
