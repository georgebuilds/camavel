(** Typed transactional [Camavel.Mail.Mailable.t] builders for receipts,
    failed-payment dunning, and 3DS / SCA payment-action notifications.

    Every mailable sets [sensitive = true] so queued payloads are AEAD-encrypted
    via [Camavel.Mail.queue ~app_key tx], derives its deduplication
    [idempotency_key] from the Stripe webhook [event_id], validates action URLs
    against control-character and non-HTTP(S) injection, and preserves clear
    self-service links to manage or cancel subscriptions in Stripe Billing
    Portal.

    Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel
    Holdings Inc. *)

(** {1 Payment receipt} *)

type receipt_payload = {
  recipient_email : string;
  recipient_name : string option;
  invoice_id : Ids.Invoice_id.t;
  invoice_number : string option;
  amount_formatted : string;
  tax_formatted : string option;
  currency : string;
  billing_url : string;
  event_id : string;
}

val receipt_contract : receipt_payload Camavel_shared.Contract.t

val receipt_payload_of_invoice :
  recipient_email:string ->
  ?recipient_name:string ->
  billing_url:string ->
  event_id:string ->
  Store.invoice ->
  receipt_payload

val payment_receipt : receipt_payload Camavel.Mail.Mailable.t
(** Sensitive transactional receipt mailable named ["facture.payment_receipt"]
    with [idempotency_key = "facture:receipt:" ^ p.event_id]. *)

(** {1 Failed renewal / dunning notice} *)

type payment_failed_payload = {
  recipient_email : string;
  recipient_name : string option;
  invoice_id : Ids.Invoice_id.t;
  invoice_number : string option;
  amount_due_formatted : string;
  billing_url : string;
  portal_url : string option;
  event_id : string;
}

val payment_failed_contract : payment_failed_payload Camavel_shared.Contract.t

val payment_failed_payload_of_invoice :
  recipient_email:string ->
  ?recipient_name:string ->
  billing_url:string ->
  ?portal_url:string ->
  event_id:string ->
  Store.invoice ->
  payment_failed_payload

val payment_failed : payment_failed_payload Camavel.Mail.Mailable.t
(** Sensitive dunning mailable named ["facture.payment_failed"] with
    [idempotency_key = "facture:payment_failed:" ^ p.event_id]. *)

(** {1 Payment action required (3DS / SCA confirmation)} *)

type payment_action_required_payload = {
  recipient_email : string;
  recipient_name : string option;
  invoice_id : Ids.Invoice_id.t;
  invoice_number : string option;
  amount_due_formatted : string;
  action_url : string;
  billing_url : string;
  event_id : string;
}

val payment_action_required_contract :
  payment_action_required_payload Camavel_shared.Contract.t

val payment_action_required_payload_of_invoice :
  recipient_email:string ->
  ?recipient_name:string ->
  action_url:string ->
  billing_url:string ->
  event_id:string ->
  Store.invoice ->
  payment_action_required_payload

val payment_action_required :
  payment_action_required_payload Camavel.Mail.Mailable.t
(** Sensitive SCA/3DS recovery mailable named
    ["facture.payment_action_required"] with
    [idempotency_key = "facture:action_required:" ^ p.event_id]. *)

(** {1 Outbox registration} *)

val register_all :
  Camavel_db.Jobs.Registry.t ->
  config:Camavel.Config.t ->
  mail:Camavel.Mail.t ->
  ?claim_stale_after_s:float ->
  unit ->
  unit
(** Registers {!payment_receipt}, {!payment_failed}, and
    {!payment_action_required} on [registry] via [Camavel.Mail.Outbox.register].
*)
