(** Camavel Facture: optional first-party Stripe billing for Camavel.

    Provides dual-owner ([User] and [Organization]) customer storage, exact
    minor-unit {!Money}, branded Stripe {!Ids}, persisted Checkout reservation
    idempotency, multi-item subscription lifecycle mutations, hosted Stripe
    Billing Portal redirects, hosted invoice and receipt links, Stripe Tax and
    Tax ID management, Billing Meters usage ingestion, PII-minimized webhook
    deduplication, transactional [Camavel_db.Jobs] reconciliation with dunning
    hooks and typed {!Mailables}, GDPR {!Privacy} unlinking, retention {!Prune}
    helpers, and compile-time fail-closed route entitlement gating via
    {!Middleware.billing_scope}.

    Payment collection in v1 uses hosted Stripe Checkout and hosted Stripe
    Billing Portal redirects so host applications remain in PCI-DSS v4.0.1 SAQ A
    posture. This package provides technical integration tooling only and does
    not provide legal, tax, accounting, or statutory e-invoicing compliance
    advice.

    Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel
    Holdings Inc. *)

(** {1 Modules} *)

module Ids = Ids
module Money = Money
module Billable = Billable
module Subscription = Subscription
module Store = Store
module Entitlement = Entitlement
module Privacy = Privacy
module Prune = Prune
module Mailables = Mailables
module Stripe_client = Stripe_client
module Config_check = Config_check
module Stripe = Stripe
module Middleware = Middleware

(** {1 Fail-closed entitlement scopes} *)

type 'env entitled = 'env Middleware.entitled

val requires :
  Entitlement.requirement -> 'env Camavel_http.Router.entry -> 'env entitled
(** Attaches an entitlement requirement to one route entry. *)

val billing_scope :
  ?prefix:string ->
  ?middleware:Camavel_http.Middleware.t list ->
  service:Stripe.service ->
  ?load_principal:
    (Camavel_http.Request.t -> Camavel_http.Session.Principal.t option) ->
  owner_of_principal:(Camavel_http.Session.Principal.t -> Billable.owner) ->
  ?on_unauthenticated:(Camavel_http.Request.t -> Camavel_http.Response.t) ->
  ?on_unentitled:
    (Entitlement.requirement ->
    Camavel_http.Request.t ->
    Camavel_http.Response.t) ->
  'env entitled list ->
  'env Camavel_http.Router.entry
(** Wraps entitled routes in fail-closed billing entitlement verification. A
    bare [Camavel_http.Router.entry] does not typecheck here. *)
