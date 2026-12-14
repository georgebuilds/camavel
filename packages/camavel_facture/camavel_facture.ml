(* MIT License. Camavel Facture: optional first-party Stripe billing for Camavel.
   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel Holdings Inc. *)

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

type 'env entitled = 'env Middleware.entitled

let requires = Middleware.requires
let billing_scope = Middleware.billing_scope
