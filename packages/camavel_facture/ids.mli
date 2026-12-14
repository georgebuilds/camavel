(** Branded opaque Stripe and billing identifiers.

    Each identifier validates its expected prefix and printable ASCII character
    range so distinct entity IDs cannot be mixed at compile time. *)

(** {1 Signature} *)

module type S = sig
  include Camavel_shared.Ids.BRANDED_ID

  val of_string_exn : string -> t
  (** Parses a valid identifier or raises [Invalid_argument]. *)

  val pp : Format.formatter -> t -> unit
end

(** {1 Stripe entity identifiers} *)

module Customer_id : S
(** Stripe customer identifier prefixed with ["cus_"]. *)

module Subscription_id : S
(** Stripe subscription identifier prefixed with ["sub_"]. *)

module Subscription_item_id : S
(** Stripe subscription item identifier prefixed with ["si_"]. *)

module Checkout_session_id : S
(** Stripe Checkout Session identifier prefixed with ["cs_"]. *)

module Invoice_id : S
(** Stripe invoice identifier prefixed with ["in_"]. *)

module Payment_intent_id : S
(** Stripe PaymentIntent identifier prefixed with ["pi_"]. *)

module Event_id : S
(** Stripe webhook event identifier prefixed with ["evt_"]. *)

module Product_id : S
(** Stripe product identifier prefixed with ["prod_"]. *)

module Price_id : S
(** Stripe price identifier prefixed with ["price_"] or legacy ["plan_"]. *)

module Portal_session_id : S
(** Stripe Billing Portal session identifier prefixed with ["bps_"]. *)

module Portal_configuration_id : S
(** Stripe Billing Portal configuration identifier prefixed with ["bpc_"]. *)

module Tax_id_id : S
(** Stripe customer Tax ID identifier prefixed with ["txi_"]. *)

module Idempotency_key : S
(** Non-empty printable ASCII Stripe [Idempotency-Key] value (max 255 bytes). *)
