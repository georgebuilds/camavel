(** Subscription domain records, Stripe lifecycle states, and entitlement
    predicates. *)

(** {1 Status and billing scheme} *)

type status =
  | Incomplete
  | Incomplete_expired
  | Trialing
  | Active
  | Past_due
  | Canceled
  | Unpaid
  | Paused

val status_to_string : status -> string
val status_of_string : string -> status option
val equal_status : status -> status -> bool
val pp_status : Format.formatter -> status -> unit

type billing_scheme = Licensed | Metered

val billing_scheme_to_string : billing_scheme -> string
val billing_scheme_of_string : string -> billing_scheme option
val equal_billing_scheme : billing_scheme -> billing_scheme -> bool
val pp_billing_scheme : Format.formatter -> billing_scheme -> unit

(** {1 Subscription records} *)

type item = {
  id : string;
  subscription_id : string;
  stripe_item_id : Ids.Subscription_item_id.t;
  stripe_product_id : Ids.Product_id.t;
  stripe_price_id : Ids.Price_id.t;
  billing_scheme : billing_scheme;
  meter_event_name : string option;
  quantity : int option;
  created_at : Ptime.t;
  updated_at : Ptime.t;
}

type t = {
  id : string;
  customer_id : string;
  subscription_name : string;
  stripe_subscription_id : Ids.Subscription_id.t;
  stripe_status : status;
  primary_price_id : Ids.Price_id.t option;
  quantity : int option;
  currency : Money.Currency.t;
  trial_ends_at : Ptime.t option;
  current_period_start : Ptime.t option;
  current_period_end : Ptime.t option;
  cancel_at_period_end : bool;
  ends_at : Ptime.t option;
  canceled_at : Ptime.t option;
  latest_invoice_id : Ids.Invoice_id.t option;
  stripe_synced_at : Ptime.t;
  created_at : Ptime.t;
  updated_at : Ptime.t;
  items : item list;
}

(** {1 Lifecycle predicates} *)

val default_name : string
(** Equal to ["default"]. *)

val is_active : t -> bool
(** [true] when [stripe_status = Active]. *)

val on_trial : now:Ptime.t -> t -> bool
(** [true] when [stripe_status = Trialing] and [trial_ends_at] is either unset
    or strictly after [now]. *)

val on_generic_trial : now:Ptime.t -> trial_ends_at:Ptime.t option -> bool
(** [true] when a cardless customer-level [trial_ends_at] timestamp is strictly
    after [now]. *)

val on_grace_period : now:Ptime.t -> t -> bool
(** [true] when [cancel_at_period_end] is set, [stripe_status] is [Active] or
    [Trialing], and [ends_at] is strictly after [now]. *)

val can_resume : now:Ptime.t -> t -> bool
(** [true] when the subscription can be resumed without a new Checkout Session
    (equivalent to {!on_grace_period}). *)

val has_ended : now:Ptime.t -> t -> bool
(** [true] when [stripe_status] is [Canceled] or [Incomplete_expired], or when a
    scheduled cancellation cutoff has been reached ([now >= ends_at]). *)

val effective_ends_at : t -> Ptime.t option
(** Returns [ends_at] when set, or [current_period_end] (falling back to
    [trial_ends_at]) when [cancel_at_period_end] is set. *)

val is_multi_item : t -> bool
(** [true] when the subscription carries more than one item in [items]. *)

val find_item_by_price : Ids.Price_id.t -> t -> item option
(** Finds the first item matching [price] in [items]. *)

val find_item_by_id : Ids.Subscription_item_id.t -> t -> item option
(** Finds the item with the given Stripe [si_] identifier in [items]. *)

val quantity_for_price : Ids.Price_id.t -> t -> int option
(** Returns the quantity of the item matching [price], falling back to the
    single-item [quantity] column when [items] is empty and [primary_price_id]
    matches [price]. *)

val total_licensed_quantity : t -> int
(** Sums licensed seat quantities across all [items], falling back to [quantity]
    when [items] is empty. *)

val has_price : Ids.Price_id.t -> t -> bool
(** [true] when [primary_price_id] or any item in [items] matches the given
    price identifier. *)

val valid :
  ?allow_grace:bool -> ?allow_past_due:bool -> now:Ptime.t -> t -> bool
(** Returns [true] when the subscription grants access at [now]:
    - [Active] (or [Active] in a scheduled cancellation grace period when
      [allow_grace = true]),
    - [Trialing] while {!on_trial} holds (respecting [allow_grace] if
      cancellation is scheduled),
    - [Past_due] only when [allow_past_due = true] (defaults to [false]).

    Always returns [false] for [Incomplete], [Incomplete_expired], [Canceled],
    [Unpaid], and [Paused]. [allow_grace] defaults to [true]. *)

val equal_item : item -> item -> bool
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
