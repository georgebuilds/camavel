(* MIT License. Subscription domain types and entitlement predicates. *)

type status =
  | Incomplete
  | Incomplete_expired
  | Trialing
  | Active
  | Past_due
  | Canceled
  | Unpaid
  | Paused

let status_to_string = function
  | Incomplete -> "incomplete"
  | Incomplete_expired -> "incomplete_expired"
  | Trialing -> "trialing"
  | Active -> "active"
  | Past_due -> "past_due"
  | Canceled -> "canceled"
  | Unpaid -> "unpaid"
  | Paused -> "paused"

let status_of_string = function
  | "incomplete" -> Some Incomplete
  | "incomplete_expired" -> Some Incomplete_expired
  | "trialing" -> Some Trialing
  | "active" -> Some Active
  | "past_due" -> Some Past_due
  | "canceled" -> Some Canceled
  | "unpaid" -> Some Unpaid
  | "paused" -> Some Paused
  | _ -> None

let equal_status a b = a = b
let pp_status fmt s = Format.pp_print_string fmt (status_to_string s)

type billing_scheme = Licensed | Metered

let billing_scheme_to_string = function
  | Licensed -> "licensed"
  | Metered -> "metered"

let billing_scheme_of_string = function
  | "licensed" -> Some Licensed
  | "metered" -> Some Metered
  | _ -> None

let equal_billing_scheme a b = a = b

let pp_billing_scheme fmt s =
  Format.pp_print_string fmt (billing_scheme_to_string s)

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

let default_name = "default"
let is_active sub = sub.stripe_status = Active

let on_trial ~now sub =
  match (sub.stripe_status, sub.trial_ends_at) with
  | Trialing, Some ends_at -> Ptime.compare now ends_at < 0
  | Trialing, None -> true
  | _ -> false

let on_generic_trial ~now ~trial_ends_at =
  match trial_ends_at with
  | Some ends_at -> Ptime.compare now ends_at < 0
  | None -> false

let effective_ends_at sub =
  match sub.ends_at with
  | Some _ as e -> e
  | None ->
      if sub.cancel_at_period_end then
        match sub.current_period_end with
        | Some _ as e -> e
        | None -> sub.trial_ends_at
      else None

let on_grace_period ~now sub =
  if not sub.cancel_at_period_end then false
  else
    match sub.stripe_status with
    | Active | Trialing -> (
        match effective_ends_at sub with
        | Some ends_at -> Ptime.compare now ends_at < 0
        | None -> false)
    | Incomplete | Incomplete_expired | Past_due | Canceled | Unpaid | Paused ->
        false

let can_resume ~now sub = on_grace_period ~now sub

let has_ended ~now sub =
  match sub.stripe_status with
  | Canceled | Incomplete_expired -> true
  | _ -> (
      if not sub.cancel_at_period_end then false
      else
        match effective_ends_at sub with
        | Some ends_at -> Ptime.compare now ends_at >= 0
        | None -> false)

let is_multi_item sub = List.length sub.items > 1

let find_item_by_price price sub =
  List.find_opt
    (fun (it : item) -> Ids.Price_id.equal it.stripe_price_id price)
    sub.items

let find_item_by_id item_id sub =
  List.find_opt
    (fun (it : item) ->
      Ids.Subscription_item_id.equal it.stripe_item_id item_id)
    sub.items

let quantity_for_price price sub =
  match find_item_by_price price sub with
  | Some it -> it.quantity
  | None -> (
      match sub.primary_price_id with
      | Some p when Ids.Price_id.equal p price && sub.items = [] -> sub.quantity
      | _ -> None)

let total_licensed_quantity sub =
  match sub.items with
  | [] -> Option.value ~default:0 sub.quantity
  | items ->
      List.fold_left
        (fun acc (it : item) ->
          match (it.billing_scheme, it.quantity) with
          | Licensed, Some q when q > 0 -> acc + q
          | _ -> acc)
        0 items

let has_price price sub =
  let primary_matches =
    match sub.primary_price_id with
    | Some p -> Ids.Price_id.equal p price
    | None -> false
  in
  primary_matches
  || List.exists
       (fun item -> Ids.Price_id.equal item.stripe_price_id price)
       sub.items

let valid ?(allow_grace = true) ?(allow_past_due = false) ~now sub =
  match sub.stripe_status with
  | Active ->
      if sub.cancel_at_period_end then allow_grace && on_grace_period ~now sub
      else true
  | Trialing ->
      if sub.cancel_at_period_end then allow_grace && on_grace_period ~now sub
      else on_trial ~now sub
  | Past_due -> allow_past_due
  | Incomplete | Incomplete_expired | Canceled | Unpaid | Paused -> false

let opt_equal eq a b =
  match (a, b) with None, None -> true | Some x, Some y -> eq x y | _ -> false

let equal_item (a : item) (b : item) =
  String.equal a.id b.id
  && String.equal a.subscription_id b.subscription_id
  && Ids.Subscription_item_id.equal a.stripe_item_id b.stripe_item_id
  && Ids.Product_id.equal a.stripe_product_id b.stripe_product_id
  && Ids.Price_id.equal a.stripe_price_id b.stripe_price_id
  && equal_billing_scheme a.billing_scheme b.billing_scheme
  && opt_equal String.equal a.meter_event_name b.meter_event_name
  && opt_equal Int.equal a.quantity b.quantity
  && Ptime.equal a.created_at b.created_at
  && Ptime.equal a.updated_at b.updated_at

let equal a b =
  String.equal a.id b.id
  && String.equal a.customer_id b.customer_id
  && String.equal a.subscription_name b.subscription_name
  && Ids.Subscription_id.equal a.stripe_subscription_id b.stripe_subscription_id
  && equal_status a.stripe_status b.stripe_status
  && opt_equal Ids.Price_id.equal a.primary_price_id b.primary_price_id
  && opt_equal Int.equal a.quantity b.quantity
  && Money.Currency.equal a.currency b.currency
  && opt_equal Ptime.equal a.trial_ends_at b.trial_ends_at
  && opt_equal Ptime.equal a.current_period_start b.current_period_start
  && opt_equal Ptime.equal a.current_period_end b.current_period_end
  && Bool.equal a.cancel_at_period_end b.cancel_at_period_end
  && opt_equal Ptime.equal a.ends_at b.ends_at
  && opt_equal Ptime.equal a.canceled_at b.canceled_at
  && opt_equal Ids.Invoice_id.equal a.latest_invoice_id b.latest_invoice_id
  && Ptime.equal a.stripe_synced_at b.stripe_synced_at
  && Ptime.equal a.created_at b.created_at
  && Ptime.equal a.updated_at b.updated_at
  && List.length a.items = List.length b.items
  && List.for_all2 equal_item a.items b.items

let pp fmt sub =
  Format.fprintf fmt "Subscription{id=%a; name=%s; status=%a}"
    Ids.Subscription_id.pp sub.stripe_subscription_id sub.subscription_name
    pp_status sub.stripe_status
