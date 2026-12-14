(* MIT License. Shared zero-PPX Inertia/JSON contracts for /settings/billing. *)

module Contract = Camavel_shared.Contract

type billing_state_dto =
  | Active
  | Trialing
  | Confirming
  | Past_due
  | Grace
  | Empty

type payment_method_dto = {
  kind : string option;
  brand : string option;
  last4 : string option;
  exp_month : Ids.Int32_count.t option;
  exp_year : Ids.Int32_count.t option;
}

type subscription_item_dto = {
  stripe_item_id : string;
  price_id : string;
  product_id : string;
  billing_scheme : string;
  quantity : Ids.Int32_count.t option;
}

type subscription_summary_dto = {
  stripe_subscription_id : string;
  subscription_name : string;
  plan_label : string;
  price_formatted : string;
  status : string;
  currency : string;
  quantity : Ids.Int32_count.t option;
  items : subscription_item_dto list;
  current_period_end : string option;
  trial_ends_at : string option;
  ends_at : string option;
  cancel_at_period_end : bool;
  latest_invoice_id : string option;
}

type confirming_session_dto = {
  stripe_session_id : string;
  expected_plan_label : string;
  expected_amount_formatted : string option;
  checked_at : string;
}

type invoice_row_dto = {
  stripe_invoice_id : string;
  number : string;
  description : string;
  status : string;
  total_formatted : string;
  tax_formatted : string option;
  created_at : string;
  is_action_required : bool;
}

type plan_option_dto = {
  price_id : string;
  name : string;
  price_formatted : string;
  summary : string;
  trial_days : Ids.Int32_count.t option;
  is_primary : bool;
}

type billing_settings_props = {
  state : billing_state_dto;
  billing_enabled : bool;
  flash_notice : string option;
  flash_error : string option;
  subscription : subscription_summary_dto option;
  generic_trial_ends_at : string option;
  payment_method : payment_method_dto option;
  confirming : confirming_session_dto option;
  invoices : invoice_row_dto list;
  plans : plan_option_dto list;
  active_swap_target_price_id : string option;
  active_swap_target_label : string option;
  checkout_url : string;
  portal_url : string;
  swap_url : string;
  quantity_url : string;
  cancel_url : string;
  resume_url : string;
  refresh_url : string;
  html_companion_url : string;
}

let billing_state_dto =
  Contract.variant ~name:"BillingStateDto" ~discriminator:"kind"
    [
      Contract.case ~tag:"active" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Active)
        ~project:(function Active -> Some () | _ -> None);
      Contract.case ~tag:"trialing" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Trialing)
        ~project:(function Trialing -> Some () | _ -> None);
      Contract.case ~tag:"confirming" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Confirming)
        ~project:(function Confirming -> Some () | _ -> None);
      Contract.case ~tag:"past_due" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Past_due)
        ~project:(function Past_due -> Some () | _ -> None);
      Contract.case ~tag:"grace" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Grace)
        ~project:(function Grace -> Some () | _ -> None);
      Contract.case ~tag:"empty" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Empty)
        ~project:(function Empty -> Some () | _ -> None);
    ]

let payment_method_dto =
  Contract.object_ ~name:"PaymentMethodDto"
    (Contract.Obj.make (fun kind brand last4 exp_month exp_year ->
         { kind; brand; last4; exp_month; exp_year })
    |> Contract.Obj.field "kind" (Contract.option Contract.string)
         (fun (p : payment_method_dto) -> p.kind)
    |> Contract.Obj.field "brand" (Contract.option Contract.string)
         (fun (p : payment_method_dto) -> p.brand)
    |> Contract.Obj.field "last4" (Contract.option Contract.string)
         (fun (p : payment_method_dto) -> p.last4)
    |> Contract.Obj.field "exp_month" (Contract.option Contract.int32_count)
         (fun (p : payment_method_dto) -> p.exp_month)
    |> Contract.Obj.field "exp_year" (Contract.option Contract.int32_count)
         (fun (p : payment_method_dto) -> p.exp_year))

let subscription_item_dto =
  Contract.object_ ~name:"SubscriptionItemDto"
    (Contract.Obj.make
       (fun stripe_item_id price_id product_id billing_scheme quantity ->
         { stripe_item_id; price_id; product_id; billing_scheme; quantity })
    |> Contract.Obj.field "stripe_item_id" Contract.string
         (fun (i : subscription_item_dto) -> i.stripe_item_id)
    |> Contract.Obj.field "price_id" Contract.string
         (fun (i : subscription_item_dto) -> i.price_id)
    |> Contract.Obj.field "product_id" Contract.string
         (fun (i : subscription_item_dto) -> i.product_id)
    |> Contract.Obj.field "billing_scheme" Contract.string
         (fun (i : subscription_item_dto) -> i.billing_scheme)
    |> Contract.Obj.field "quantity" (Contract.option Contract.int32_count)
         (fun (i : subscription_item_dto) -> i.quantity))

let subscription_summary_dto =
  Contract.object_ ~name:"SubscriptionSummaryDto"
    (Contract.Obj.make
       (fun
         stripe_subscription_id
         subscription_name
         plan_label
         price_formatted
         status
         currency
         quantity
         items
         current_period_end
         trial_ends_at
         ends_at
         cancel_at_period_end
         latest_invoice_id
       ->
         {
           stripe_subscription_id;
           subscription_name;
           plan_label;
           price_formatted;
           status;
           currency;
           quantity;
           items;
           current_period_end;
           trial_ends_at;
           ends_at;
           cancel_at_period_end;
           latest_invoice_id;
         })
    |> Contract.Obj.field "stripe_subscription_id" Contract.string
         (fun (s : subscription_summary_dto) -> s.stripe_subscription_id)
    |> Contract.Obj.field "subscription_name" Contract.string
         (fun (s : subscription_summary_dto) -> s.subscription_name)
    |> Contract.Obj.field "plan_label" Contract.string
         (fun (s : subscription_summary_dto) -> s.plan_label)
    |> Contract.Obj.field "price_formatted" Contract.string
         (fun (s : subscription_summary_dto) -> s.price_formatted)
    |> Contract.Obj.field "status" Contract.string
         (fun (s : subscription_summary_dto) -> s.status)
    |> Contract.Obj.field "currency" Contract.string
         (fun (s : subscription_summary_dto) -> s.currency)
    |> Contract.Obj.field "quantity" (Contract.option Contract.int32_count)
         (fun (s : subscription_summary_dto) -> s.quantity)
    |> Contract.Obj.field "items" (Contract.list subscription_item_dto)
         (fun (s : subscription_summary_dto) -> s.items)
    |> Contract.Obj.field "current_period_end" (Contract.option Contract.string)
         (fun (s : subscription_summary_dto) -> s.current_period_end)
    |> Contract.Obj.field "trial_ends_at" (Contract.option Contract.string)
         (fun (s : subscription_summary_dto) -> s.trial_ends_at)
    |> Contract.Obj.field "ends_at" (Contract.option Contract.string)
         (fun (s : subscription_summary_dto) -> s.ends_at)
    |> Contract.Obj.field "cancel_at_period_end" Contract.bool
         (fun (s : subscription_summary_dto) -> s.cancel_at_period_end)
    |> Contract.Obj.field "latest_invoice_id" (Contract.option Contract.string)
         (fun (s : subscription_summary_dto) -> s.latest_invoice_id))

let confirming_session_dto =
  Contract.object_ ~name:"ConfirmingSessionDto"
    (Contract.Obj.make
       (fun
         stripe_session_id
         expected_plan_label
         expected_amount_formatted
         checked_at
       ->
         {
           stripe_session_id;
           expected_plan_label;
           expected_amount_formatted;
           checked_at;
         })
    |> Contract.Obj.field "stripe_session_id" Contract.string
         (fun (c : confirming_session_dto) -> c.stripe_session_id)
    |> Contract.Obj.field "expected_plan_label" Contract.string
         (fun (c : confirming_session_dto) -> c.expected_plan_label)
    |> Contract.Obj.field "expected_amount_formatted"
         (Contract.option Contract.string) (fun (c : confirming_session_dto) ->
           c.expected_amount_formatted)
    |> Contract.Obj.field "checked_at" Contract.string
         (fun (c : confirming_session_dto) -> c.checked_at))

let invoice_row_dto =
  Contract.object_ ~name:"InvoiceRowDto"
    (Contract.Obj.make
       (fun
         stripe_invoice_id
         number
         description
         status
         total_formatted
         tax_formatted
         created_at
         is_action_required
       ->
         {
           stripe_invoice_id;
           number;
           description;
           status;
           total_formatted;
           tax_formatted;
           created_at;
           is_action_required;
         })
    |> Contract.Obj.field "stripe_invoice_id" Contract.string
         (fun (i : invoice_row_dto) -> i.stripe_invoice_id)
    |> Contract.Obj.field "number" Contract.string (fun (i : invoice_row_dto) ->
        i.number)
    |> Contract.Obj.field "description" Contract.string
         (fun (i : invoice_row_dto) -> i.description)
    |> Contract.Obj.field "status" Contract.string (fun (i : invoice_row_dto) ->
        i.status)
    |> Contract.Obj.field "total_formatted" Contract.string
         (fun (i : invoice_row_dto) -> i.total_formatted)
    |> Contract.Obj.field "tax_formatted" (Contract.option Contract.string)
         (fun (i : invoice_row_dto) -> i.tax_formatted)
    |> Contract.Obj.field "created_at" Contract.string
         (fun (i : invoice_row_dto) -> i.created_at)
    |> Contract.Obj.field "is_action_required" Contract.bool
         (fun (i : invoice_row_dto) -> i.is_action_required))

let plan_option_dto =
  Contract.object_ ~name:"PlanOptionDto"
    (Contract.Obj.make
       (fun price_id name price_formatted summary trial_days is_primary ->
         { price_id; name; price_formatted; summary; trial_days; is_primary })
    |> Contract.Obj.field "price_id" Contract.string
         (fun (p : plan_option_dto) -> p.price_id)
    |> Contract.Obj.field "name" Contract.string (fun (p : plan_option_dto) ->
        p.name)
    |> Contract.Obj.field "price_formatted" Contract.string
         (fun (p : plan_option_dto) -> p.price_formatted)
    |> Contract.Obj.field "summary" Contract.string
         (fun (p : plan_option_dto) -> p.summary)
    |> Contract.Obj.field "trial_days" (Contract.option Contract.int32_count)
         (fun (p : plan_option_dto) -> p.trial_days)
    |> Contract.Obj.field "is_primary" Contract.bool
         (fun (p : plan_option_dto) -> p.is_primary))

let billing_settings_props =
  Contract.object_ ~name:"BillingSettingsProps"
    (Contract.Obj.make
       (fun
         state
         billing_enabled
         flash_notice
         flash_error
         subscription
         generic_trial_ends_at
         payment_method
         confirming
         invoices
         plans
         active_swap_target_price_id
         active_swap_target_label
         checkout_url
         portal_url
         swap_url
         quantity_url
         cancel_url
         resume_url
         refresh_url
         html_companion_url
       ->
         {
           state;
           billing_enabled;
           flash_notice;
           flash_error;
           subscription;
           generic_trial_ends_at;
           payment_method;
           confirming;
           invoices;
           plans;
           active_swap_target_price_id;
           active_swap_target_label;
           checkout_url;
           portal_url;
           swap_url;
           quantity_url;
           cancel_url;
           resume_url;
           refresh_url;
           html_companion_url;
         })
    |> Contract.Obj.field "state" billing_state_dto
         (fun (p : billing_settings_props) -> p.state)
    |> Contract.Obj.field "billing_enabled" Contract.bool
         (fun (p : billing_settings_props) -> p.billing_enabled)
    |> Contract.Obj.field "flash_notice" (Contract.option Contract.string)
         (fun (p : billing_settings_props) -> p.flash_notice)
    |> Contract.Obj.field "flash_error" (Contract.option Contract.string)
         (fun (p : billing_settings_props) -> p.flash_error)
    |> Contract.Obj.field "subscription"
         (Contract.option subscription_summary_dto)
         (fun (p : billing_settings_props) -> p.subscription)
    |> Contract.Obj.field "generic_trial_ends_at"
         (Contract.option Contract.string) (fun (p : billing_settings_props) ->
           p.generic_trial_ends_at)
    |> Contract.Obj.field "payment_method" (Contract.option payment_method_dto)
         (fun (p : billing_settings_props) -> p.payment_method)
    |> Contract.Obj.field "confirming" (Contract.option confirming_session_dto)
         (fun (p : billing_settings_props) -> p.confirming)
    |> Contract.Obj.field "invoices" (Contract.list invoice_row_dto)
         (fun (p : billing_settings_props) -> p.invoices)
    |> Contract.Obj.field "plans" (Contract.list plan_option_dto)
         (fun (p : billing_settings_props) -> p.plans)
    |> Contract.Obj.field "active_swap_target_price_id"
         (Contract.option Contract.string) (fun (p : billing_settings_props) ->
           p.active_swap_target_price_id)
    |> Contract.Obj.field "active_swap_target_label"
         (Contract.option Contract.string) (fun (p : billing_settings_props) ->
           p.active_swap_target_label)
    |> Contract.Obj.field "checkout_url" Contract.string
         (fun (p : billing_settings_props) -> p.checkout_url)
    |> Contract.Obj.field "portal_url" Contract.string
         (fun (p : billing_settings_props) -> p.portal_url)
    |> Contract.Obj.field "swap_url" Contract.string
         (fun (p : billing_settings_props) -> p.swap_url)
    |> Contract.Obj.field "quantity_url" Contract.string
         (fun (p : billing_settings_props) -> p.quantity_url)
    |> Contract.Obj.field "cancel_url" Contract.string
         (fun (p : billing_settings_props) -> p.cancel_url)
    |> Contract.Obj.field "resume_url" Contract.string
         (fun (p : billing_settings_props) -> p.resume_url)
    |> Contract.Obj.field "refresh_url" Contract.string
         (fun (p : billing_settings_props) -> p.refresh_url)
    |> Contract.Obj.field "html_companion_url" Contract.string
         (fun (p : billing_settings_props) -> p.html_companion_url))

let all =
  [
    Contract.Any billing_state_dto;
    Contract.Any payment_method_dto;
    Contract.Any subscription_item_dto;
    Contract.Any subscription_summary_dto;
    Contract.Any confirming_session_dto;
    Contract.Any invoice_row_dto;
    Contract.Any plan_option_dto;
    Contract.Any billing_settings_props;
  ]
