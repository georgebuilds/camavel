(* MIT License. Shared zero-PPX Inertia/JSON contracts for /settings/billing. *)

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

val billing_state_dto : billing_state_dto Camavel_shared.Contract.t
val payment_method_dto : payment_method_dto Camavel_shared.Contract.t
val subscription_item_dto : subscription_item_dto Camavel_shared.Contract.t

val subscription_summary_dto :
  subscription_summary_dto Camavel_shared.Contract.t

val confirming_session_dto : confirming_session_dto Camavel_shared.Contract.t
val invoice_row_dto : invoice_row_dto Camavel_shared.Contract.t
val plan_option_dto : plan_option_dto Camavel_shared.Contract.t
val billing_settings_props : billing_settings_props Camavel_shared.Contract.t
val all : Camavel_shared.Contract.any list
