(* MIT License. Pure zero-PPX Camavel_html views for /html/settings/billing. *)

type view_model = {
  props : Starter_shared.Billing_contract.billing_settings_props;
  principal : Camavel_http.Session.Principal.t;
  csrf_token : Camavel_http.Csrf.token;
}

val render_page : view_model -> string
val render_panel : view_model -> Camavel_html.node
