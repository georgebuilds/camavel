(* MIT License. Starter controllers for the 6-state /settings/billing surface,
   hosted Checkout & Billing Portal redirects, lifecycle mutations, and Stripe
   webhooks. Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or
   Laravel Holdings Inc. *)

module Http = Camavel_http
module Html = Camavel_html
module Inertia = Camavel_inertia
module Route = Camavel_shared.Route
module Facture = Camavel_facture
module Web_paths = Starter_shared.Web_paths
module C = Starter_shared.Billing_contract

type plan_catalog_entry = {
  price_id : string;
  name : string;
  price_formatted : string;
  summary : string;
  trial_days : int option;
  is_primary : bool;
  swap_target_price_id : string option;
  swap_target_label : string option;
}

let default_plan_catalog : plan_catalog_entry list =
  [
    {
      price_id = "price_starter_monthly";
      name = "Starter Plan";
      price_formatted = "$12.00 USD / month";
      summary = "1 seat | Automatic tax calculated at Stripe Checkout";
      trial_days = None;
      is_primary = false;
      swap_target_price_id = Some "price_team_monthly";
      swap_target_label = Some "Upgrade to Team ($29/mo)";
    };
    {
      price_id = "price_team_monthly";
      name = "Team Plan";
      price_formatted = "$29.00 USD / month";
      summary = "Includes team seats | Cancel anytime in Stripe Billing Portal";
      trial_days = Some 14;
      is_primary = true;
      swap_target_price_id = Some "price_team_annual";
      swap_target_label = Some "Switch to Annual ($290/yr)";
    };
    {
      price_id = "price_team_annual";
      name = "Team Plan (Annual)";
      price_formatted = "$290.00 USD / year";
      summary = "Annual billing | Cancel anytime in Stripe Billing Portal";
      trial_days = None;
      is_primary = false;
      swap_target_price_id = Some "price_team_monthly";
      swap_target_label = Some "Switch to Monthly ($29/mo)";
    };
  ]

let public_plans_dto () : C.plan_option_dto list =
  default_plan_catalog
  |> List.filter (fun p -> not (String.equal p.price_id "price_team_annual"))
  |> List.map (fun p ->
      let trial_days =
        Option.bind p.trial_days (fun d ->
            Result.to_option (Starter_shared.Ids.Int32_count.of_int d))
      in
      {
        C.price_id = p.price_id;
        name =
          (match p.trial_days with
          | Some d -> Printf.sprintf "%s (%d-day trial)" p.name d
          | None -> p.name);
        price_formatted = p.price_formatted;
        summary = p.summary;
        trial_days;
        is_primary = p.is_primary;
      })

let find_catalog_plan price_id =
  List.find_opt (fun p -> String.equal p.price_id price_id) default_plan_catalog

let billing_settings_page =
  Inertia.Page.make ~component:"Settings/Billing"
    ~props:C.billing_settings_props

let now_ptime (ctx : Context.t) =
  match Ptime.of_float_s (Eio.Time.now ctx.env.clock) with
  | Some t -> t
  | None -> Ptime.epoch

let format_ptime_utc t = Ptime.to_rfc3339 ~tz_offset_s:0 t

let int32_opt = function
  | None -> None
  | Some n -> Result.to_option (Starter_shared.Ids.Int32_count.of_int n)

let read_input_fields req =
  let ct =
    Http.Request.header req "Content-Type"
    |> Option.value ~default:"" |> String.lowercase_ascii |> String.trim
  in
  if String.starts_with ~prefix:"application/json" ct then
    try
      match Yojson.Safe.from_string (Http.Request.body req) with
      | `Assoc fields ->
          List.filter_map
            (fun (k, v) ->
              match v with
              | `String s -> Some (k, [ s ])
              | `Int n -> Some (k, [ string_of_int n ])
              | `Bool b -> Some (k, [ string_of_bool b ])
              | _ -> None)
            fields
      | _ -> []
    with Yojson.Json_error _ -> []
  else Context.form_fields req

let field_opt fields name =
  match List.assoc_opt name fields with
  | Some (v :: _) when String.length (String.trim v) > 0 -> Some (String.trim v)
  | _ -> None

let safe_return_path fields =
  match field_opt fields "return_path" with
  | Some raw -> (
      match Http.Router.Web.sanitize_intended_target raw with
      | Some safe -> safe
      | None -> Route.url Web_paths.billing_settings ())
  | None -> Route.url Web_paths.billing_settings ()

let redirect_back ~req ~return_path =
  if Html.is_htmx req then
    Http.Response.empty Http.Status.ok |> Html.Hx.with_redirect return_path
  else Inertia.redirect ~req ~location:return_path

let redirect_external ~req url =
  let is_inertia =
    match Http.Request.header req "X-Inertia" with
    | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
    | None -> false
  in
  if is_inertia then
    Http.Response.empty Http.Status.conflict
    |> Http.Response.with_header "X-Inertia-Location" url
    |> Http.Response.add_vary "X-Inertia"
    |> Http.Response.with_header "Cache-Control" "no-store, private"
  else if Html.is_htmx req then
    Http.Response.empty Http.Status.ok
    |> Html.Hx.with_redirect url
    |> Http.Response.with_header "Cache-Control" "no-store, private"
  else
    Http.Response.redirect ~status:Http.Status.see_other url
    |> Http.Response.with_header "Cache-Control" "no-store, private"

let pop_flashes session =
  let items = Http.Session.pop_flash session in
  let find key =
    match List.assoc_opt key items with Some (`String s) -> Some s | _ -> None
  in
  (find "success", find "error")

let pick_primary_subscription ~now (subs : Facture.Subscription.t list) =
  let live =
    List.filter
      (fun (s : Facture.Subscription.t) ->
        not (Facture.Subscription.has_ended ~now s))
      subs
  in
  match
    List.find_opt
      (fun (s : Facture.Subscription.t) ->
        String.equal s.subscription_name Facture.Subscription.default_name)
      live
  with
  | Some s -> Some s
  | None -> List.nth_opt live 0

let subscription_primary_price_string (sub : Facture.Subscription.t) =
  match sub.primary_price_id with
  | Some p -> Some (Facture.Ids.Price_id.to_string p)
  | None -> (
      match sub.items with
      | first :: _ ->
          Some (Facture.Ids.Price_id.to_string first.stripe_price_id)
      | [] -> None)

let build_props (ctx : Context.t) (principal : Http.Session.Principal.t) req =
  let session = Context.session_exn req in
  let flash_notice, flash_error = pop_flashes session in
  let now = now_ptime ctx in
  let plans = public_plans_dto () in
  let base_urls =
    ( Route.url Web_paths.billing_checkout (),
      Route.url Web_paths.billing_portal (),
      Route.url Web_paths.billing_swap (),
      Route.url Web_paths.billing_quantity (),
      Route.url Web_paths.billing_cancel (),
      Route.url Web_paths.billing_resume (),
      Route.url Web_paths.billing_settings (),
      Route.url Web_paths.html_billing_settings () )
  in
  let ( checkout_url,
        portal_url,
        swap_url,
        quantity_url,
        cancel_url,
        resume_url,
        refresh_url,
        html_companion_url ) =
    base_urls
  in
  match ctx.billing with
  | None ->
      {
        C.state = C.Empty;
        billing_enabled = false;
        flash_notice;
        flash_error;
        subscription = None;
        generic_trial_ends_at = None;
        payment_method = None;
        confirming = None;
        invoices = [];
        plans;
        active_swap_target_price_id = None;
        active_swap_target_label = None;
        checkout_url;
        portal_url;
        swap_url;
        quantity_url;
        cancel_url;
        resume_url;
        refresh_url;
        html_companion_url;
      }
  | Some svc ->
      let owner = Facture.Billable.of_principal principal in
      let customer_opt =
        Facture.Store.find_customer_by_owner ctx.env.db owner
      in
      let subs, invoices_raw, open_checkout_opt =
        match customer_opt with
        | None -> ([], [], None)
        | Some cust ->
            ( Facture.Store.list_subscriptions_for_customer ctx.env.db
                ~customer_id:cust.id,
              Facture.Store.list_invoices_for_customer ctx.env.db
                ~customer_id:cust.id ~limit:20 (),
              Facture.Store.find_latest_open_checkout_for_customer ctx.env.db
                ~customer_id:cust.id ~now )
      in
      let payment_method =
        Option.map
          (fun (cust : Facture.Store.customer) ->
            {
              C.kind = cust.pm_kind;
              brand = cust.pm_brand;
              last4 = cust.pm_last4;
              exp_month = int32_opt cust.pm_exp_month;
              exp_year = int32_opt cust.pm_exp_year;
            })
          customer_opt
      in
      let checkout_query = Http.Request.query_param req "checkout" in
      let session_id_query =
        Option.bind (Http.Request.query_param req "session_id") (fun raw ->
            Result.to_option (Facture.Ids.Checkout_session_id.of_string raw))
      in
      let confirming_cs_opt =
        match (checkout_query, session_id_query) with
        | Some "success", Some sid -> (
            match
              Facture.Stripe.Checkout.reconcile_return svc ~owner
                ~session_id:sid
            with
            | Facture.Stripe.Checkout.Pending_webhook cs -> Some cs
            | _ -> None)
        | Some "success", None -> open_checkout_opt
        | _ -> None
      in
      let active_sub_opt = pick_primary_subscription ~now subs in
      let sub_summary_opt, swap_target_price, swap_target_label =
        match active_sub_opt with
        | None -> (None, None, None)
        | Some sub ->
            let price_s = subscription_primary_price_string sub in
            let catalog_opt = Option.bind price_s find_catalog_plan in
            let plan_label =
              match catalog_opt with
              | Some p -> p.name
              | None -> Option.value ~default:"Workspace Plan" price_s
            in
            let price_formatted =
              match catalog_opt with
              | Some p -> p.price_formatted
              | None ->
                  String.uppercase_ascii
                    (Facture.Money.Currency.to_string sub.currency)
            in
            let items =
              List.map
                (fun (it : Facture.Subscription.item) ->
                  {
                    C.stripe_item_id =
                      Facture.Ids.Subscription_item_id.to_string
                        it.stripe_item_id;
                    price_id = Facture.Ids.Price_id.to_string it.stripe_price_id;
                    product_id =
                      Facture.Ids.Product_id.to_string it.stripe_product_id;
                    billing_scheme =
                      Facture.Subscription.billing_scheme_to_string
                        it.billing_scheme;
                    quantity = int32_opt it.quantity;
                  })
                sub.items
            in
            let total_qty = Facture.Subscription.total_licensed_quantity sub in
            let dto : C.subscription_summary_dto =
              {
                stripe_subscription_id =
                  Facture.Ids.Subscription_id.to_string
                    sub.stripe_subscription_id;
                subscription_name = sub.subscription_name;
                plan_label;
                price_formatted;
                status = Facture.Subscription.status_to_string sub.stripe_status;
                currency = Facture.Money.Currency.to_string sub.currency;
                quantity =
                  int32_opt
                    (if total_qty > 0 then Some total_qty else sub.quantity);
                items;
                current_period_end =
                  Option.map format_ptime_utc sub.current_period_end;
                trial_ends_at = Option.map format_ptime_utc sub.trial_ends_at;
                ends_at =
                  Option.map format_ptime_utc
                    (Facture.Subscription.effective_ends_at sub);
                cancel_at_period_end = sub.cancel_at_period_end;
                latest_invoice_id =
                  Option.map Facture.Ids.Invoice_id.to_string
                    sub.latest_invoice_id;
              }
            in
            let swap_price =
              Option.bind catalog_opt (fun p -> p.swap_target_price_id)
            in
            let swap_label =
              Option.bind catalog_opt (fun p -> p.swap_target_label)
            in
            (Some dto, swap_price, swap_label)
      in
      let confirming_dto_opt =
        Option.map
          (fun (cs : Facture.Store.checkout_session) ->
            let expected_amount_formatted =
              match (cs.expected_amount_minor, cs.currency) with
              | Some amt, Some curr ->
                  Some
                    (Facture.Money.format_display
                       (Facture.Money.make ~amount_minor:amt ~currency:curr))
              | _ -> None
            in
            {
              C.stripe_session_id =
                (match cs.stripe_session_id with
                | Some sid -> Facture.Ids.Checkout_session_id.to_string sid
                | None -> cs.id);
              expected_plan_label =
                Option.value ~default:"Workspace Subscription"
                  cs.subscription_name;
              expected_amount_formatted;
              checked_at = format_ptime_utc now;
            })
          confirming_cs_opt
      in
      let generic_trial_ends_at =
        match customer_opt with
        | Some cust
          when Facture.Subscription.on_generic_trial ~now
                 ~trial_ends_at:cust.trial_ends_at ->
            Option.map format_ptime_utc cust.trial_ends_at
        | _ -> None
      in
      let state, sub_summary_opt, swap_target_price, swap_target_label =
        let fallback_no_sub () =
          match generic_trial_ends_at with
          | Some _ -> (C.Trialing, None, None, None)
          | None -> (C.Empty, None, None, None)
        in
        match (confirming_dto_opt, active_sub_opt) with
        | Some _, _ ->
            (C.Confirming, sub_summary_opt, swap_target_price, swap_target_label)
        | None, Some sub when Facture.Subscription.has_ended ~now sub ->
            fallback_no_sub ()
        | None, Some sub -> (
            match sub.stripe_status with
            | Facture.Subscription.Past_due | Facture.Subscription.Incomplete ->
                ( C.Past_due,
                  sub_summary_opt,
                  swap_target_price,
                  swap_target_label )
            | (Facture.Subscription.Active | Facture.Subscription.Trialing)
              when Facture.Subscription.on_grace_period ~now sub ->
                (C.Grace, sub_summary_opt, swap_target_price, swap_target_label)
            | Facture.Subscription.Trialing
              when Facture.Subscription.on_trial ~now sub ->
                ( C.Trialing,
                  sub_summary_opt,
                  swap_target_price,
                  swap_target_label )
            | Facture.Subscription.Active when not sub.cancel_at_period_end ->
                (C.Active, sub_summary_opt, swap_target_price, swap_target_label)
            | _ -> fallback_no_sub ())
        | None, None -> fallback_no_sub ()
      in
      let invoices =
        List.map
          (fun (inv : Facture.Store.invoice) ->
            let total_formatted =
              Facture.Money.format_display
                (Facture.Money.make ~amount_minor:inv.total_minor
                   ~currency:inv.currency)
            in
            let tax_formatted =
              if Int64.compare inv.tax_minor 0L > 0 then
                Some
                  (Facture.Money.format_display
                     (Facture.Money.make ~amount_minor:inv.tax_minor
                        ~currency:inv.currency))
              else None
            in
            let is_action_required =
              inv.status = Facture.Store.Invoice_open
              && Int64.compare inv.amount_due_minor 0L > 0
            in
            {
              C.stripe_invoice_id =
                Facture.Ids.Invoice_id.to_string inv.stripe_invoice_id;
              number =
                Option.value
                  ~default:
                    (Facture.Ids.Invoice_id.to_string inv.stripe_invoice_id)
                  inv.number;
              description =
                (if Option.is_some inv.subscription_id then
                   "Subscription invoice"
                 else "One-time payment");
              status = Facture.Store.invoice_status_to_string inv.status;
              total_formatted;
              tax_formatted;
              created_at = format_ptime_utc inv.created_at;
              is_action_required;
            })
          invoices_raw
      in
      let flash_notice =
        match (flash_notice, checkout_query) with
        | (Some _ as f), _ -> f
        | None, Some "cancelled" ->
            Some "Checkout was canceled. No charge was made."
        | None, _ -> None
      in
      {
        C.state;
        billing_enabled = true;
        flash_notice;
        flash_error;
        subscription = sub_summary_opt;
        generic_trial_ends_at;
        payment_method;
        confirming = confirming_dto_opt;
        invoices;
        plans;
        active_swap_target_price_id = swap_target_price;
        active_swap_target_label = swap_target_label;
        checkout_url;
        portal_url;
        swap_url;
        quantity_url;
        cancel_url;
        resume_url;
        refresh_url;
        html_companion_url;
      }

let show (ctx : Context.t) principal () req =
  let session = Context.session_exn req in
  let props = build_props ctx principal req in
  Inertia.render ~config:ctx.inertia ~session ~req
    ~title:"Billing and Subscription" billing_settings_page props

let html_show (ctx : Context.t) principal () req =
  let session = Context.session_exn req in
  let csrf_token = Http.Csrf.token session in
  let props = build_props ctx principal req in
  let vm : Views.Billing_html.view_model = { props; principal; csrf_token } in
  if Html.is_htmx req then
    Http.Response.html Http.Status.ok
      (Html.to_string (Views.Billing_html.render_panel vm))
  else Http.Response.html Http.Status.ok (Views.Billing_html.render_page vm)

let require_billing_service (ctx : Context.t) session req ~return_path f =
  match ctx.billing with
  | None ->
      Http.Session.put_flash_message session ~level:`Error
        "Billing is not configured in this environment.";
      redirect_back ~req ~return_path
  | Some svc -> f svc

let start_checkout (ctx : Context.t) (principal : Http.Session.Principal.t) ()
    req =
  let session = Context.session_exn req in
  let fields = read_input_fields req in
  let return_path = safe_return_path fields in
  require_billing_service ctx session req ~return_path (fun svc ->
      let owner = Facture.Billable.of_principal principal in
      let existing =
        pick_primary_subscription ~now:(now_ptime ctx)
          (Facture.Store.list_subscriptions_for_owner ctx.env.db owner)
      in
      let price_raw =
        Option.value ~default:"price_team_monthly" (field_opt fields "price_id")
      in
      match find_catalog_plan price_raw with
      (* A stale page can still offer checkout. A second checkout would start a
         second paid subscription. *)
      | _ when Option.is_some existing ->
          Http.Session.put_flash_message session ~level:`Error
            "You already have a subscription. Change your plan here instead.";
          redirect_back ~req
            ~return_path:(Route.url Web_paths.billing_settings ())
      | None ->
          Http.Session.put_flash_message session ~level:`Error
            "Selected plan is not available.";
          redirect_back ~req ~return_path
      | Some plan -> (
          let price = Facture.Ids.Price_id.of_string_exn plan.price_id in
          let app_url = ctx.env.config.app_url in
          let trimmed =
            if String.ends_with ~suffix:"/" app_url then
              String.sub app_url 0 (String.length app_url - 1)
            else app_url
          in
          let base_return_path =
            match String.index_opt return_path '#' with
            | Some idx -> String.sub return_path 0 idx
            | None -> return_path
          in
          let query_sep =
            match String.index_opt base_return_path '?' with
            | None -> "?"
            | Some _ ->
                if
                  String.ends_with ~suffix:"?" base_return_path
                  || String.ends_with ~suffix:"&" base_return_path
                then ""
                else "&"
          in
          let success_url =
            trimmed ^ base_return_path ^ query_sep
            ^ "checkout=success&session_id={CHECKOUT_SESSION_ID}"
          in
          let cancel_url =
            trimmed ^ base_return_path ^ query_sep ^ "checkout=cancelled"
          in
          match
            Facture.Stripe.Checkout.start_subscription svc ~owner
              ~customer_email:principal.email
              ~items:
                [ Facture.Stripe.Checkout.Price { price; quantity = Some 1 } ]
              ?trial_days:plan.trial_days ~success_url ~cancel_url ()
          with
          | Ok started -> redirect_external ~req started.url
          | Error err ->
              Http.Session.put_flash_message session ~level:`Error
                (Facture.Stripe.Checkout.error_to_string err);
              redirect_back ~req ~return_path))

let open_portal (ctx : Context.t) (principal : Http.Session.Principal.t) () req
    =
  let session = Context.session_exn req in
  let fields = read_input_fields req in
  let return_path = safe_return_path fields in
  require_billing_service ctx session req ~return_path (fun svc ->
      let owner = Facture.Billable.of_principal principal in
      let now = now_ptime ctx in
      let flow =
        match field_opt fields "flow" with
        | Some "payment_method_update" ->
            Some Facture.Stripe.Portal.Payment_method_update
        | Some "subscription_cancel" -> (
            match
              pick_primary_subscription ~now
                (Facture.Store.list_subscriptions_for_owner ctx.env.db owner)
            with
            | Some sub ->
                Some
                  (Facture.Stripe.Portal.Subscription_cancel
                     sub.stripe_subscription_id)
            | None -> None)
        | Some "subscription_update" -> (
            match
              pick_primary_subscription ~now
                (Facture.Store.list_subscriptions_for_owner ctx.env.db owner)
            with
            | Some sub ->
                Some
                  (Facture.Stripe.Portal.Subscription_update
                     sub.stripe_subscription_id)
            | None -> None)
        | _ -> None
      in
      match
        Facture.Stripe.Portal.redirect svc ~owner
          ~app_url:ctx.env.config.app_url ~return_path ?flow ~req ()
      with
      | Ok resp -> resp
      | Error err ->
          Http.Session.put_flash_message session ~level:`Error
            (Facture.Stripe.Portal.error_to_string err);
          redirect_back ~req ~return_path)

let with_active_sub (ctx : Context.t) (principal : Http.Session.Principal.t)
    session req ~return_path f =
  require_billing_service ctx session req ~return_path (fun svc ->
      let owner = Facture.Billable.of_principal principal in
      let now = now_ptime ctx in
      match
        pick_primary_subscription ~now
          (Facture.Store.list_subscriptions_for_owner ctx.env.db owner)
      with
      | None ->
          Http.Session.put_flash_message session ~level:`Error
            "No active subscription found.";
          redirect_back ~req ~return_path
      | Some sub -> f svc owner sub)

let swap (ctx : Context.t) (principal : Http.Session.Principal.t) () req =
  let session = Context.session_exn req in
  let fields = read_input_fields req in
  let return_path = safe_return_path fields in
  with_active_sub ctx principal session req ~return_path (fun svc owner sub ->
      match Option.bind (field_opt fields "price_id") find_catalog_plan with
      | None ->
          Http.Session.put_flash_message session ~level:`Error
            "Requested target plan is not recognized.";
          redirect_back ~req ~return_path
      | Some plan -> (
          let proration_behavior =
            match field_opt fields "proration_behavior" with
            | Some "always_invoice" ->
                Facture.Stripe.Subscriptions.Always_invoice
            | Some "none" -> Facture.Stripe.Subscriptions.No_proration
            | _ -> Facture.Stripe.Subscriptions.Create_prorations
          in
          let price = Facture.Ids.Price_id.of_string_exn plan.price_id in
          match
            Facture.Stripe.Subscriptions.swap svc ~owner
              ~subscription_id:sub.stripe_subscription_id ~price
              ~proration_behavior ()
          with
          | Ok _ ->
              Http.Session.put_flash_message session ~level:`Success
                ("Switched subscription to " ^ plan.name ^ ".");
              redirect_back ~req ~return_path
          | Error err ->
              Http.Session.put_flash_message session ~level:`Error
                (Facture.Stripe.Subscriptions.error_to_string err);
              redirect_back ~req ~return_path))

let update_quantity (ctx : Context.t) (principal : Http.Session.Principal.t) ()
    req =
  let session = Context.session_exn req in
  let fields = read_input_fields req in
  let return_path = safe_return_path fields in
  with_active_sub ctx principal session req ~return_path (fun svc owner sub ->
      match Option.bind (field_opt fields "quantity") int_of_string_opt with
      | Some qty when qty >= 1 && qty <= 1000 -> (
          match
            Facture.Stripe.Subscriptions.update_quantity svc ~owner
              ~subscription_id:sub.stripe_subscription_id ~quantity:qty ()
          with
          | Ok _ ->
              Http.Session.put_flash_message session ~level:`Success
                (Printf.sprintf "Updated seat quantity to %d." qty);
              redirect_back ~req ~return_path
          | Error err ->
              Http.Session.put_flash_message session ~level:`Error
                (Facture.Stripe.Subscriptions.error_to_string err);
              redirect_back ~req ~return_path)
      | _ ->
          Http.Session.put_flash_message session ~level:`Error
            "Seat quantity must be between 1 and 1000.";
          redirect_back ~req ~return_path)

let cancel (ctx : Context.t) (principal : Http.Session.Principal.t) () req =
  let session = Context.session_exn req in
  let fields = read_input_fields req in
  let return_path = safe_return_path fields in
  with_active_sub ctx principal session req ~return_path (fun svc owner sub ->
      match
        Facture.Stripe.Subscriptions.cancel svc ~owner
          ~subscription_id:sub.stripe_subscription_id ()
      with
      | Ok _ ->
          Http.Session.put_flash_message session ~level:`Success
            "Cancellation scheduled for the end of your current billing period.";
          redirect_back ~req ~return_path
      | Error err ->
          Http.Session.put_flash_message session ~level:`Error
            (Facture.Stripe.Subscriptions.error_to_string err);
          redirect_back ~req ~return_path)

let resume (ctx : Context.t) (principal : Http.Session.Principal.t) () req =
  let session = Context.session_exn req in
  let fields = read_input_fields req in
  let return_path = safe_return_path fields in
  with_active_sub ctx principal session req ~return_path (fun svc owner sub ->
      match
        Facture.Stripe.Subscriptions.resume svc ~owner
          ~subscription_id:sub.stripe_subscription_id ()
      with
      | Ok _ ->
          Http.Session.put_flash_message session ~level:`Success
            "Subscription resumed. Recurring renewal has been restored.";
          redirect_back ~req ~return_path
      | Error err ->
          Http.Session.put_flash_message session ~level:`Error
            (Facture.Stripe.Subscriptions.error_to_string err);
          redirect_back ~req ~return_path)

let hosted_invoice (ctx : Context.t) (principal : Http.Session.Principal.t) ()
    req =
  let session = Context.session_exn req in
  let return_path = Route.url Web_paths.billing_settings () in
  require_billing_service ctx session req ~return_path (fun svc ->
      match
        Option.bind (Http.Request.query_param req "invoice_id") (fun raw ->
            Result.to_option (Facture.Ids.Invoice_id.of_string raw))
      with
      | None ->
          Http.Session.put_flash_message session ~level:`Error
            "Invalid or missing invoice identifier.";
          redirect_back ~req ~return_path
      | Some invoice_id -> (
          let target =
            match Http.Request.query_param req "target" with
            | Some "pdf" -> Facture.Stripe.Invoices.Invoice_pdf
            | Some "receipt" -> Facture.Stripe.Invoices.Receipt
            | _ -> Facture.Stripe.Invoices.Hosted_invoice
          in
          let owner = Facture.Billable.of_principal principal in
          match
            Facture.Stripe.Invoices.redirect_hosted svc ~owner ~invoice_id
              ~target ~req ()
          with
          | Ok resp -> resp
          | Error err ->
              Http.Session.put_flash_message session ~level:`Error
                (Facture.Stripe.Invoices.error_to_string err);
              redirect_back ~req ~return_path))

let webhook (ctx : Context.t) () req =
  match ctx.billing with
  | None ->
      Http.Response.json Http.Status.service_unavailable
        (`Assoc [ ("error", `String "billing_not_configured") ])
      |> Http.Response.with_header "Cache-Control" "no-store, private"
  | Some svc -> Facture.Stripe.Webhook.handle svc req
