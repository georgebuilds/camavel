(* MIT License. Pure zero-PPX Camavel_html views for the 6-state
   /html/settings/billing companion surface. Uses starter CSS tokens with zero
   raw card inputs (PCI-DSS v4.0.1 SAQ A posture). *)

module H = Camavel_html
module Web_paths = Starter_shared.Web_paths
module C = Starter_shared.Billing_contract

type view_model = {
  props : C.billing_settings_props;
  principal : Camavel_http.Session.Principal.t;
  csrf_token : Camavel_http.Csrf.token;
}

let state_tag = function
  | C.Active -> "active"
  | C.Trialing -> "trialing"
  | C.Confirming -> "confirming"
  | C.Past_due -> "past_due"
  | C.Grace -> "grace"
  | C.Empty -> "empty"

let state_badge_label = function
  | C.Active -> "Active"
  | C.Trialing -> "Trialing"
  | C.Confirming -> "Pending webhook"
  | C.Past_due -> "Past due"
  | C.Grace -> "Grace period"
  | C.Empty -> "Hosted Checkout"

let pm_display (pm_opt : C.payment_method_dto option) =
  match pm_opt with
  | None -> None
  | Some pm -> (
      match (pm.brand, pm.last4) with
      | Some brand, Some last4 ->
          let brand_cap = String.capitalize_ascii brand in
          let exp =
            match (pm.exp_month, pm.exp_year) with
            | Some m, Some y ->
                Printf.sprintf " (exp %02ld/%ld)"
                  (Starter_shared.Ids.Int32_count.to_int32 m)
                  (Starter_shared.Ids.Int32_count.to_int32 y)
            | _ -> ""
          in
          Some (Printf.sprintf "%s ending in %s%s" brand_cap last4 exp)
      | None, Some last4 -> Some ("Payment method ending in " ^ last4)
      | _ -> None)

let post_button ~csrf ~route ~btn_class ~label ?(hidden_fields = []) ~testid ()
    =
  let hidden_inputs =
    List.map
      (fun (name, value) ->
        H.input [ H.type_ "hidden"; H.name name; H.value value ])
      hidden_fields
  in
  H.form_route ~csrf
    ~attrs:[ H.attr "style" "display:inline" ]
    route ()
    (hidden_inputs
    @ [
        H.button
          [ H.type_ "submit"; H.class_ btn_class; H.data "testid" testid ]
          [ H.txt label ];
      ])

let render_header_actions ~csrf (props : C.billing_settings_props) =
  if not props.billing_enabled then H.empty
  else
    match (props.state, props.subscription) with
    | C.Active, _ | C.Trialing, Some _ ->
        H.div
          [ H.class_ "cm-actions" ]
          [
            post_button ~csrf ~route:Web_paths.billing_portal
              ~btn_class:"cm-btn cm-btn-primary"
              ~label:"Manage in Stripe Billing Portal"
              ~hidden_fields:[ ("return_path", "/html/settings/billing") ]
              ~testid:"billing-portal-primary" ();
          ]
    | C.Grace, _ ->
        H.div
          [ H.class_ "cm-actions" ]
          [
            post_button ~csrf ~route:Web_paths.billing_resume
              ~btn_class:"cm-btn cm-btn-primary" ~label:"Resume subscription"
              ~hidden_fields:[ ("return_path", "/html/settings/billing") ]
              ~testid:"billing-resume-btn" ();
            post_button ~csrf ~route:Web_paths.billing_portal
              ~btn_class:"cm-btn cm-btn-secondary" ~label:"Billing Portal"
              ~hidden_fields:[ ("return_path", "/html/settings/billing") ]
              ~testid:"billing-portal-secondary" ();
          ]
    | C.Past_due, _ ->
        H.div
          [ H.class_ "cm-actions" ]
          [
            post_button ~csrf ~route:Web_paths.billing_portal
              ~btn_class:"cm-btn cm-btn-primary"
              ~label:"Update payment method in Stripe"
              ~hidden_fields:
                [
                  ("flow", "payment_method_update");
                  ("return_path", "/html/settings/billing");
                ]
              ~testid:"billing-update-pm-btn" ();
            post_button ~csrf ~route:Web_paths.billing_portal
              ~btn_class:"cm-btn cm-btn-secondary" ~label:"Cancel or manage"
              ~hidden_fields:[ ("return_path", "/html/settings/billing") ]
              ~testid:"billing-portal-cancel-exit" ();
          ]
    | C.Trialing, None | C.Confirming, _ | C.Empty, _ -> H.empty

let render_state_banner (props : C.billing_settings_props) =
  match (props.state, props.subscription, props.confirming) with
  | C.Trialing, Some sub, _ ->
      let cutoff = Option.value ~default:"end of trial" sub.trial_ends_at in
      H.div
        [
          H.role "status";
          H.class_ "cm-flash cm-flash-success";
          H.data "testid" "billing-banner-trialing";
        ]
        [
          H.txt
            (Printf.sprintf
               "Free trial active through %s. You can cancel in one click \
                before renewal with zero charge."
               cutoff);
        ]
  | C.Trialing, None, _ ->
      let cutoff =
        Option.value ~default:"end of trial" props.generic_trial_ends_at
      in
      H.div
        [
          H.role "status";
          H.class_ "cm-flash cm-flash-success";
          H.data "testid" "billing-banner-trialing";
        ]
        [
          H.txt
            (Printf.sprintf
               "Free workspace trial active through %s. No card is on file \
                yet; choose a plan below before your trial ends to keep full \
                access."
               cutoff);
        ]
  | C.Confirming, _, Some conf ->
      H.div
        [
          H.role "status";
          H.class_ "cm-alert-warn";
          H.data "testid" "billing-banner-confirming";
        ]
        [
          H.txt
            (Printf.sprintf
               "Confirming your checkout session (%s) with Stripe. Your \
                workspace unlocks automatically as soon as settlement \
                completes; please do not submit a second payment."
               conf.stripe_session_id);
        ]
  | C.Past_due, Some sub, _ ->
      let inv_note =
        match sub.latest_invoice_id with
        | Some id -> Printf.sprintf "Payment action required for invoice %s" id
        | None -> "Payment action required for your renewal invoice"
      in
      H.div
        [
          H.role "alert";
          H.class_ "cm-error-summary";
          H.data "testid" "billing-banner-past-due";
        ]
        [
          H.p [ H.class_ "cm-error-heading" ] [ H.txt inv_note ];
          H.p []
            [
              H.txt
                "Your bank requested 3D Secure verification or an updated \
                 card. Complete payment on Stripe's hosted Billing Portal to \
                 avoid service interruption.";
            ];
        ]
  | C.Grace, Some sub, _ ->
      let cutoff = Option.value ~default:"period end" sub.ends_at in
      H.div
        [
          H.role "status";
          H.class_ "cm-alert-warn";
          H.data "testid" "billing-banner-grace";
        ]
        [
          H.txt
            (Printf.sprintf
               "Cancellation scheduled. Your %s entitlement remains active \
                until %s, and you will not be billed again unless you resume."
               sub.plan_label cutoff);
        ]
  | _ -> H.empty

let render_subscription_card ~csrf (props : C.billing_settings_props)
    (sub : C.subscription_summary_dto) =
  let qty_int =
    match sub.quantity with
    | Some q -> Int32.to_int (Starter_shared.Ids.Int32_count.to_int32 q)
    | None -> 1
  in
  let pm_text =
    match pm_display props.payment_method with
    | Some s -> " | Default payment: " ^ s
    | None -> ""
  in
  let meta_line =
    match props.state with
    | C.Trialing ->
        let first_charge =
          Option.value ~default:"end of trial" sub.trial_ends_at
        in
        Printf.sprintf "$0.00 due today | First %s charge on %s%s"
          sub.price_formatted first_charge pm_text
    | C.Past_due ->
        Printf.sprintf "%s overdue | Automatic retry scheduled by Stripe%s"
          sub.price_formatted pm_text
    | C.Grace ->
        let cutoff = Option.value ~default:"period end" sub.ends_at in
        Printf.sprintf
          "Access ends %s | Resuming restores recurring renewal without a new \
           checkout%s"
          cutoff pm_text
    | _ ->
        let renewal =
          Option.value ~default:"upcoming cycle" sub.current_period_end
        in
        Printf.sprintf "%s | Next renewal on %s%s" sub.price_formatted renewal
          pm_text
  in
  let secondary_controls =
    if not props.billing_enabled then H.empty
    else
      match props.state with
      | C.Active | C.Trialing ->
          let swap_btn =
            match
              (props.active_swap_target_price_id, props.active_swap_target_label)
            with
            | Some target_price, Some target_label ->
                post_button ~csrf ~route:Web_paths.billing_swap
                  ~btn_class:"cm-btn cm-btn-secondary" ~label:target_label
                  ~hidden_fields:
                    [
                      ("price_id", target_price);
                      ("proration_behavior", "create_prorations");
                      ("return_path", "/html/settings/billing");
                    ]
                  ~testid:"billing-swap-btn" ()
            | _ -> H.empty
          in
          H.div
            [ H.class_ "cm-actions" ]
            [
              H.form_route ~csrf
                ~attrs:
                  [
                    H.class_ "cm-actions";
                    H.data "testid" "billing-quantity-form";
                  ]
                Web_paths.billing_quantity ()
                [
                  H.input
                    [
                      H.type_ "hidden";
                      H.name "return_path";
                      H.value "/html/settings/billing";
                    ];
                  H.label
                    [ H.for_ "billing-seat-qty"; H.class_ "cm-post-meta" ]
                    [ H.txt "Seats:" ];
                  H.input
                    [
                      H.id "billing-seat-qty";
                      H.type_ "number";
                      H.name "quantity";
                      H.value (string_of_int qty_int);
                      H.attr "min" "1";
                      H.attr "max" "1000";
                      H.class_ "cm-input";
                      H.attr "style" "width:84px";
                    ];
                  H.button
                    [
                      H.type_ "submit";
                      H.class_ "cm-btn cm-btn-secondary";
                      H.data "testid" "billing-quantity-submit";
                    ]
                    [ H.txt "Update seats" ];
                ];
              swap_btn;
              post_button ~csrf ~route:Web_paths.billing_cancel
                ~btn_class:"cm-btn cm-btn-secondary"
                ~label:"Cancel at period end"
                ~hidden_fields:[ ("return_path", "/html/settings/billing") ]
                ~testid:"billing-cancel-btn" ();
            ]
      | _ -> H.empty
  in
  H.section
    [ H.class_ "cm-card"; H.data "testid" "billing-subscription-card" ]
    [
      H.div
        [ H.class_ "cm-label-row" ]
        [
          H.strong []
            [
              H.txt
                (Printf.sprintf "%s (%d %s)" sub.plan_label qty_int
                   (if qty_int = 1 then "seat" else "seats"));
            ];
          H.span
            [ H.class_ "cm-badge"; H.data "testid" "billing-state-badge" ]
            [ H.txt (state_badge_label props.state) ];
        ];
      H.p [ H.class_ "cm-post-meta" ] [ H.txt meta_line ];
      secondary_controls;
    ]

let render_confirming_card (conf : C.confirming_session_dto) =
  let expected_part =
    match conf.expected_amount_formatted with
    | Some amt -> Printf.sprintf "%s (%s)" conf.expected_plan_label amt
    | None -> conf.expected_plan_label
  in
  H.section
    [ H.class_ "cm-card"; H.data "testid" "billing-confirming-card" ]
    [
      H.div
        [ H.class_ "cm-label-row" ]
        [
          H.strong [] [ H.txt "Awaiting signed Stripe webhook settlement" ];
          H.span
            [ H.class_ "cm-badge"; H.data "testid" "billing-state-badge" ]
            [ H.txt "Pending webhook" ];
        ];
      H.p
        [ H.class_ "cm-post-meta" ]
        [
          H.txt
            (Printf.sprintf "Session %s | Expected: %s | Checked at %s"
               conf.stripe_session_id expected_part conf.checked_at);
        ];
      H.div
        [ H.class_ "cm-actions" ]
        [
          (let refresh_href =
             Printf.sprintf "%s?checkout=success&session_id=%s"
               (Camavel_shared.Route.url Web_paths.html_billing_settings ())
               (Uri.pct_encode conf.stripe_session_id)
           in
           H.a
             [
               H.unsafe_external_href refresh_href;
               H.class_ "cm-btn cm-btn-secondary";
               H.data "testid" "billing-refresh-status";
             ]
             [ H.txt "Refresh status" ]);
        ];
    ]

let render_empty_plans_card ~csrf (props : C.billing_settings_props) =
  let plan_items =
    List.map
      (fun (plan : C.plan_option_dto) ->
        let btn_class =
          if plan.is_primary then "cm-btn cm-btn-primary"
          else "cm-btn cm-btn-secondary"
        in
        let cta_label =
          match plan.trial_days with
          | Some d ->
              Printf.sprintf "Start %ld-day trial"
                (Starter_shared.Ids.Int32_count.to_int32 d)
          | None -> "Select " ^ plan.name
        in
        H.li
          [ H.class_ "cm-post-item" ]
          [
            H.div []
              [
                H.strong [] [ H.txt plan.name ];
                H.div
                  [ H.class_ "cm-post-meta" ]
                  [ H.txt (plan.price_formatted ^ " | " ^ plan.summary) ];
              ];
            (if props.billing_enabled then
               post_button ~csrf ~route:Web_paths.billing_checkout ~btn_class
                 ~label:cta_label
                 ~hidden_fields:
                   [
                     ("price_id", plan.price_id);
                     ("return_path", "/html/settings/billing");
                   ]
                 ~testid:("billing-select-" ^ plan.price_id)
                 ()
             else
               H.span
                 [ H.class_ "cm-post-meta" ]
                 [ H.txt "Configure Stripe keys to enable checkout" ]);
          ])
      props.plans
  in
  H.section
    [ H.class_ "cm-card"; H.data "testid" "billing-empty-plans-card" ]
    [
      H.div
        [ H.class_ "cm-label-row" ]
        [
          H.strong [] [ H.txt "Choose a workspace plan" ];
          H.span
            [ H.class_ "cm-badge"; H.data "testid" "billing-state-badge" ]
            [ H.txt "Hosted Checkout" ];
        ];
      H.ul [ H.class_ "cm-post-list" ] plan_items;
    ]

let render_invoices_card (props : C.billing_settings_props) =
  match props.state with
  | C.Empty | C.Confirming -> H.empty
  | _ ->
      let rows =
        if props.invoices = [] then
          [
            H.li
              [ H.class_ "cm-post-item" ]
              [
                H.div
                  [ H.class_ "cm-post-meta" ]
                  [ H.txt "No finalized invoices recorded yet." ];
              ];
          ]
        else
          List.map
            (fun (inv : C.invoice_row_dto) ->
              let tax_part =
                match inv.tax_formatted with
                | Some t -> Printf.sprintf " (incl. %s tax)" t
                | None -> ""
              in
              H.li
                [ H.class_ "cm-post-item" ]
                [
                  H.div []
                    [
                      H.strong []
                        [ H.txt (inv.number ^ " | " ^ inv.description) ];
                      H.div
                        [ H.class_ "cm-post-meta" ]
                        [
                          H.txt
                            (Printf.sprintf "%s | %s%s | %s" inv.created_at
                               inv.total_formatted tax_part inv.status);
                        ];
                    ];
                  H.div
                    [ H.class_ "cm-actions" ]
                    [
                      H.span [ H.class_ "cm-badge" ] [ H.txt inv.status ];
                      H.a
                        [
                          H.attr "href"
                            (Camavel_shared.Route.url
                               Web_paths.billing_invoice_hosted ()
                            ^ "?invoice_id="
                            ^ Uri.pct_encode inv.stripe_invoice_id);
                          H.class_ "cm-btn cm-btn-secondary";
                          H.data "testid"
                            ("billing-invoice-hosted-" ^ inv.stripe_invoice_id);
                        ]
                        [ H.txt "Hosted invoice" ];
                    ];
                ])
            props.invoices
      in
      H.section
        [ H.class_ "cm-card"; H.data "testid" "billing-invoices-card" ]
        [
          H.div
            [ H.class_ "cm-label-row" ]
            [
              H.strong [] [ H.txt "Invoices and one-time receipts" ];
              H.span
                [ H.class_ "cm-post-meta" ]
                [ H.txt "Hosted PDFs served by Stripe" ];
            ];
          H.ul [ H.class_ "cm-post-list" ] rows;
        ]

let render_panel (vm : view_model) =
  let props = vm.props in
  let csrf = vm.csrf_token in
  H.section
    [
      H.id "billing-workspace";
      H.data "billing-state" (state_tag props.state);
      H.data "testid" "billing-workspace";
    ]
    [
      H.div
        [ H.class_ "cm-header-row" ]
        [
          H.h1 [] [ H.txt "Billing and Subscription" ];
          render_header_actions ~csrf props;
        ];
      H.of_option
        (fun msg ->
          H.div
            [
              H.role "status";
              H.class_ "cm-flash cm-flash-success";
              H.data "testid" "billing-flash-notice";
            ]
            [ H.txt msg ])
        props.flash_notice;
      H.of_option
        (fun msg ->
          H.div
            [
              H.role "alert";
              H.class_ "cm-error-summary";
              H.data "testid" "billing-flash-error";
            ]
            [ H.txt msg ])
        props.flash_error;
      render_state_banner props;
      (match (props.state, props.subscription, props.confirming) with
      | C.Confirming, _, Some conf -> render_confirming_card conf
      | C.Empty, _, _ -> render_empty_plans_card ~csrf props
      | _, Some sub, _ -> render_subscription_card ~csrf props sub
      | _ -> render_empty_plans_card ~csrf props);
      render_invoices_card props;
    ]

let render_page (vm : view_model) =
  H.Layout.document_shell
    {
      lang = "en";
      title = "Billing and Subscription";
      stylesheets = [ "/assets/app.css" ];
      scripts_defer = [ "/assets/htmx.min.js" ];
      brand_title = "Camavel Publishing";
      brand_href = H.href_route Web_paths.posts_index ();
      badge = Some "HTMX + SAQ A";
      principal_email = Some vm.principal.email;
      nav_links =
        [
          {
            label = "Posts";
            href_attr = H.href_route Web_paths.posts_index ();
            active = false;
          };
          {
            label = "Billing (Inertia)";
            href_attr = H.href_route Web_paths.billing_settings ();
            active = false;
          };
          {
            label = "Billing (HTMX)";
            href_attr = H.href_route Web_paths.html_billing_settings ();
            active = true;
          };
        ];
      flash_success = None;
      flash_error = None;
    }
    [ render_panel vm ]
