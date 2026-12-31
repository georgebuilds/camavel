(* MIT License. Dual-dialect starter feature tests for the 6-state
   /settings/billing Inertia + HTMX surface, Hosted Checkout confirmation race,
   Billing Portal redirects, subscription mutations, and stateless Stripe
   webhooks. *)

module Http = Camavel_http
module Client = Camavel_test.Test_client
module Auth_harness = Camavel_test.Auth_harness
module Factories = Starter_test_support.Factories
module Facture = Camavel_facture
module Fake_stripe = Camavel_facture_testing.Fake_stripe

let starter_migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../database/migrations";
      "../database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some dir -> dir
  | None -> failwith "Could not locate starter/database/migrations"

let combined_migrations_dir =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      "camavel-starter-facture-migrations"
  in
  if not (Sys.file_exists dir) then Unix.mkdir dir 0o700;
  let src_dir = starter_migrations_dir () in
  let copy_file src dst =
    let ic = open_in_bin src in
    let data =
      Fun.protect
        ~finally:(fun () -> close_in ic)
        (fun () -> really_input_string ic (in_channel_length ic))
    in
    let oc = open_out_bin dst in
    Fun.protect
      ~finally:(fun () -> close_out oc)
      (fun () -> output_string oc data)
  in
  Array.iter
    (fun name ->
      if Filename.check_suffix name ".sql" then
        copy_file (Filename.concat src_dir name) (Filename.concat dir name))
    (Sys.readdir src_dir);
  let write name contents =
    let oc = open_out_bin (Filename.concat dir name) in
    Fun.protect
      ~finally:(fun () -> close_out oc)
      (fun () -> output_string oc contents)
  in
  write "0010_create_billing_tables.sql" Facture.Store.Migration.postgres_sql;
  write "0010_create_billing_tables.sqlite.sql"
    Facture.Store.Migration.sqlite_sql;
  dir

let header_opt headers name =
  let target = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.equal (String.lowercase_ascii k) target then Some v else None)
    headers

let contains needle haystack =
  let nlen = String.length needle and hlen = String.length haystack in
  let rec loop i =
    if nlen = 0 then true
    else if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  loop 0

let base_origin = "http://127.0.0.1:8000"

let make_env ~sw ~stdenv ~clock ~pool () =
  let cfg =
    Camavel.Config.make_test ~asset_version:"test-v1" ~app_url:base_origin
      ~session_driver:Http.Session_store.Database ()
  in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 stdenv#domain_mgr
  in
  let sessions = Http.Session_store.database ~pool () in
  Camavel.Env.make ~config:cfg ~clock ~fs:stdenv#fs
    ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
    ~executor_pool ~db:pool ~sessions ()

let inertia_headers =
  [ ("X-Inertia", "true"); ("X-Inertia-Version", "test-v1") ]

let get_inertia_billing client ?(query = "") () =
  let path =
    if String.length query = 0 then "/settings/billing"
    else "/settings/billing?" ^ query
  in
  let resp = Client.get client ~headers:inertia_headers path in
  Alcotest.(check int) ("GET " ^ path ^ " is 200") 200 resp.status;
  let json = Yojson.Safe.from_string resp.body in
  Alcotest.(check string)
    "component Settings/Billing" "Settings/Billing"
    Yojson.Safe.Util.(member "component" json |> to_string);
  Yojson.Safe.Util.member "props" json

let state_kind props =
  Yojson.Safe.Util.(member "state" props |> member "kind" |> to_string)

let create_acting_client ~sw ~env ~pool ~clock ~handler ~email =
  let user = Factories.User_factory.create ~email ~verified:true pool in
  let principal : Http.Session.Principal.t =
    {
      user_id = user.id;
      email = user.email;
      email_verified_at = user.email_verified_at;
    }
  in
  let client =
    Client.make ~sw ~base_origin handler
    |> Auth_harness.acting_as ~store:env.Camavel.Env.sessions ~clock principal
  in
  (user, client)

let test_all_six_billing_states_and_actions _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_800_000_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let env = make_env ~sw ~stdenv ~clock ~pool () in
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let billing =
    Facture.Stripe.create_for_test ~pool ~clock
      ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ~execution_mode:Facture.Stripe.Config.Inline_in_request ()
  in
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:
        (Camavel_inertia.Vite.test_stub ~asset_version:"test-v1" ())
      ~password_cost:Auth_harness.fast_password_cost ~billing env
  in

  (* 0. Unauthenticated access redirects to /login *)
  let anon = Client.make ~sw ~base_origin handler in
  let r_anon = Client.get anon "/settings/billing" in
  Alcotest.(check int) "unauthenticated redirects" 302 r_anon.status;
  Alcotest.(check (option string))
    "redirects to /login" (Some "/login")
    (header_opt r_anon.headers "location");

  let user, client =
    create_acting_client ~sw ~env ~pool ~clock ~handler
      ~email:"billing-ui@example.test"
  in
  let owner = Facture.Billable.user user.id in

  (* 1. State EMPTY *)
  let p_empty = get_inertia_billing client () in
  Alcotest.(check string) "state 1: empty" "empty" (state_kind p_empty);
  Alcotest.(check bool)
    "billing_enabled true" true
    Yojson.Safe.Util.(member "billing_enabled" p_empty |> to_bool);
  let html_empty = Client.get client "/html/settings/billing" in
  Alcotest.(check int) "html empty 200" 200 html_empty.status;
  Alcotest.(check bool)
    "html empty data-billing-state" true
    (contains "data-billing-state=\"empty\"" html_empty.body);
  Alcotest.(check bool)
    "SAQ A: no card_number input in HTML" false
    (contains "card_number" html_empty.body);

  (* Start Checkout via Inertia POST -> 409 X-Inertia-Location to Stripe Checkout *)
  let r_co =
    Client.post_json client ~headers:inertia_headers
      "/settings/billing/checkout"
      (`Assoc
         [
           ("price_id", `String "price_team_monthly");
           ("return_path", `String "/settings/billing");
         ])
  in
  Alcotest.(check int) "Inertia checkout redirect 409" 409 r_co.status;
  let co_loc = Option.get (header_opt r_co.headers "X-Inertia-Location") in
  Alcotest.(check bool)
    "redirects to checkout.stripe.com" true
    (String.starts_with ~prefix:"https://checkout.stripe.com/c/pay/cs_" co_loc);
  let cs_id_s =
    let prefix = "https://checkout.stripe.com/c/pay/" in
    String.sub co_loc (String.length prefix)
      (String.length co_loc - String.length prefix)
  in

  (* 2. State CONFIRMING (redirect arrives before webhook) *)
  let p_conf =
    get_inertia_billing client
      ~query:("checkout=success&session_id=" ^ cs_id_s)
      ()
  in
  Alcotest.(check string) "state 2: confirming" "confirming" (state_kind p_conf);
  let html_conf =
    Client.get client
      ("/html/settings/billing?checkout=success&session_id=" ^ cs_id_s)
  in
  Alcotest.(check bool)
    "html confirming suppresses checkout buttons" false
    (contains "billing-select-price_team_monthly" html_conf.body);
  Alcotest.(check bool)
    "html confirming renders session id" true
    (contains cs_id_s html_conf.body);
  let expected_refresh_href =
    "/html/settings/billing?checkout=success&amp;session_id=" ^ cs_id_s
  in
  Alcotest.(check bool)
    "html confirming Refresh status preserves checkout query params" true
    (contains expected_refresh_href html_conf.body);
  let html_conf_refreshed =
    Client.get client
      ("/html/settings/billing?checkout=success&session_id=" ^ cs_id_s)
  in
  Alcotest.(check bool)
    "following Refresh status stays in confirming" true
    (contains "data-billing-state=\"confirming\"" html_conf_refreshed.body);

  (* Deliver signed webhook directly to starter POST /webhooks/stripe (CSRF exempt!) *)
  let cs_id = Facture.Ids.Checkout_session_id.of_string_exn cs_id_s in
  let _ =
    Fake_stripe.deliver_checkout_completed fake ~service:billing
      ~session_id:cs_id ()
  in
  (* Also verify HTTP POST /webhooks/stripe directly through starter router without CSRF *)
  let wh_req =
    Fake_stripe.sign_webhook_request fake
      ~event_type:"checkout.session.completed" ~object_id:cs_id_s ()
  in
  let wh_resp =
    Client.request anon ~with_csrf:false
      ~headers:
        [
          ("Content-Type", "application/json");
          ( Http.Webhook_sig.default_header_name,
            Option.get
              (Http.Request.header wh_req Http.Webhook_sig.default_header_name)
          );
        ]
      ~body:(Http.Request.body wh_req) Camavel_shared.Route.Method.POST
      "/webhooks/stripe"
  in
  Alcotest.(check int)
    "stateless webhook route 200 without CSRF" 200 wh_resp.status;

  (* 3. State TRIALING (14-day trial from Team Plan) *)
  let p_trial = get_inertia_billing client () in
  Alcotest.(check string) "state 3: trialing" "trialing" (state_kind p_trial);
  (* A stale page cannot start a second subscription *)
  Fake_stripe.clear_recorded fake;
  let r_stale =
    Client.post_json client ~headers:inertia_headers
      "/settings/billing/checkout"
      (`Assoc
         [
           ("price_id", `String "price_team_monthly");
           ("return_path", `String "/posts");
         ])
  in
  Alcotest.(check int) "existing subscriber is redirected" 302 r_stale.status;
  Alcotest.(check (option string))
    "to plan management" (Some "/settings/billing")
    (header_opt r_stale.headers "Location");
  Alcotest.(check int)
    "without a Stripe call" 0
    (List.length (Fake_stripe.recorded_requests fake));
  let sub_id_s =
    Yojson.Safe.Util.(
      member "subscription" p_trial
      |> member "stripe_subscription_id"
      |> to_string)
  in
  let sub_id = Facture.Ids.Subscription_id.of_string_exn sub_id_s in

  (* Convert trial to active -> 4. State ACTIVE *)
  ignore
    (Result.get_ok
       (Facture.Stripe.Subscriptions.end_trial_now billing ~owner
          ~subscription_id:sub_id ()));
  let p_active = get_inertia_billing client () in
  Alcotest.(check string) "state 4: active" "active" (state_kind p_active);

  (* Seat quantity update via controller POST *)
  let r_qty =
    Client.post_json client ~headers:inertia_headers
      "/settings/billing/quantity"
      (`Assoc
         [ ("quantity", `Int 5); ("return_path", `String "/settings/billing") ])
  in
  Alcotest.(check int) "quantity update redirects 302" 302 r_qty.status;
  let p_after_qty = get_inertia_billing client () in
  Alcotest.(check int)
    "updated quantity is 5" 5
    Yojson.Safe.Util.(
      member "subscription" p_after_qty |> member "quantity" |> to_int);

  (* Plan swap via controller POST *)
  let r_swap =
    Client.post_json client ~headers:inertia_headers "/settings/billing/swap"
      (`Assoc
         [
           ("price_id", `String "price_team_annual");
           ("proration_behavior", `String "create_prorations");
           ("return_path", `String "/settings/billing");
         ])
  in
  Alcotest.(check int) "swap redirects 302" 302 r_swap.status;
  let p_after_swap = get_inertia_billing client () in
  Alcotest.(check string)
    "plan swapped to Team Plan (Annual)" "Team Plan (Annual)"
    Yojson.Safe.Util.(
      member "subscription" p_after_swap |> member "plan_label" |> to_string);

  (* Billing Portal redirect via controller POST (with evil return_path sanitized!) *)
  let r_portal =
    Client.post_json client ~headers:inertia_headers "/settings/billing/portal"
      (`Assoc [ ("return_path", `String "https://evil.test/phish") ])
  in
  Alcotest.(check int) "Inertia portal redirect 409" 409 r_portal.status;
  let portal_loc =
    Option.get (header_opt r_portal.headers "X-Inertia-Location")
  in
  Alcotest.(check bool)
    "redirects to billing.stripe.com" true
    (String.starts_with ~prefix:"https://billing.stripe.com/p/session/bps_"
       portal_loc);

  (* 5. State GRACE (cancel at period end -> resume) *)
  let r_cancel =
    Client.post_json client ~headers:inertia_headers "/settings/billing/cancel"
      (`Assoc [])
  in
  Alcotest.(check int) "cancel redirects 302" 302 r_cancel.status;
  let p_grace = get_inertia_billing client () in
  Alcotest.(check string) "state 5: grace" "grace" (state_kind p_grace);
  let html_grace = Client.get client "/html/settings/billing" in
  Alcotest.(check bool)
    "html grace renders Resume subscription" true
    (contains "Resume subscription" html_grace.body);

  let r_resume =
    Client.post_json client ~headers:inertia_headers "/settings/billing/resume"
      (`Assoc [])
  in
  Alcotest.(check int) "resume redirects 302" 302 r_resume.status;
  let p_resumed = get_inertia_billing client () in
  Alcotest.(check string)
    "resumed back to active" "active" (state_kind p_resumed);

  (* 6. State PAST_DUE (simulated failed renewal invoice) *)
  let cust = Option.get (Facture.Store.find_customer_by_owner pool owner) in
  let inv_id = Facture.Ids.Invoice_id.of_string_exn "in_starter_past_due_1" in
  let past_due_json =
    Fake_stripe.subscription_json ~id:sub_id
      ~customer_id:cust.stripe_customer_id ~livemode:false ~status:"past_due"
      ~price_id:(Facture.Ids.Price_id.of_string_exn "price_team_annual")
      ~quantity:5 ~latest_invoice_id:inv_id ()
  in
  Fake_stripe.set_subscription_json fake ~id:sub_id past_due_json;
  ignore
    (Fake_stripe.deliver_event fake ~service:billing
       ~event_type:"customer.subscription.updated" ~object_id:sub_id_s
       ~customer_id:cust.stripe_customer_id ());
  let p_past_due = get_inertia_billing client () in
  Alcotest.(check string) "state 6: past_due" "past_due" (state_kind p_past_due);
  let html_past_due = Client.get client "/html/settings/billing" in
  Alcotest.(check bool)
    "past_due preserves secondary Cancel or manage portal exit" true
    (contains "Cancel or manage" html_past_due.body);

  (* 7. Expired grace-period subscription must transition to Empty (not Active)
     and clear subscription summary before deletion webhook arrives. *)
  let expired_grace_end = 1_800_000_500L in
  let expired_grace_json =
    Fake_stripe.subscription_json ~id:sub_id
      ~customer_id:cust.stripe_customer_id ~livemode:false ~status:"active"
      ~price_id:(Facture.Ids.Price_id.of_string_exn "price_team_annual")
      ~quantity:5 ~current_period_end_s:expired_grace_end
      ~cancel_at_period_end:true ()
  in
  Fake_stripe.set_subscription_json fake ~id:sub_id expired_grace_json;
  ignore
    (Fake_stripe.deliver_event fake ~service:billing
       ~event_type:"customer.subscription.updated" ~object_id:sub_id_s
       ~customer_id:cust.stripe_customer_id ());
  Eio_mock.Clock.set_time mock_clock 1_800_000_600.0;
  let p_expired_grace = get_inertia_billing client () in
  Alcotest.(check string)
    "expired grace transitions to empty (not active)" "empty"
    (state_kind p_expired_grace);
  Alcotest.(check bool)
    "expired grace clears subscription summary" true
    (Yojson.Safe.Util.member "subscription" p_expired_grace = `Null);

  (* 8. Cardless generic trial (state=trialing, subscription=null, generic_trial_ends_at set)
     renders trialing banner + plan picker without misleading cancel copy or portal CTA. *)
  let generic_cutoff = Option.get (Ptime.of_float_s 1_800_864_000.0) in
  ignore
    (Result.get_ok
       (Facture.Stripe.Customers.set_generic_trial billing ~owner
          ~trial_ends_at:(Some generic_cutoff)));
  let p_generic = get_inertia_billing client () in
  Alcotest.(check string)
    "cardless generic trial renders trialing" "trialing" (state_kind p_generic);
  Alcotest.(check bool)
    "cardless generic trial keeps subscription null" true
    (Yojson.Safe.Util.member "subscription" p_generic = `Null);
  Alcotest.(check bool)
    "cardless generic trial exposes generic_trial_ends_at" true
    (match Yojson.Safe.Util.member "generic_trial_ends_at" p_generic with
    | `String s when String.length s > 0 -> true
    | _ -> false);
  let html_generic = Client.get client "/html/settings/billing" in
  Alcotest.(check bool)
    "HTMX cardless generic trial shows plan picker" true
    (contains "billing-empty-plans-card" html_generic.body);
  Alcotest.(check bool)
    "HTMX cardless generic trial shows workspace trial banner" true
    (contains "No card is on file yet" html_generic.body);
  Alcotest.(check bool)
    "HTMX cardless generic trial omits misleading cancel-in-one-click copy"
    false
    (contains "cancel in one click" html_generic.body);
  Alcotest.(check bool)
    "HTMX cardless generic trial omits Billing Portal CTA" false
    (contains "billing-portal-primary" html_generic.body);

  (* 9. Checkout return_path with existing query string and #fragment produces
     well-formed success_url and cancel_url with unencoded {CHECKOUT_SESSION_ID}. *)
  Fake_stripe.clear_recorded fake;
  let r_co_query =
    Client.post_json client ~headers:inertia_headers
      "/settings/billing/checkout"
      (`Assoc
         [
           ("price_id", `String "price_team_monthly");
           ("return_path", `String "/settings/billing?tab=plans#pricing");
         ])
  in
  Alcotest.(check int)
    "checkout with query+fragment redirects 409" 409 r_co_query.status;
  let co_req =
    List.find
      (fun (r : Camavel_http.Client.recorded_request) ->
        r.meth = Camavel_http.Method.POST
        && contains "/v1/checkout/sessions" r.url)
      (Fake_stripe.recorded_requests fake)
  in
  let co_params = Uri.query_of_encoded co_req.body in
  let param_val k =
    match List.assoc_opt k co_params with Some (v :: _) -> Some v | _ -> None
  in
  Alcotest.(check (option string))
    "success_url strips fragment, uses &, preserves {CHECKOUT_SESSION_ID}"
    (Some
       "http://127.0.0.1:8000/settings/billing?tab=plans&checkout=success&session_id={CHECKOUT_SESSION_ID}")
    (param_val "success_url");
  Alcotest.(check (option string))
    "cancel_url strips fragment and uses &"
    (Some "http://127.0.0.1:8000/settings/billing?tab=plans&checkout=cancelled")
    (param_val "cancel_url");

  (* 10. Canceled "default" subscription must NOT mask an active non-default subscription. *)
  let canceled_default_json =
    Fake_stripe.subscription_json ~id:sub_id
      ~customer_id:cust.stripe_customer_id ~livemode:false
      ~subscription_name:"default" ~status:"canceled"
      ~price_id:(Facture.Ids.Price_id.of_string_exn "price_team_annual")
      ~quantity:5 ~canceled_at_s:1_800_000_550L ~ended_at_s:1_800_000_550L ()
  in
  Fake_stripe.set_subscription_json fake ~id:sub_id canceled_default_json;
  ignore
    (Fake_stripe.deliver_event fake ~service:billing
       ~event_type:"customer.subscription.deleted" ~object_id:sub_id_s
       ~customer_id:cust.stripe_customer_id ());
  let addon_sub_id =
    Facture.Ids.Subscription_id.of_string_exn "sub_addon_active_1"
  in
  let addon_json =
    Fake_stripe.subscription_json ~id:addon_sub_id
      ~customer_id:cust.stripe_customer_id ~livemode:false
      ~subscription_name:"addon" ~status:"active"
      ~price_id:(Facture.Ids.Price_id.of_string_exn "price_team_monthly")
      ~item_id:
        (Facture.Ids.Subscription_item_id.of_string_exn "si_addon_active_1")
      ~quantity:2 ~current_period_end_s:1_802_592_000L ()
  in
  Fake_stripe.set_subscription_json fake ~id:addon_sub_id addon_json;
  ignore
    (Fake_stripe.deliver_event fake ~service:billing
       ~event_type:"customer.subscription.updated"
       ~object_id:(Facture.Ids.Subscription_id.to_string addon_sub_id)
       ~customer_id:cust.stripe_customer_id ());
  let p_addon = get_inertia_billing client () in
  Alcotest.(check string)
    "active non-default subscription not masked by canceled default" "active"
    (state_kind p_addon);
  Alcotest.(check string)
    "selected subscription is addon" "addon"
    Yojson.Safe.Util.(
      member "subscription" p_addon |> member "subscription_name" |> to_string);

  (* Authenticated hosted invoice redirect + cross-user IDOR rejection *)
  let inv_id = Facture.Ids.Invoice_id.of_string_exn "in_starter_hosted_1" in
  Fake_stripe.set_invoice_json fake ~id:inv_id
    (Fake_stripe.invoice_json ~id:inv_id ~customer_id:cust.stripe_customer_id
       ~subscription_id:addon_sub_id ~number:"INV-STARTER-01" ~status:"paid"
       ~subtotal_minor:2900L ~tax_minor:290L
       ~hosted_invoice_url:"https://invoice.stripe.com/i/s1"
       ~invoice_pdf:"https://pay.stripe.com/invoice/s1/pdf"
       ~receipt_url:"https://pay.stripe.com/receipts/s1"
       ~created_s:1_800_000_000L ());
  ignore
    (Result.get_ok
       (Facture.Stripe.Invoices.sync billing ~owner ~invoice_id:inv_id));
  let html_with_inv = Client.get client "/html/settings/billing" in
  Client.assert_status 200 html_with_inv;
  Alcotest.(check bool)
    "HTML billing view renders Hosted invoice link" true
    (contains "/settings/billing/invoices/hosted?invoice_id=in_starter_hosted_1"
       html_with_inv.body);
  let hosted_resp =
    Client.get client
      "/settings/billing/invoices/hosted?invoice_id=in_starter_hosted_1"
  in
  Client.assert_status 303 hosted_resp;
  Alcotest.(check (option string))
    "hosted invoice redirect Location" (Some "https://invoice.stripe.com/i/s1")
    (header_opt hosted_resp.headers "location");
  Alcotest.(check (option string))
    "hosted invoice Cache-Control" (Some "no-store, private")
    (header_opt hosted_resp.headers "cache-control");
  let _other_user, other_client =
    create_acting_client ~sw ~env ~pool ~clock ~handler
      ~email:"other-billing@example.test"
  in
  let idor_resp =
    Client.get other_client
      "/settings/billing/invoices/hosted?invoice_id=in_starter_hosted_1"
  in
  Alcotest.(check bool)
    "cross-user hosted invoice redirect rejected (does not redirect to Stripe)"
    true
    (header_opt idor_resp.headers "location"
    <> Some "https://invoice.stripe.com/i/s1");

  (* 8. Grace-ended default subscription yields to a live secondary subscription *)
  let _ended_user, ended_client =
    create_acting_client ~sw ~env ~pool ~clock ~handler
      ~email:"ended-default@example.test"
  in
  let ended_owner = Facture.Billable.user _ended_user.id in
  let ended_now = Option.get (Ptime.of_float_s (Eio.Time.now clock)) in
  let past_end =
    Option.get
      (Ptime.sub_span ended_now (Option.get (Ptime.Span.of_float_s 3600.0)))
  in
  let future_end =
    Option.get
      (Ptime.add_span ended_now (Option.get (Ptime.Span.of_float_s 86400.0)))
  in
  ignore
    (Result.get_ok
       (Camavel_db.Tx.transaction pool (fun tx ->
            let cust =
              Result.get_ok
                (Facture.Store.upsert_customer tx
                   ~id:"0194e7c2-5b1a-7c3e-9d40-000000000777" ~owner:ended_owner
                   ~stripe_customer_id:
                     (Facture.Ids.Customer_id.of_string_exn "cus_ended_def_1")
                   ~livemode:false ~now:ended_now ())
            in
            ignore
              (Facture.Store.upsert_subscription tx
                 ~id:"0194e7c2-5b1a-7c3e-9d40-000000000778" ~customer_id:cust.id
                 ~subscription_name:Facture.Subscription.default_name
                 ~stripe_subscription_id:
                   (Facture.Ids.Subscription_id.of_string_exn "sub_ended_def_1")
                 ~stripe_status:Facture.Subscription.Active
                 ~primary_price_id:
                   (Facture.Ids.Price_id.of_string_exn "price_starter_monthly")
                 ~quantity:1 ~currency:Facture.Money.Currency.usd
                 ~current_period_end:past_end ~cancel_at_period_end:true
                 ~ends_at:past_end ~items:[] ~now:ended_now ());
            ignore
              (Facture.Store.upsert_subscription tx
                 ~id:"0194e7c2-5b1a-7c3e-9d40-000000000779" ~customer_id:cust.id
                 ~subscription_name:"secondary"
                 ~stripe_subscription_id:
                   (Facture.Ids.Subscription_id.of_string_exn "sub_live_sec_2")
                 ~stripe_status:Facture.Subscription.Active
                 ~primary_price_id:
                   (Facture.Ids.Price_id.of_string_exn "price_pro_monthly")
                 ~quantity:2 ~currency:Facture.Money.Currency.usd
                 ~current_period_end:future_end ~cancel_at_period_end:false
                 ~items:[] ~now:ended_now ());
            Ok ())));
  let ended_props = get_inertia_billing ended_client () in
  Alcotest.(check string)
    "grace-ended default yields to live secondary subscription" "active"
    (state_kind ended_props);
  let selected_sub_id =
    Yojson.Safe.Util.(
      member "subscription" ended_props
      |> member "stripe_subscription_id"
      |> to_string)
  in
  Alcotest.(check string)
    "selected live secondary subscription ID" "sub_live_sec_2" selected_sub_id

let test_billing_disabled_graceful_fallback _dialect pool =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_800_000_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let env = make_env ~sw ~stdenv ~clock ~pool () in
  let handler =
    Starter_app.Application.make_handler
      ~inertia_assets:
        (Camavel_inertia.Vite.test_stub ~asset_version:"test-v1" ())
      ~password_cost:Auth_harness.fast_password_cost env
  in
  let _user, client =
    create_acting_client ~sw ~env ~pool ~clock ~handler
      ~email:"nobilling@example.test"
  in
  let props = get_inertia_billing client () in
  Alcotest.(check string) "disabled state empty" "empty" (state_kind props);
  Alcotest.(check bool)
    "billing_enabled false" false
    Yojson.Safe.Util.(member "billing_enabled" props |> to_bool);
  let anon = Client.make ~sw ~base_origin handler in
  let wh =
    Client.request anon ~with_csrf:false ~body:"{}"
      Camavel_shared.Route.Method.POST "/webhooks/stripe"
  in
  Alcotest.(check int) "webhook 503 when disabled" 503 wh.status

let () =
  Mirage_crypto_rng_unix.use_default ();
  Facture.Store.ensure_registered ();
  Alcotest.run "starter_facture_billing"
    [
      ( "six_states",
        Camavel_test.Db_harness.dual_dialect_cases
          ~migrations_dir:combined_migrations_dir
          "all 6 /settings/billing states, Checkout, Portal, mutations, and \
           stateless webhooks"
          test_all_six_billing_states_and_actions );
      ( "disabled_fallback",
        Camavel_test.Db_harness.dual_dialect_cases
          ~migrations_dir:(starter_migrations_dir ())
          "graceful fallback when billing service is not configured"
          test_billing_disabled_graceful_fallback );
    ]
