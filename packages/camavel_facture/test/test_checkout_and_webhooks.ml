(* MIT License. End-to-end offline tests for Checkout reservations, signed webhooks,
   Jobs vs Inline_in_request execution, out-of-order convergence, and secret redaction. *)

open Camavel_facture
open Camavel_facture_testing
open Camavel_test

let user_id_s = "0194e7c2-5b1a-7c3e-9d40-6f2a8b1c4e91"
let user_id = Result.get_ok (Camavel_shared.Ids.User_id.of_string user_id_s)
let user_owner = Billable.user user_id
let org_owner = Billable.org_exn "team_orbital"

let migrations_dir =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      "camavel-facture-e2e-migrations"
  in
  if not (Sys.file_exists dir) then Unix.mkdir dir 0o700;
  let write name contents =
    let path = Filename.concat dir name in
    let oc = open_out_bin path in
    output_string oc contents;
    close_out oc
  in
  write "0000_create_users_and_jobs.sql"
    "CREATE TABLE users (\n\
    \  id UUID PRIMARY KEY,\n\
    \  email TEXT NOT NULL UNIQUE,\n\
    \  password_hash TEXT NOT NULL,\n\
    \  email_verified_at TIMESTAMPTZ,\n\
    \  created_at TIMESTAMPTZ NOT NULL DEFAULT now()\n\
     );\n\
     CREATE TABLE jobs (\n\
    \  id BIGSERIAL PRIMARY KEY,\n\
    \  queue TEXT NOT NULL DEFAULT 'default',\n\
    \  job_name TEXT NOT NULL,\n\
    \  payload_version INTEGER NOT NULL DEFAULT 1,\n\
    \  payload JSONB NOT NULL,\n\
    \  attempts INTEGER NOT NULL DEFAULT 0,\n\
    \  max_attempts INTEGER NOT NULL DEFAULT 5,\n\
    \  available_at TIMESTAMPTZ NOT NULL DEFAULT now(),\n\
    \  leased_until TIMESTAMPTZ,\n\
    \  leased_by TEXT,\n\
    \  created_at TIMESTAMPTZ NOT NULL DEFAULT now()\n\
     );\n\
     CREATE TABLE failed_jobs (\n\
    \  id BIGSERIAL PRIMARY KEY,\n\
    \  original_job_id BIGINT NOT NULL UNIQUE,\n\
    \  queue TEXT NOT NULL,\n\
    \  job_name TEXT NOT NULL,\n\
    \  payload_version INTEGER NOT NULL,\n\
    \  payload JSONB NOT NULL,\n\
    \  last_error TEXT NOT NULL,\n\
    \  failed_at TIMESTAMPTZ NOT NULL DEFAULT now()\n\
     );\n";
  write "0000_create_users_and_jobs.sqlite.sql"
    "CREATE TABLE users (\n\
    \  id TEXT PRIMARY KEY,\n\
    \  email TEXT NOT NULL UNIQUE,\n\
    \  password_hash TEXT NOT NULL,\n\
    \  email_verified_at TEXT,\n\
    \  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))\n\
     );\n\
     CREATE TABLE jobs (\n\
    \  id INTEGER PRIMARY KEY AUTOINCREMENT,\n\
    \  queue TEXT NOT NULL DEFAULT 'default',\n\
    \  job_name TEXT NOT NULL,\n\
    \  payload_version INTEGER NOT NULL DEFAULT 1,\n\
    \  payload TEXT NOT NULL,\n\
    \  attempts INTEGER NOT NULL DEFAULT 0,\n\
    \  max_attempts INTEGER NOT NULL DEFAULT 5,\n\
    \  available_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', \
     'now')),\n\
    \  leased_until TEXT,\n\
    \  leased_by TEXT,\n\
    \  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))\n\
     );\n\
     CREATE TABLE failed_jobs (\n\
    \  id INTEGER PRIMARY KEY AUTOINCREMENT,\n\
    \  original_job_id INTEGER NOT NULL UNIQUE,\n\
    \  queue TEXT NOT NULL,\n\
    \  job_name TEXT NOT NULL,\n\
    \  payload_version INTEGER NOT NULL,\n\
    \  payload TEXT NOT NULL,\n\
    \  last_error TEXT NOT NULL,\n\
    \  failed_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))\n\
     );\n";
  write "0001_create_billing_tables.sql" Store.Migration.postgres_sql;
  write "0001_create_billing_tables.sqlite.sql" Store.Migration.sqlite_sql;
  dir

let seed_user pool =
  Camavel_db.Pool.with_connection pool (fun conn ->
      match
        Camavel_db.Pool.Internal.exec_oneshot conn
          (Printf.sprintf
             "INSERT INTO users (id, email, password_hash) VALUES ('%s', \
              'buyer@example.test', 'x')"
             user_id_s)
      with
      | Ok () -> ()
      | Error err -> Alcotest.fail (Caqti_error.show err))

let contains needle haystack =
  let nlen = String.length needle and hlen = String.length haystack in
  let rec loop i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  loop 0

let run_billing_worker_once ~sw ~clock ~pool ~service =
  let registry = Camavel_db.Jobs.Registry.create () in
  Stripe.Webhook.register_jobs service registry;
  let cfg =
    Camavel_db.Worker.default_config ~queues:[ "billing" ] ~once:true
      (Camavel_db.Pool.dialect pool)
  in
  Camavel_db.Worker.run ~sw ~clock ~pool ~registry ~config:cfg ()

let test_checkout_reservation_idempotency_and_jobs_queue () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  Db_harness.with_sqlite_pool ~migrations_dir (fun pool _uri ->
      seed_user pool;
      let fake = Fake_stripe.create ~clock ~livemode:false () in
      let service =
        Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
          ~secret_key:(Fake_stripe.secret_key fake)
          ~webhook_secret:(Fake_stripe.webhook_secret fake)
          ~execution_mode:(Stripe.Config.Jobs_queue { queue = "billing" })
          ()
      in
      let price = Ids.Price_id.of_string_exn "price_team_monthly" in
      (* 1. Simulate a network timeout on the first Checkout POST; reservation persists *)
      Fake_stripe.fail_next_checkout_create fake
        (Camavel_http.Client.Fake.Fail
           (Camavel_http.Client.Timeout
              {
                url = "https://api.stripe.com/v1/checkout/sessions";
                timeout_s = 30.0;
              }));
      let first_attempt =
        Stripe.Checkout.start_subscription service ~owner:user_owner
          ~customer_email:"buyer@example.test"
          ~items:[ Stripe.Checkout.Price { price; quantity = Some 3 } ]
          ~trial_days:14 ~automatic_tax:Stripe.Checkout.Enabled
          ~tax_id_collection:Stripe.Checkout.Enabled
          ~success_url:
            "https://app.example.test/settings/billing?checkout=success"
          ~cancel_url:
            "https://app.example.test/settings/billing?checkout=cancelled"
          ()
      in
      Alcotest.(check bool)
        "first attempt timed out" true
        (Result.is_error first_attempt);

      (* 2. Retry reuses the EXACT persisted Idempotency-Key and succeeds *)
      let started =
        Result.get_ok
          (Stripe.Checkout.start_subscription service ~owner:user_owner
             ~customer_email:"buyer@example.test"
             ~items:[ Stripe.Checkout.Price { price; quantity = Some 3 } ]
             ~trial_days:14 ~automatic_tax:Stripe.Checkout.Enabled
             ~tax_id_collection:Stripe.Checkout.Enabled
             ~success_url:
               "https://app.example.test/settings/billing?checkout=success"
             ~cancel_url:
               "https://app.example.test/settings/billing?checkout=cancelled"
             ())
      in
      Alcotest.(check bool) "not reused open session" false started.reused;
      let checkout_posts =
        Fake_stripe.recorded_requests fake
        |> List.filter (fun (r : Camavel_http.Client.recorded_request) ->
            r.meth = Camavel_http.Method.POST
            && contains "/v1/checkout/sessions" r.url)
      in
      Alcotest.(check int)
        "2 checkout POST attempts" 2
        (List.length checkout_posts);
      let req1 = List.nth checkout_posts 0 in
      let req2 = List.nth checkout_posts 1 in
      Alcotest.(check (option string))
        "timeout retry reused persisted Idempotency-Key"
        (Camavel_http.Headers.get req1.headers "idempotency-key")
        (Camavel_http.Headers.get req2.headers "idempotency-key");
      Alcotest.(check (option string))
        "Stripe-Version pinned" (Some "2026-09-30.endive")
        (Camavel_http.Headers.get req2.headers "stripe-version");
      Alcotest.(check bool)
        "deprecated payment_method_types omitted" false
        (contains "payment_method_types" req2.body);

      (* 3. Double-click reuses the already-open Stripe Checkout Session without creating a second *)
      let double_click =
        Result.get_ok
          (Stripe.Checkout.start_subscription service ~owner:user_owner
             ~items:[ Stripe.Checkout.Price { price; quantity = Some 3 } ]
             ~success_url:
               "https://app.example.test/settings/billing?checkout=success"
             ~cancel_url:
               "https://app.example.test/settings/billing?checkout=cancelled"
             ())
      in
      Alcotest.(check bool)
        "double-click reused open session" true double_click.reused;
      Alcotest.(check string)
        "same cs_ id"
        (Ids.Checkout_session_id.to_string started.stripe_id)
        (Ids.Checkout_session_id.to_string double_click.stripe_id);

      (* 4. Redirect-before-webhook return reports Pending_webhook *)
      (match
         Stripe.Checkout.reconcile_return service ~owner:user_owner
           ~session_id:started.stripe_id
       with
      | Stripe.Checkout.Pending_webhook _ -> ()
      | _ -> Alcotest.fail "expected Pending_webhook before webhook arrives");

      (* 5. Wrong owner return reports Owner_mismatch *)
      (match
         Stripe.Checkout.reconcile_return service ~owner:org_owner
           ~session_id:started.stripe_id
       with
      | Stripe.Checkout.Owner_mismatch -> ()
      | _ -> Alcotest.fail "expected Owner_mismatch for another billable owner");

      (* 6. Deliver signed webhook in default Jobs_queue mode -> queues job, does not reconcile yet *)
      let evt_id = Ids.Event_id.of_string_exn "evt_checkout_sub_1" in
      let resp =
        Fake_stripe.deliver_checkout_completed fake ~service
          ~session_id:started.stripe_id ~event_id:evt_id ()
      in
      Alcotest.(check int)
        "webhook returns 200" 200
        (Camavel_http.Response.status resp);
      Alcotest.(check bool)
        "response indicates queued" true
        (contains "\"queued\":true" (Camavel_http.Response.body_string resp));
      let evt_before =
        Option.get (Store.find_webhook_event_by_stripe_id pool evt_id)
      in
      Alcotest.(check bool)
        "job_id recorded" true
        (Option.is_some evt_before.job_id);
      Alcotest.(check bool)
        "not yet entitled before worker runs" false
        (Entitlement.check pool ~now:(Fake_stripe.now fake) ~owner:user_owner
           (Entitlement.subscribed ()));

      (* 7. Duplicate webhook delivery short-circuits cleanly *)
      let dup_resp =
        Fake_stripe.deliver_event fake ~service ~event_id:evt_id
          ~event_type:"checkout.session.completed"
          ~object_id:(Ids.Checkout_session_id.to_string started.stripe_id)
          ()
      in
      Alcotest.(check int)
        "duplicate returns 200" 200
        (Camavel_http.Response.status dup_resp);
      Alcotest.(check bool)
        "duplicate flag set" true
        (contains "\"duplicate\":true"
           (Camavel_http.Response.body_string dup_resp));

      (* 8. Run Camavel_db.Worker on "billing" queue -> reconciles subscription & checkout *)
      let summary = run_billing_worker_once ~sw ~clock ~pool ~service in
      Alcotest.(check int) "1 billing job succeeded" 1 summary.succeeded;
      Alcotest.(check bool)
        "entitled on trial after worker" true
        (Entitlement.check pool ~now:(Fake_stripe.now fake) ~owner:user_owner
           (Entitlement.subscribed ()));
      (match
         Stripe.Checkout.reconcile_return service ~owner:user_owner
           ~session_id:started.stripe_id
       with
      | Stripe.Checkout.Confirmed _ -> ()
      | _ -> Alcotest.fail "expected Confirmed after worker reconciled");
      let evt_after =
        Option.get (Store.find_webhook_event_by_stripe_id pool evt_id)
      in
      Alcotest.(check bool)
        "ledger marked processed" true
        (evt_after.status = Store.Processed))

let test_inline_mode_amount_mismatch_and_out_of_order () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Db_harness.with_sqlite_pool ~migrations_dir (fun pool _uri ->
      let fulfilled = ref [] in
      let hooks =
        {
          Stripe.Hooks.empty with
          on_checkout_payment_succeeded =
            Some
              (fun _tx info ->
                fulfilled := info.client_reference_id :: !fulfilled;
                Ok ());
        }
      in
      let fake = Fake_stripe.create ~clock ~livemode:false () in
      let service =
        Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
          ~secret_key:(Fake_stripe.secret_key fake)
          ~webhook_secret:(Fake_stripe.webhook_secret fake)
          ~execution_mode:Stripe.Config.Inline_in_request ~hooks ()
      in

      (* 1. One-time Checkout for an Organization owner with expected_amount = $49.00 *)
      let started =
        Result.get_ok
          (Stripe.Checkout.start_payment service ~owner:org_owner
             ~items:
               [
                 Stripe.Checkout.Inline_price_data
                   {
                     name = "Onboarding pass";
                     unit_amount = Money.usd_cents 4900L;
                     quantity = 1;
                   };
               ]
             ~expected_amount:(Money.usd_cents 4900L)
             ~client_reference_id:"order-org-1"
             ~success_url:"https://app.example.test/billing?ok=1"
             ~cancel_url:"https://app.example.test/billing?cancel=1" ())
      in
      (* Tampered amount ($1.00 instead of $49.00) must refuse fulfillment! *)
      let bad_evt = Ids.Event_id.of_string_exn "evt_bad_amt_1" in
      let _ =
        Fake_stripe.deliver_checkout_completed fake ~service
          ~session_id:started.stripe_id ~amount_total_minor:100L ~currency:"usd"
          ~event_id:bad_evt ()
      in
      Alcotest.(check int)
        "tampered amount did not fulfill" 0 (List.length !fulfilled);
      let bad_row =
        Option.get (Store.find_webhook_event_by_stripe_id pool bad_evt)
      in
      Alcotest.(check bool)
        "ledger marked failed" true
        (bad_row.status = Store.Webhook_failed);
      Alcotest.(check (option string))
        "failure_code is amount_mismatch" (Some "amount_mismatch")
        bad_row.failure_code;

      (* Now deliver valid $49.00 settlement -> fulfills inline! *)
      let good_evt = Ids.Event_id.of_string_exn "evt_good_amt_1" in
      let resp =
        Fake_stripe.deliver_checkout_completed fake ~service
          ~session_id:started.stripe_id ~amount_total_minor:4900L
          ~currency:"usd" ~event_id:good_evt ()
      in
      Alcotest.(check int)
        "inline returns 200" 200
        (Camavel_http.Response.status resp);
      Alcotest.(check int) "fulfilled once" 1 (List.length !fulfilled);
      Alcotest.(check (option string))
        "client_reference_id passed to hook" (Some "order-org-1")
        (List.hd !fulfilled);

      (* 2. Out-of-order subscription webhooks converge via canonical pull *)
      let cust = Option.get (Store.find_customer_by_owner pool org_owner) in
      let sub_id = Ids.Subscription_id.of_string_exn "sub_ooo_1" in
      let now_s = Int64.of_float (Eio.Time.now clock) in
      (* Stripe's canonical state is ALREADY active even though 'created' arrives after 'updated' *)
      Fake_stripe.set_subscription_json fake ~id:sub_id
        (Fake_stripe.subscription_json ~id:sub_id
           ~customer_id:cust.stripe_customer_id ~livemode:false ~status:"active"
           ~current_period_start_s:now_s
           ~current_period_end_s:(Int64.add now_s 2_592_000L)
           ());
      let r1 =
        Fake_stripe.deliver_event fake ~service
          ~event_type:"customer.subscription.updated"
          ~object_id:(Ids.Subscription_id.to_string sub_id)
          ~customer_id:cust.stripe_customer_id ()
      in
      let r2 =
        Fake_stripe.deliver_event fake ~service
          ~event_type:"customer.subscription.created"
          ~object_id:(Ids.Subscription_id.to_string sub_id)
          ~customer_id:cust.stripe_customer_id ()
      in
      Alcotest.(check int) "updated ok" 200 (Camavel_http.Response.status r1);
      Alcotest.(check int) "created ok" 200 (Camavel_http.Response.status r2);
      let sub = Option.get (Store.find_subscription_by_stripe_id pool sub_id) in
      Alcotest.(check bool)
        "converged to active" true
        (sub.stripe_status = Subscription.Active))

let test_invoice_and_customer_webhooks () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Db_harness.with_sqlite_pool ~migrations_dir (fun pool _uri ->
      let paid_invoices = ref [] in
      let failed_invoices = ref [] in
      let hooks =
        {
          Stripe.Hooks.empty with
          on_invoice_paid =
            Some
              (fun _tx inv ->
                paid_invoices := inv.stripe_invoice_id :: !paid_invoices;
                Ok ());
          on_payment_failed =
            Some
              (fun _tx inv ->
                failed_invoices := inv.stripe_invoice_id :: !failed_invoices;
                Ok ());
        }
      in
      let fake = Fake_stripe.create ~clock ~livemode:false () in
      let service =
        Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
          ~secret_key:(Fake_stripe.secret_key fake)
          ~webhook_secret:(Fake_stripe.webhook_secret fake)
          ~execution_mode:Stripe.Config.Inline_in_request ~hooks ()
      in
      let cust =
        Result.get_ok
          (Stripe.Customers.ensure service ~owner:org_owner
             ~email:"billing@orbital.test" ())
      in
      let now_s = Int64.of_float (Eio.Time.now clock) in
      (* 1. customer.updated syncs non-PII pm_* display summary and tax_exempt *)
      Fake_stripe.set_customer_json fake ~id:cust.stripe_customer_id
        (`Assoc
           [
             ("id", `String (Ids.Customer_id.to_string cust.stripe_customer_id));
             ("livemode", `Bool false);
             ("tax_exempt", `String "reverse");
             ( "invoice_settings",
               `Assoc
                 [
                   ( "default_payment_method",
                     `Assoc
                       [
                         ("type", `String "card");
                         ( "card",
                           `Assoc
                             [
                               ("brand", `String "visa");
                               ("last4", `String "4242");
                               ("exp_month", `Int 8);
                               ("exp_year", `Int 2029);
                             ] );
                       ] );
                 ] );
           ]);
      let r_cust =
        Fake_stripe.deliver_event fake ~service ~event_type:"customer.updated"
          ~object_id:(Ids.Customer_id.to_string cust.stripe_customer_id)
          ~customer_id:cust.stripe_customer_id ()
      in
      Alcotest.(check int)
        "customer.updated 200" 200
        (Camavel_http.Response.status r_cust);
      let updated_cust =
        Option.get (Store.find_customer_by_owner pool org_owner)
      in
      Alcotest.(check (option string))
        "pm_last4 synced" (Some "4242") updated_cust.pm_last4;
      Alcotest.(check bool)
        "tax_exempt reverse" true
        (updated_cust.tax_exempt = Store.Reverse);

      (* 2. invoice.paid and invoice.payment_failed upsert billing_invoices and invoke hooks *)
      let inv_paid = Ids.Invoice_id.of_string_exn "in_paid_1" in
      Fake_stripe.set_invoice_json fake ~id:inv_paid
        (`Assoc
           [
             ("id", `String "in_paid_1");
             ( "customer",
               `String (Ids.Customer_id.to_string cust.stripe_customer_id) );
             ("livemode", `Bool false);
             ("number", `String "INV-2026-0100");
             ("status", `String "paid");
             ("currency", `String "usd");
             ("subtotal", `Int 2682);
             ("tax", `Int 218);
             ("total", `Int 2900);
             ("amount_due", `Int 0);
             ("amount_paid", `Int 2900);
             ("created", `Intlit (Int64.to_string now_s));
             ( "status_transitions",
               `Assoc [ ("paid_at", `Intlit (Int64.to_string now_s)) ] );
           ]);
      let r_paid =
        Fake_stripe.deliver_event fake ~service ~event_type:"invoice.paid"
          ~object_id:"in_paid_1" ~customer_id:cust.stripe_customer_id ()
      in
      Alcotest.(check int)
        "invoice.paid 200" 200
        (Camavel_http.Response.status r_paid);
      Alcotest.(check int)
        "on_invoice_paid fired" 1
        (List.length !paid_invoices);
      let stored_inv =
        Option.get (Store.find_invoice_by_stripe_id pool inv_paid)
      in
      Alcotest.(check int64)
        "stored invoice tax_minor" 218L stored_inv.tax_minor;

      let inv_fail = Ids.Invoice_id.of_string_exn "in_fail_1" in
      Fake_stripe.set_invoice_json fake ~id:inv_fail
        (`Assoc
           [
             ("id", `String "in_fail_1");
             ( "customer",
               `String (Ids.Customer_id.to_string cust.stripe_customer_id) );
             ("livemode", `Bool false);
             ("status", `String "open");
             ("currency", `String "usd");
             ("subtotal", `Int 2900);
             ("tax", `Int 0);
             ("total", `Int 2900);
             ("amount_due", `Int 2900);
             ("amount_paid", `Int 0);
             ("created", `Intlit (Int64.to_string now_s));
           ]);
      let r_fail =
        Fake_stripe.deliver_event fake ~service
          ~event_type:"invoice.payment_failed" ~object_id:"in_fail_1"
          ~customer_id:cust.stripe_customer_id ()
      in
      Alcotest.(check int)
        "invoice.payment_failed 200" 200
        (Camavel_http.Response.status r_fail);
      Alcotest.(check int)
        "on_payment_failed fired" 1
        (List.length !failed_invoices))

let test_webhook_security_and_secret_redaction () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  Db_harness.with_sqlite_pool ~migrations_dir (fun pool _uri ->
      let secret_token = "sk_test_very_sensitive_bearer_999999" in
      let wh_token = "whsec_very_sensitive_hmac_888888" in
      let sk = Result.get_ok (Camavel.Secret.of_nonempty_token secret_token) in
      let wh = Result.get_ok (Camavel.Secret.of_nonempty_token wh_token) in
      let fake =
        Fake_stripe.create ~clock ~livemode:false ~secret_key:sk
          ~webhook_secret:wh ()
      in
      let service =
        Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
          ~secret_key:sk ~webhook_secret:wh
          ~execution_mode:Stripe.Config.Inline_in_request ()
      in
      (* Missing signature -> 400 *)
      let missing_req =
        Camavel_http.Request.make_test ~body:"{}" Camavel_http.Method.POST
          "/webhooks/stripe"
      in
      Alcotest.(check int)
        "missing sig -> 400" 400
        (Camavel_http.Response.status
           (Stripe.Webhook.handle service missing_req));

      (* Wrong signing secret -> 401 *)
      let wrong_wh =
        Result.get_ok (Camavel.Secret.of_nonempty_token "whsec_wrong_secret")
      in
      let bad_sig_resp =
        Fake_stripe.deliver_event fake ~service ~secret:wrong_wh
          ~event_type:"customer.updated" ~object_id:"cus_1" ()
      in
      Alcotest.(check int)
        "invalid sig -> 401" 401
        (Camavel_http.Response.status bad_sig_resp);

      (* Stale timestamp (> 300s old) -> 400 *)
      let stale_ts = Int64.sub (Int64.of_float (Eio.Time.now clock)) 600L in
      let stale_resp =
        Fake_stripe.deliver_event fake ~service ~timestamp:stale_ts
          ~event_type:"customer.updated" ~object_id:"cus_1" ()
      in
      Alcotest.(check int)
        "stale timestamp -> 400" 400
        (Camavel_http.Response.status stale_resp);

      (* Livemode mismatch (live event delivered to test key service) -> 400 *)
      let live_mismatch =
        Fake_stripe.deliver_event fake ~service ~livemode:true
          ~event_type:"customer.updated" ~object_id:"cus_1" ()
      in
      Alcotest.(check int)
        "livemode mismatch -> 400" 400
        (Camavel_http.Response.status live_mismatch);
      Alcotest.(check bool)
        "livemode_mismatch error" true
        (contains "livemode_mismatch"
           (Camavel_http.Response.body_string live_mismatch));

      (* Secret redaction when Stripe HTTP error echoes secret text *)
      Fake_stripe.fail_next_checkout_create fake
        (Camavel_http.Client.Fake.Respond
           (Camavel_http.Client.Fake.json_response
              ~status:Camavel_http.Status.bad_request
              (`Assoc
                 [
                   ( "error",
                     `Assoc
                       [
                         ("type", `String "invalid_request_error");
                         ("code", `String "bad_param");
                         ( "message",
                           `String
                             ("Leaked " ^ secret_token ^ " and " ^ wh_token) );
                       ] );
                 ])));
      let res =
        Stripe.Checkout.start_payment service ~owner:org_owner
          ~items:
            [
              Stripe.Checkout.Price
                {
                  price = Ids.Price_id.of_string_exn "price_1";
                  quantity = Some 1;
                };
            ]
          ~success_url:"https://app.example.test/ok"
          ~cancel_url:"https://app.example.test/cancel" ()
      in
      match res with
      | Ok _ -> Alcotest.fail "expected HTTP 400 error"
      | Error err ->
          let msg = Stripe.Checkout.error_to_string err in
          Alcotest.(check bool)
            "secret_key scrubbed from error" false
            (contains secret_token msg);
          Alcotest.(check bool)
            "webhook_secret scrubbed from error" false (contains wh_token msg);
          Alcotest.(check bool)
            "redacted marker present" true
            (contains "<REDACTED>" msg))

let () =
  Mirage_crypto_rng_unix.use_default ();
  Alcotest.run "camavel_facture_checkout_and_webhooks"
    [
      ( "checkout_and_webhooks",
        [
          Alcotest.test_case
            "checkout reservation idempotency, double-click reuse, and Jobs \
             queue worker"
            `Quick test_checkout_reservation_idempotency_and_jobs_queue;
          Alcotest.test_case
            "Inline_in_request mode, amount mismatch rejection, and \
             out-of-order convergence"
            `Quick test_inline_mode_amount_mismatch_and_out_of_order;
          Alcotest.test_case
            "webhook signature/replay/livemode guards and secret redaction"
            `Quick test_webhook_security_and_secret_redaction;
          Alcotest.test_case
            "customer.updated and invoice.paid/payment_failed webhook hooks"
            `Quick test_invoice_and_customer_webhooks;
        ] );
    ]
