(* MIT License. Dual-dialect offline tests for Checkout reservations, signed webhooks,
   Jobs vs Inline_in_request execution, GDPR isolation, Basil+ payloads, and secret redaction. *)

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

let make_moving_clock () =
  let c = Eio_mock.Clock.make () in
  let now = ref 1_800_000_000.0 in
  Eio_mock.Clock.set_time c !now;
  ( (c :> float Eio.Time.clock_ty Eio.Resource.t),
    fun seconds ->
      now := !now +. seconds;
      Eio_mock.Clock.set_time c !now )

let make_clock () =
  let c = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time c 1_800_000_000.0;
  (c :> float Eio.Time.clock_ty Eio.Resource.t)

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

let run_billing_worker_once ~clock ~pool ~service =
  Eio.Switch.run @@ fun sw ->
  let registry = Camavel_db.Jobs.Registry.create () in
  Stripe.Webhook.register_jobs service registry;
  let cfg =
    Camavel_db.Worker.default_config ~queues:[ "billing" ] ~once:true
      (Camavel_db.Pool.dialect pool)
  in
  Camavel_db.Worker.run ~sw ~clock ~pool ~registry ~config:cfg ()

let test_checkout_reservation_idempotency_and_jobs_queue _dialect pool =
  let clock = make_clock () in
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
  let price_annual = Ids.Price_id.of_string_exn "price_team_annual" in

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
      ~success_url:"https://app.example.test/settings/billing?checkout=success"
      ~cancel_url:"https://app.example.test/settings/billing?checkout=cancelled"
      ()
  in
  Alcotest.(check bool)
    "first attempt timed out" true
    (Result.is_error first_attempt);

  (* 2. Retry with identical request reuses the EXACT persisted Idempotency-Key *)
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
  Alcotest.(check int) "2 checkout POST attempts" 2 (List.length checkout_posts);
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

  (* 3. Double-click with SAME parameters reuses open session *)
  let double_click =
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
  Alcotest.(check bool)
    "double-click reused open session" true double_click.reused;
  Alcotest.(check string)
    "same cs_ id"
    (Ids.Checkout_session_id.to_string started.stripe_id)
    (Ids.Checkout_session_id.to_string double_click.stripe_id);

  (* 4. Transient GET error on reuse check returns Stripe_api instead of silently creating a 2nd session *)
  Fake_stripe.fail_next_get fake
    (Camavel_http.Client.Fake.Fail
       (Camavel_http.Client.Timeout
          {
            url = "https://api.stripe.com/v1/checkout/sessions";
            timeout_s = 5.0;
          }));
  let transient_reuse =
    Stripe.Checkout.start_subscription service ~owner:user_owner
      ~customer_email:"buyer@example.test"
      ~items:[ Stripe.Checkout.Price { price; quantity = Some 3 } ]
      ~trial_days:14 ~automatic_tax:Stripe.Checkout.Enabled
      ~tax_id_collection:Stripe.Checkout.Enabled
      ~success_url:"https://app.example.test/settings/billing?checkout=success"
      ~cancel_url:"https://app.example.test/settings/billing?checkout=cancelled"
      ()
  in
  Alcotest.(check bool)
    "transient GET error propagated" true
    (Result.is_error transient_reuse);

  (* 5. Changing plan/items MUST NOT reuse mismatched open session *)
  let changed_plan =
    Result.get_ok
      (Stripe.Checkout.start_subscription service ~owner:user_owner
         ~customer_email:"buyer@example.test"
         ~items:
           [ Stripe.Checkout.Price { price = price_annual; quantity = Some 1 } ]
         ~success_url:
           "https://app.example.test/settings/billing?checkout=success"
         ~cancel_url:
           "https://app.example.test/settings/billing?checkout=cancelled"
         ())
  in
  Alcotest.(check bool)
    "changed plan created new session" false changed_plan.reused;
  Alcotest.(check bool)
    "changed plan got distinct cs_ id" false
    (Ids.Checkout_session_id.equal started.stripe_id changed_plan.stripe_id);

  (* 6. Explicit idempotency_key: retry with same params reuses, changed params rejected cleanly *)
  let explicit_key = Ids.Idempotency_key.of_string_exn "explicit:order:1001" in
  let explicit_1 =
    Result.get_ok
      (Stripe.Checkout.start_payment service ~owner:user_owner
         ~items:[ Stripe.Checkout.Price { price; quantity = Some 1 } ]
         ~expected_amount:(Money.usd_cents 2900L) ~idempotency_key:explicit_key
         ~success_url:"https://app.example.test/ok"
         ~cancel_url:"https://app.example.test/cancel" ())
  in
  let explicit_2 =
    Result.get_ok
      (Stripe.Checkout.start_payment service ~owner:user_owner
         ~items:[ Stripe.Checkout.Price { price; quantity = Some 1 } ]
         ~expected_amount:(Money.usd_cents 2900L) ~idempotency_key:explicit_key
         ~success_url:"https://app.example.test/ok"
         ~cancel_url:"https://app.example.test/cancel" ())
  in
  Alcotest.(check bool) "explicit key retry reused" true explicit_2.reused;
  Alcotest.(check string)
    "explicit key same cs_ id"
    (Ids.Checkout_session_id.to_string explicit_1.stripe_id)
    (Ids.Checkout_session_id.to_string explicit_2.stripe_id);
  let explicit_mismatch =
    Stripe.Checkout.start_payment service ~owner:user_owner
      ~items:[ Stripe.Checkout.Price { price; quantity = Some 2 } ]
      ~expected_amount:(Money.usd_cents 5800L) ~idempotency_key:explicit_key
      ~success_url:"https://app.example.test/ok"
      ~cancel_url:"https://app.example.test/cancel" ()
  in
  Alcotest.(check bool)
    "explicit key mismatch returns Invalid_input" true
    (match explicit_mismatch with
    | Error (Stripe.Checkout.Invalid_input _) -> true
    | _ -> false);
  let explicit_cross_owner =
    Stripe.Checkout.start_payment service ~owner:org_owner
      ~items:[ Stripe.Checkout.Price { price; quantity = Some 1 } ]
      ~expected_amount:(Money.usd_cents 2900L) ~idempotency_key:explicit_key
      ~success_url:"https://app.example.test/ok"
      ~cancel_url:"https://app.example.test/cancel" ()
  in
  Alcotest.(check bool)
    "explicit key cross-customer collision returns Invalid_input" true
    (match explicit_cross_owner with
    | Error (Stripe.Checkout.Invalid_input _) -> true
    | _ -> false);

  (* 7. Redirect-before-webhook return reports Pending_webhook *)
  (match
     Stripe.Checkout.reconcile_return service ~owner:user_owner
       ~session_id:started.stripe_id
   with
  | Stripe.Checkout.Pending_webhook _ -> ()
  | _ -> Alcotest.fail "expected Pending_webhook before webhook arrives");

  (* 8. Deliver signed webhook in default Jobs_queue mode -> queues job *)
  let evt_id = Ids.Event_id.of_string_exn "evt_checkout_sub_1" in
  let resp =
    Fake_stripe.deliver_checkout_completed fake ~service
      ~session_id:started.stripe_id ~event_id:evt_id ()
  in
  Alcotest.(check int)
    "webhook returns 200" 200
    (Camavel_http.Response.status resp);
  let summary = run_billing_worker_once ~clock ~pool ~service in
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

  (* 9. Late checkout.session.expired webhook must not regress Complete status *)
  let _ =
    Fake_stripe.deliver_event fake ~service
      ~event_type:"checkout.session.expired"
      ~object_id:(Ids.Checkout_session_id.to_string started.stripe_id)
      ()
  in
  let _ = run_billing_worker_once ~clock ~pool ~service in
  (match
     Stripe.Checkout.reconcile_return service ~owner:user_owner
       ~session_id:started.stripe_id
   with
  | Stripe.Checkout.Confirmed _ -> ()
  | _ -> Alcotest.fail "checkout.session.expired regressed Confirmed status");

  (* 10. mark_checkout_open after Complete must NOT regress Complete back to Open *)
  let completed_row =
    Option.get (Store.find_checkout_by_stripe_id pool started.stripe_id)
  in
  let after_open =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Ok
             (Store.mark_checkout_open tx ~id:completed_row.id
                ~stripe_session_id:started.stripe_id ~now:(Fake_stripe.now fake))))
  in
  Alcotest.(check bool)
    "mark_checkout_open preserves Complete" true
    (after_open.status = Store.Complete);

  (* 11. When Stripe reports an open checkout session as expired on GET reuse check,
         close local row as Expired and start a fresh session *)
  let expired_on_stripe =
    Result.get_ok
      (Stripe.Checkout.start_payment service ~owner:user_owner
         ~items:[ Stripe.Checkout.Price { price; quantity = Some 1 } ]
         ~expected_amount:(Money.usd_cents 1500L)
         ~success_url:"https://app.example.test/ok"
         ~cancel_url:"https://app.example.test/cancel" ())
  in
  let cust_user = Option.get (Store.find_customer_by_owner pool user_owner) in
  Fake_stripe.set_checkout_json fake ~id:expired_on_stripe.stripe_id
    (`Assoc
       [
         ( "id",
           `String
             (Ids.Checkout_session_id.to_string expired_on_stripe.stripe_id) );
         ("livemode", `Bool false);
         ("mode", `String "payment");
         ("status", `String "expired");
         ("payment_status", `String "unpaid");
         ( "customer",
           `String (Ids.Customer_id.to_string cust_user.stripe_customer_id) );
       ]);
  let fresh_after_expired =
    Result.get_ok
      (Stripe.Checkout.start_payment service ~owner:user_owner
         ~items:[ Stripe.Checkout.Price { price; quantity = Some 1 } ]
         ~expected_amount:(Money.usd_cents 1500L)
         ~success_url:"https://app.example.test/ok"
         ~cancel_url:"https://app.example.test/cancel" ())
  in
  Alcotest.(check bool)
    "created fresh session after prior session expired on Stripe" false
    fresh_after_expired.reused;
  let expired_row =
    Option.get
      (Store.find_checkout_by_stripe_id pool expired_on_stripe.stripe_id)
  in
  Alcotest.(check bool)
    "prior session closed locally as Expired" true
    (expired_row.status = Store.Expired);

  (* 12. When Stripe reports an open checkout session as already complete on GET
         before the webhook arrives, refuse duplicate checkout creation cleanly and
         preserve status=Open so webhook reconciliation still transitions Open -> Complete *)
  Fake_stripe.set_checkout_json fake ~id:fresh_after_expired.stripe_id
    (`Assoc
       [
         ( "id",
           `String
             (Ids.Checkout_session_id.to_string fresh_after_expired.stripe_id)
         );
         ("livemode", `Bool false);
         ("mode", `String "payment");
         ("status", `String "complete");
         ("payment_status", `String "paid");
         ("amount_total", `Int 1500);
         ("currency", `String "usd");
         ( "customer",
           `String (Ids.Customer_id.to_string cust_user.stripe_customer_id) );
       ]);
  Alcotest.(check bool)
    "duplicate attempt while complete on Stripe rejected cleanly" true
    (match
       Stripe.Checkout.start_payment service ~owner:user_owner
         ~items:[ Stripe.Checkout.Price { price; quantity = Some 1 } ]
         ~expected_amount:(Money.usd_cents 1500L)
         ~success_url:"https://app.example.test/ok"
         ~cancel_url:"https://app.example.test/cancel" ()
     with
    | Error (Stripe.Checkout.Invalid_input _) -> true
    | _ -> false);
  let awaiting_wh =
    Option.get
      (Store.find_checkout_by_stripe_id pool fresh_after_expired.stripe_id)
  in
  Alcotest.(check bool)
    "status remains Open until webhook reconciles" true
    (awaiting_wh.status = Store.Open)

let expired_ids fake =
  List.filter_map
    (fun (r : Camavel_http.Client.recorded_request) ->
      let path = Uri.path (Uri.of_string r.url) in
      if String.ends_with ~suffix:"/expire" path then
        Some (List.nth (String.split_on_char '/' path) 4)
      else None)
    (Fake_stripe.recorded_requests fake)

let test_lapsed_checkout_is_expired_at_stripe _dialect pool =
  let clock, advance = make_moving_clock () in
  seed_user pool;
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ~execution_mode:Stripe.Config.Inline_in_request ()
  in
  let start ?(price = "price_team_monthly") () =
    Stripe.Checkout.start_subscription service ~owner:user_owner
      ~items:
        [
          Stripe.Checkout.Price
            { price = Ids.Price_id.of_string_exn price; quantity = Some 1 };
        ]
      ~ttl_s:60 ~success_url:"https://app.example.test/ok"
      ~cancel_url:"https://app.example.test/cancel" ()
  in
  let id (s : Stripe.Checkout.started_session) =
    Ids.Checkout_session_id.to_string s.stripe_id
  in
  let first = Result.get_ok (start ()) in
  advance 61.0;
  (* Stripe is unavailable: do not create a second payable session. *)
  Fake_stripe.fail_next_checkout_expire fake
    (Camavel_http.Client.Fake.Fail
       (Camavel_http.Client.Timeout { url = "x"; timeout_s = 1.0 }));
  (match start () with
  | Error (Stripe.Checkout.Stripe_api _) -> ()
  | _ -> Alcotest.fail "expected the outage to stop a replacement");
  Fake_stripe.clear_recorded fake;
  (* Another plan of the same subscription also replaces it. *)
  let second = Result.get_ok (start ~price:"price_team_annual" ()) in
  Alcotest.(check (list string))
    "old session expired"
    [ id first ]
    (expired_ids fake);
  Alcotest.(check bool)
    "local row expired" true
    ((Option.get (Store.find_checkout_by_stripe_id pool first.stripe_id)).status
   = Store.Expired);
  let returned (s : Stripe.Checkout.started_session) =
    match
      Stripe.Checkout.reconcile_return service ~owner:user_owner
        ~session_id:s.stripe_id
    with
    | Stripe.Checkout.Confirmed _ -> "confirmed"
    | Pending_webhook _ -> "pending"
    | Expired _ -> "expired"
    | Not_found | Owner_mismatch -> "other"
  in
  (* The customer paid after the local limit, before the webhook. *)
  advance 61.0;
  Fake_stripe.set_checkout_json fake ~id:second.stripe_id
    (`Assoc
       [
         ("id", `String (id second));
         ("status", `String "complete");
         ("subscription", `String "sub_not_synced");
       ]);
  Alcotest.(check string) "paid session is pending" "pending" (returned second);
  (match start () with
  | Error (Stripe.Checkout.Invalid_input _) -> ()
  | _ -> Alcotest.fail "expected a paid checkout to stop a replacement");
  Alcotest.(check bool)
    "row stays open for the webhook" true
    ((Option.get (Store.find_checkout_by_stripe_id pool second.stripe_id))
       .status = Store.Open)

let test_redelivery_requeues_unsettled_event _dialect pool =
  let clock = make_clock () in
  seed_user pool;
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ~execution_mode:(Stripe.Config.Jobs_queue { queue = "billing" })
      ()
  in
  let spec = Stripe.Webhook.job_spec service in
  let window ~rng =
    List.init (spec.max_attempts - 1) (fun i ->
        Camavel_db.Jobs.compute_backoff_s ~rng spec.backoff ~attempt:(i + 1))
    |> List.fold_left ( +. ) 0.0
  in
  Alcotest.(check bool)
    "retries cover 24 hours on average" true
    (window ~rng:(fun half -> half /. 2.0) >= 86_400.0);
  let count sql =
    Camavel_db.Query.On_pool.find ~name:"test.count" pool
      Caqti_request.Infix.((Caqti_type.unit ->! Caqti_type.int) sql)
      ()
  in
  let jobs () = count "SELECT COUNT(*) FROM jobs" in
  let deliver () =
    ignore
      (Fake_stripe.deliver_event fake ~service
         ~event_id:(Ids.Event_id.of_string_exn "evt_redelivered")
         ~event_type:"unhandled.event" ~object_id:"obj_1" ())
  in
  deliver ();
  deliver ();
  Alcotest.(check int) "a queued event is not queued twice" 1 (jobs ());
  let exec sql =
    Camavel_db.Query.On_pool.exec ~name:"test.exec" pool
      Caqti_request.Infix.((Caqti_type.unit ->. Caqti_type.unit) sql)
      ()
  in
  (* The job used all its attempts. *)
  exec "DELETE FROM jobs";
  exec "UPDATE billing_webhook_events SET status = 'failed'";
  deliver ();
  Alcotest.(check int) "redelivery queues a failed event" 1 (jobs ());
  let summary = run_billing_worker_once ~clock ~pool ~service in
  Alcotest.(check int) "the event is settled" 1 summary.succeeded;
  deliver ();
  Alcotest.(check int) "a settled event is not queued" 0 (jobs ())

let test_invoice_and_active_customer_webhooks _dialect pool =
  let clock = make_clock () in
  let paid_invoices = ref [] in
  let failed_invoices = ref [] in
  let hooks =
    {
      Stripe.Hooks.empty with
      on_invoice_paid =
        Some
          (fun _tx (inv : Store.invoice) ->
            paid_invoices := inv.stripe_invoice_id :: !paid_invoices;
            Ok ());
      on_payment_failed =
        Some
          (fun _tx (inv : Store.invoice) ->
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
  let inv_paid_id = Ids.Invoice_id.of_string_exn "in_paid_1" in
  Fake_stripe.set_invoice_json fake ~id:inv_paid_id
    (`Assoc
       [
         ("id", `String "in_paid_1");
         ("livemode", `Bool false);
         ( "customer",
           `String (Ids.Customer_id.to_string cust.stripe_customer_id) );
         ("status", `String "paid");
         ("currency", `String "usd");
         ("amount_paid", `Int 4900);
         ("amount_due", `Int 4900);
       ]);
  let r_paid =
    Fake_stripe.deliver_event fake ~service ~event_type:"invoice.paid"
      ~object_id:"in_paid_1" ~customer_id:cust.stripe_customer_id ()
  in
  Alcotest.(check int)
    "invoice.paid 200" 200
    (Camavel_http.Response.status r_paid);
  Alcotest.(check int)
    "on_invoice_paid fired once" 1
    (List.length !paid_invoices);

  let inv_fail_id = Ids.Invoice_id.of_string_exn "in_fail_1" in
  Fake_stripe.set_invoice_json fake ~id:inv_fail_id
    (`Assoc
       [
         ("id", `String "in_fail_1");
         ("livemode", `Bool false);
         ( "customer",
           `String (Ids.Customer_id.to_string cust.stripe_customer_id) );
         ("status", `String "open");
         ("currency", `String "usd");
         ("amount_paid", `Int 0);
         ("amount_due", `Int 4900);
       ]);
  let r_fail =
    Fake_stripe.deliver_event fake ~service ~event_type:"invoice.payment_failed"
      ~object_id:"in_fail_1" ~customer_id:cust.stripe_customer_id ()
  in
  Alcotest.(check int)
    "invoice.payment_failed 200" 200
    (Camavel_http.Response.status r_fail);
  Alcotest.(check int)
    "on_payment_failed fired once" 1
    (List.length !failed_invoices);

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
                           ("brand", `String "mastercard");
                           ("last4", `String "5454");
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
    "active customer.updated 200" 200
    (Camavel_http.Response.status r_cust);
  let refreshed = Option.get (Store.find_customer_by_owner pool org_owner) in
  Alcotest.(check (option string))
    "pm_brand synced from expanded default_payment_method" (Some "mastercard")
    refreshed.pm_brand;
  Alcotest.(check (option string))
    "pm_last4 synced from expanded default_payment_method" (Some "5454")
    refreshed.pm_last4;
  Alcotest.(check bool)
    "tax_exempt synced" true
    (refreshed.tax_exempt = Store.Reverse)

let test_inline_retry_hooks_and_unpaid_modes _dialect pool =
  let clock = make_clock () in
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

  (* 1. One-time Checkout for Organization owner *)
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

  (* 2. Inline_in_request transient GET failure -> 500 + ledger 'failed' (not stuck 'processing')
        and retrying the EXACT same evt_id re-runs reconciliation and succeeds once! *)
  let retry_evt = Ids.Event_id.of_string_exn "evt_inline_retry_1" in
  Fake_stripe.fail_next_get fake
    (Camavel_http.Client.Fake.Fail
       (Camavel_http.Client.Timeout
          {
            url = "https://api.stripe.com/v1/checkout/sessions";
            timeout_s = 5.0;
          }));
  let resp_500 =
    Fake_stripe.deliver_checkout_completed fake ~service
      ~session_id:started.stripe_id ~amount_total_minor:4900L ~currency:"usd"
      ~event_id:retry_evt ()
  in
  Alcotest.(check int)
    "transient inline failure returns 500" 500
    (Camavel_http.Response.status resp_500);
  let row_after_fail =
    Option.get (Store.find_webhook_event_by_stripe_id pool retry_evt)
  in
  Alcotest.(check bool)
    "ledger marked failed, never stranded in processing" true
    (row_after_fail.status = Store.Webhook_failed);
  Alcotest.(check (option string))
    "sanitized failure_code recorded" (Some "stripe_timeout")
    row_after_fail.failure_code;
  Alcotest.(check int) "hook did not fire on failure" 0 (List.length !fulfilled);

  (* Stripe retries the exact same evt_inline_retry_1 -> succeeds! *)
  let resp_retry_ok =
    Fake_stripe.deliver_event fake ~service ~event_id:retry_evt
      ~event_type:"checkout.session.completed"
      ~object_id:(Ids.Checkout_session_id.to_string started.stripe_id)
      ()
  in
  Alcotest.(check int)
    "inline retry succeeds with 200" 200
    (Camavel_http.Response.status resp_retry_ok);
  Alcotest.(check int) "hook fired once on retry" 1 (List.length !fulfilled);

  (* Re-entrant reconcile_event call on already-processed event MUST NOT double-fire hooks *)
  let row_processed =
    Option.get (Store.find_webhook_event_by_stripe_id pool retry_evt)
  in
  ignore (Stripe.Reconcile.reconcile_event service row_processed);
  Alcotest.(check int) "hook still fired only once" 1 (List.length !fulfilled);

  (* 3. Subscription-mode unpaid checkout must NOT mark complete or fire hook *)
  let sub_cs =
    Result.get_ok
      (Stripe.Checkout.start_subscription service ~owner:org_owner
         ~items:
           [
             Stripe.Checkout.Price
               {
                 price = Ids.Price_id.of_string_exn "price_sub_unpaid";
                 quantity = Some 1;
               };
           ]
         ~success_url:"https://app.example.test/ok"
         ~cancel_url:"https://app.example.test/cancel" ())
  in
  let unpaid_sub_evt = Ids.Event_id.of_string_exn "evt_unpaid_sub_1" in
  let _ =
    Fake_stripe.deliver_checkout_completed fake ~service
      ~session_id:sub_cs.stripe_id ~payment_status:"unpaid"
      ~event_id:unpaid_sub_evt ()
  in
  let unpaid_row =
    Option.get (Store.find_webhook_event_by_stripe_id pool unpaid_sub_evt)
  in
  Alcotest.(check bool)
    "unpaid subscription checkout marked failed" true
    (unpaid_row.status = Store.Webhook_failed);
  Alcotest.(check int)
    "hook not fired for unpaid subscription checkout" 1 (List.length !fulfilled);
  let stored_sub_cs =
    Option.get (Store.find_checkout_by_stripe_id pool sub_cs.stripe_id)
  in
  Alcotest.(check bool)
    "unpaid subscription checkout remains open" true
    (stored_sub_cs.status = Store.Open);

  (* 4. Non-UUID metadata.reservation_id handled safely without SQL error *)
  let external_cs_id = Ids.Checkout_session_id.of_string_exn "cs_ext_nonuuid" in
  let cust = Option.get (Store.find_customer_by_owner pool org_owner) in
  Fake_stripe.set_checkout_json fake ~id:external_cs_id
    (`Assoc
       [
         ("id", `String "cs_ext_nonuuid");
         ("livemode", `Bool false);
         ("mode", `String "setup");
         ("status", `String "complete");
         ("payment_status", `String "no_payment_required");
         ( "customer",
           `String (Ids.Customer_id.to_string cust.stripe_customer_id) );
         ("metadata", `Assoc [ ("reservation_id", `String "not-a-valid-uuid") ]);
       ]);
  let setup_resp =
    Fake_stripe.deliver_event fake ~service
      ~event_type:"checkout.session.completed" ~object_id:"cs_ext_nonuuid"
      ~customer_id:cust.stripe_customer_id ()
  in
  Alcotest.(check int)
    "setup mode with non-UUID reservation_id returns 200" 200
    (Camavel_http.Response.status setup_resp);
  Alcotest.(check int)
    "setup mode never invokes on_checkout_payment_succeeded" 1
    (List.length !fulfilled)

let test_gdpr_long_org_and_basil_subscription _dialect pool =
  let clock = make_clock () in
  seed_user pool;
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ~execution_mode:Stripe.Config.Inline_in_request ()
  in

  (* 1. Customers.ensure with a 255-char Billable.org ID containing '/' *)
  let long_org_id = "org/" ^ String.make 251 'x' in
  let long_org = Billable.org_exn ~kind:"tenant" long_org_id in
  let cust_long =
    Result.get_ok (Stripe.Customers.ensure service ~owner:long_org ())
  in
  Alcotest.(check bool)
    "long org with '/' created Stripe customer" true
    (String.starts_with ~prefix:"cus_"
       (Ids.Customer_id.to_string cust_long.stripe_customer_id));

  (* 2. GDPR unlink + delayed customer.updated ignored + fresh Stripe customer on re-registration *)
  let cs_before_unlink =
    Result.get_ok
      (Stripe.Checkout.start_payment service ~owner:user_owner
         ~items:
           [
             Stripe.Checkout.Inline_price_data
               {
                 name = "One-off";
                 unit_amount = Money.usd_cents 1000L;
                 quantity = 1;
               };
           ]
         ~expected_amount:(Money.usd_cents 1000L)
         ~success_url:"https://app.example.test/ok"
         ~cancel_url:"https://app.example.test/cancel" ())
  in
  let user_cust_1 = Option.get (Store.find_customer_by_owner pool user_owner) in
  Alcotest.(check bool)
    "unlink_billable user" true
    (Stripe.Privacy.unlink_billable service ~owner:user_owner);
  Alcotest.(check bool)
    "unlink_billable long org" true
    (Stripe.Privacy.unlink_billable service ~owner:long_org);

  (* reconcile_return must NOT match stale user_id after unlink_billable *)
  (match
     Stripe.Checkout.reconcile_return service ~owner:user_owner
       ~session_id:cs_before_unlink.stripe_id
   with
  | Stripe.Checkout.Owner_mismatch -> ()
  | _ -> Alcotest.fail "expected Owner_mismatch after unlink_billable");

  (* Delayed customer.updated for erased User and Org must be Ignored and keep pm_* NULL *)
  List.iter
    (fun (scid : Ids.Customer_id.t) ->
      Fake_stripe.set_customer_json fake ~id:scid
        (`Assoc
           [
             ("id", `String (Ids.Customer_id.to_string scid));
             ("livemode", `Bool false);
             ("tax_exempt", `String "none");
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
                               ("last4", `String "9999");
                             ] );
                       ] );
                 ] );
           ]);
      let evt_id =
        Ids.Event_id.of_string_exn
          ("evt_late_cust_" ^ Ids.Customer_id.to_string scid)
      in
      let r =
        Fake_stripe.deliver_event fake ~service ~event_id:evt_id
          ~event_type:"customer.updated"
          ~object_id:(Ids.Customer_id.to_string scid)
          ~customer_id:scid ()
      in
      Alcotest.(check int)
        "late customer.updated 200" 200
        (Camavel_http.Response.status r);
      let wh_row =
        Option.get (Store.find_webhook_event_by_stripe_id pool evt_id)
      in
      Alcotest.(check bool) "marked ignored" true (wh_row.status = Store.Ignored);
      let erased = Option.get (Store.find_customer_by_stripe_id pool scid) in
      Alcotest.(check bool)
        "pm_last4 remains None" true
        (Option.is_none erased.pm_last4))
    [ user_cust_1.stripe_customer_id; cust_long.stripe_customer_id ];

  (* Verify reconcile_customer_event expanded invoice_settings.default_payment_method *)
  let cust_gets =
    Fake_stripe.recorded_requests fake
    |> List.filter (fun (r : Camavel_http.Client.recorded_request) ->
        r.meth = Camavel_http.Method.GET && contains "/v1/customers/" r.url)
  in
  Alcotest.(check bool)
    "customer GET requested expand[] for default_payment_method" true
    (List.exists
       (fun (r : Camavel_http.Client.recorded_request) ->
         contains "default_payment_method" r.url)
       cust_gets);

  (* Re-registering unlinked owner immediately creates a BRAND NEW Stripe customer *)
  let user_cust_2 =
    Result.get_ok (Stripe.Customers.ensure service ~owner:user_owner ())
  in
  Alcotest.(check bool)
    "fresh cus_ ID after GDPR re-registration" false
    (Ids.Customer_id.equal user_cust_1.stripe_customer_id
       user_cust_2.stripe_customer_id);

  (* 3. Basil+ / 2026-09-30.endive subscription with item-level periods + top-level cancel_at *)
  let sub_basil = Ids.Subscription_id.of_string_exn "sub_basil_1" in
  let now_s = Int64.of_float (Eio.Time.now clock) in
  let period_end_s = Int64.add now_s 864_000L in
  Fake_stripe.set_meter fake ~id:"mtr_basil" ~event_name:"basil_calls";
  Fake_stripe.set_subscription_json fake ~id:sub_basil
    (`Assoc
       [
         ("id", `String "sub_basil_1");
         ( "customer",
           `String (Ids.Customer_id.to_string user_cust_2.stripe_customer_id) );
         ("livemode", `Bool false);
         ("status", `String "active");
         ("currency", `String "usd");
         ("cancel_at_period_end", `Bool false);
         ("cancel_at", `Intlit (Int64.to_string period_end_s));
         ( "items",
           `Assoc
             [
               ( "data",
                 `List
                   [
                     `Assoc
                       [
                         ("id", `String "si_basil_1");
                         ("quantity", `Int 2);
                         ( "current_period_start",
                           `Intlit (Int64.to_string now_s) );
                         ( "current_period_end",
                           `Intlit (Int64.to_string period_end_s) );
                         ( "price",
                           `Assoc
                             [
                               ("id", `String "price_basil_pro");
                               ("product", `String "prod_basil_pro");
                               ( "recurring",
                                 `Assoc
                                   [
                                     ("usage_type", `String "metered");
                                     ("meter", `String "mtr_basil");
                                   ] );
                             ] );
                       ];
                   ] );
             ] );
       ]);
  let r_basil =
    Fake_stripe.deliver_event fake ~service
      ~event_type:"customer.subscription.updated" ~object_id:"sub_basil_1"
      ~customer_id:user_cust_2.stripe_customer_id ()
  in
  Alcotest.(check int)
    "basil sub synced" 200
    (Camavel_http.Response.status r_basil);
  let synced =
    Option.get (Store.find_subscription_by_stripe_id pool sub_basil)
  in
  Alcotest.(check (option string))
    "Stripe meter event name" (Some "basil_calls")
    (List.hd synced.items).meter_event_name;
  (* Stripe refuses the meter, as it does for a key that cannot read meters. *)
  Fake_stripe.remove_meter fake ~id:"mtr_basil";
  let r_refused =
    Fake_stripe.deliver_event fake ~service
      ~event_type:"customer.subscription.updated" ~object_id:"sub_basil_1"
      ~customer_id:user_cust_2.stripe_customer_id ()
  in
  Alcotest.(check int)
    "sync continues without the meter" 200
    (Camavel_http.Response.status r_refused);
  Alcotest.(check (option string))
    "stored meter event name is kept" (Some "basil_calls")
    (List.hd
       (Option.get (Store.find_subscription_by_stripe_id pool sub_basil)).items)
      .meter_event_name;
  Alcotest.(check bool)
    "current_period_end resolved from items.data" true
    (Option.is_some synced.current_period_end);
  Alcotest.(check bool)
    "grace period active via cancel_at" true
    (Subscription.on_grace_period ~now:(Fake_stripe.now fake) synced);

  (* 4. Malformed subscription item fails instead of silently dropping *)
  let sub_bad = Ids.Subscription_id.of_string_exn "sub_malformed_1" in
  Fake_stripe.set_subscription_json fake ~id:sub_bad
    (`Assoc
       [
         ("id", `String "sub_malformed_1");
         ( "customer",
           `String (Ids.Customer_id.to_string user_cust_2.stripe_customer_id) );
         ("livemode", `Bool false);
         ("status", `String "active");
         ("currency", `String "usd");
         ( "items",
           `Assoc
             [
               ( "data",
                 `List
                   [
                     `Assoc
                       [ ("id", `String "not_a_si_id"); ("quantity", `Int 1) ];
                   ] );
             ] );
       ]);
  let evt_bad_item = Ids.Event_id.of_string_exn "evt_bad_item_1" in
  let r_bad_item =
    Fake_stripe.deliver_event fake ~service ~event_id:evt_bad_item
      ~event_type:"customer.subscription.updated" ~object_id:"sub_malformed_1"
      ~customer_id:user_cust_2.stripe_customer_id ()
  in
  Alcotest.(check int)
    "malformed item surfaces error (500 inline)" 500
    (Camavel_http.Response.status r_bad_item);

  (* 5. Validation rejects empty/overlong subscription_name and negative expected_amount *)
  Alcotest.(check bool)
    "reject empty subscription_name" true
    (match
       Stripe.Checkout.start_subscription service ~owner:user_owner
         ~subscription_name:""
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
     with
    | Error (Stripe.Checkout.Invalid_input _) -> true
    | _ -> false);
  Alcotest.(check bool)
    "reject negative expected_amount" true
    (match
       Stripe.Checkout.start_payment service ~owner:user_owner
         ~items:
           [
             Stripe.Checkout.Price
               {
                 price = Ids.Price_id.of_string_exn "price_1";
                 quantity = Some 1;
               };
           ]
         ~expected_amount:(Money.usd_cents (-50L))
         ~success_url:"https://app.example.test/ok"
         ~cancel_url:"https://app.example.test/cancel" ()
     with
    | Error (Stripe.Checkout.Invalid_input _) -> true
    | _ -> false)

let test_webhook_security_and_secret_redaction _dialect pool =
  let clock = make_clock () in
  let secret_token = "sk_test_very_sensitive_bearer_999999" in
  let wh_token = "whsec_very_sensitive_hmac_888888" in
  let sk = Result.get_ok (Camavel.Secret.of_nonempty_token secret_token) in
  let wh = Result.get_ok (Camavel.Secret.of_nonempty_token wh_token) in
  let fake =
    Fake_stripe.create ~clock ~livemode:false ~secret_key:sk ~webhook_secret:wh
      ()
  in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:sk ~webhook_secret:wh
      ~execution_mode:Stripe.Config.Inline_in_request ()
  in
  let missing_req =
    Camavel_http.Request.make_test ~body:"{}" Camavel_http.Method.POST
      "/webhooks/stripe"
  in
  Alcotest.(check int)
    "missing sig -> 400" 400
    (Camavel_http.Response.status (Stripe.Webhook.handle service missing_req));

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

  let stale_ts = Int64.sub (Int64.of_float (Eio.Time.now clock)) 600L in
  let stale_resp =
    Fake_stripe.deliver_event fake ~service ~timestamp:stale_ts
      ~event_type:"customer.updated" ~object_id:"cus_1" ()
  in
  Alcotest.(check int)
    "stale timestamp -> 400" 400
    (Camavel_http.Response.status stale_resp);

  let live_mismatch =
    Fake_stripe.deliver_event fake ~service ~livemode:true
      ~event_type:"customer.updated" ~object_id:"cus_1" ()
  in
  Alcotest.(check int)
    "livemode mismatch -> 400" 400
    (Camavel_http.Response.status live_mismatch);

  (* Secret spanning past byte 300 in non-JSON body must be scrubbed BEFORE truncation *)
  let long_body = String.make 290 'A' ^ secret_token ^ " tail" in
  Fake_stripe.fail_next_checkout_create fake
    (Camavel_http.Client.Fake.Respond
       (Camavel_http.Client.Fake.response
          ~status:Camavel_http.Status.bad_request long_body));
  match
    Stripe.Checkout.start_payment service ~owner:org_owner
      ~items:
        [
          Stripe.Checkout.Price
            { price = Ids.Price_id.of_string_exn "price_1"; quantity = Some 1 };
        ]
      ~success_url:"https://app.example.test/ok"
      ~cancel_url:"https://app.example.test/cancel" ()
  with
  | Ok _ -> Alcotest.fail "expected HTTP 400 error"
  | Error err ->
      let msg = Stripe.Checkout.error_to_string err in
      Alcotest.(check bool)
        "secret prefix across byte 300 scrubbed" false
        (contains "sk_test_ve" msg);
      Alcotest.(check bool)
        "redacted marker present" true
        (contains "<REDACTED>" msg)

let () =
  Mirage_crypto_rng_unix.use_default ();
  Alcotest.run "camavel_facture_checkout_and_webhooks"
    [
      ( "checkout_expiry",
        Db_harness.dual_dialect_cases ~migrations_dir
          "lapsed checkout is expired at Stripe"
          test_lapsed_checkout_is_expired_at_stripe );
      ( "webhook_redelivery",
        Db_harness.dual_dialect_cases ~migrations_dir
          "redelivery queues an unsettled event"
          test_redelivery_requeues_unsettled_event );
      ( "checkout_and_jobs",
        Db_harness.dual_dialect_cases ~migrations_dir
          "checkout reservation idempotency, fingerprint reuse, explicit key, \
           and Jobs queue worker"
          test_checkout_reservation_idempotency_and_jobs_queue );
      ( "inline_and_modes",
        Db_harness.dual_dialect_cases ~migrations_dir
          "Inline_in_request retry, single-fire hooks, unpaid subscription, \
           and setup/non-UUID metadata"
          test_inline_retry_hooks_and_unpaid_modes );
      ( "gdpr_and_basil",
        Db_harness.dual_dialect_cases ~migrations_dir
          "long Org IDs, GDPR unlink + late customer.updated, and Basil+ \
           subscription periods/cancel_at"
          test_gdpr_long_org_and_basil_subscription );
      ( "invoices_and_customers",
        Db_harness.dual_dialect_cases ~migrations_dir
          "invoice.paid, invoice.payment_failed, and active customer.updated \
           expanded payment method sync"
          test_invoice_and_active_customer_webhooks );
      ( "security_and_redaction",
        Db_harness.dual_dialect_cases ~migrations_dir
          "webhook signature/replay/livemode guards and pre-truncation secret \
           redaction"
          test_webhook_security_and_secret_redaction );
    ]
