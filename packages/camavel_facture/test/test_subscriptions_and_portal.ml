(* MIT License. Dual-dialect offline tests for Phase 2 multi-item subscriptions,
   swaps, proration, trials, grace-period cancel/resume, concurrent swap races,
   Stripe Billing Portal redirects, and zero-N+1 query budgets. *)

open Camavel_facture
open Camavel_facture_testing
open Camavel_test

let user_a_s = "0194e7c2-5b1a-7c3e-9d40-6f2a8b1c4f01"
let user_b_s = "0194e7c2-5b1a-7c3e-9d40-6f2a8b1c4f02"
let user_a_id = Result.get_ok (Camavel_shared.Ids.User_id.of_string user_a_s)
let user_b_id = Result.get_ok (Camavel_shared.Ids.User_id.of_string user_b_s)
let owner_a = Billable.user user_a_id
let owner_b = Billable.user user_b_id
let org_owner = Billable.org_exn "org_phase2_acme"

let migrations_dir =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      "camavel-facture-phase2-migrations"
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
     );\n";
  write "0001_create_billing_tables.sql" Store.Migration.postgres_sql;
  write "0001_create_billing_tables.sqlite.sql" Store.Migration.sqlite_sql;
  dir

let make_clock_pair ?(t = 1_800_000_000.0) () =
  let mock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock t;
  (mock, (mock :> float Eio.Time.clock_ty Eio.Resource.t))

let seed_users pool =
  Camavel_db.Pool.with_connection pool (fun conn ->
      List.iter
        (fun (uid, email) ->
          match
            Camavel_db.Pool.Internal.exec_oneshot conn
              (Printf.sprintf
                 "INSERT INTO users (id, email, password_hash) VALUES ('%s', \
                  '%s', 'x')"
                 uid email)
          with
          | Ok () -> ()
          | Error err -> Alcotest.fail (Caqti_error.show err))
        [ (user_a_s, "alice@example.test"); (user_b_s, "bob@example.test") ])

let add_seconds t s =
  match Ptime.add_span t (Ptime.Span.of_int_s s) with Some t -> t | None -> t

let contains needle haystack =
  let nlen = String.length needle and hlen = String.length haystack in
  let rec loop i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  loop 0

let setup_inline_service ?(hooks = Stripe.Hooks.empty) ~clock pool =
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ~execution_mode:Stripe.Config.Inline_in_request ~hooks ()
  in
  (fake, service)

let test_multi_item_and_quantities _dialect pool =
  let _mock, clock = make_clock_pair () in
  seed_users pool;
  let fake, service = setup_inline_service ~clock pool in
  let p_team = Ids.Price_id.of_string_exn "price_team_monthly" in
  let p_sso = Ids.Price_id.of_string_exn "price_addon_sso" in
  let p_audit = Ids.Price_id.of_string_exn "price_addon_audit" in
  let started =
    Result.get_ok
      (Stripe.Checkout.start_subscription service ~owner:owner_a
         ~customer_email:"alice@example.test"
         ~items:
           [
             Stripe.Checkout.Price { price = p_team; quantity = Some 3 };
             Stripe.Checkout.Price { price = p_sso; quantity = Some 1 };
           ]
         ~success_url:
           "https://app.example.test/settings/billing?checkout=success"
         ~cancel_url:"https://app.example.test/settings/billing?checkout=cancel"
         ())
  in
  let resp =
    Fake_stripe.deliver_checkout_completed fake ~service
      ~session_id:started.stripe_id ()
  in
  Alcotest.(check int)
    "checkout webhook 200" 200
    (Camavel_http.Response.status resp);
  let subs = Store.list_subscriptions_for_owner pool owner_a in
  Alcotest.(check int) "1 multi-item subscription" 1 (List.length subs);
  let sub = List.hd subs in
  Alcotest.(check bool) "is_multi_item" true (Subscription.is_multi_item sub);
  Alcotest.(check bool)
    "primary_price_id None when multi-item" true
    (Option.is_none sub.primary_price_id);
  Alcotest.(check bool)
    "has team price" true
    (Subscription.has_price p_team sub);
  Alcotest.(check bool) "has sso price" true (Subscription.has_price p_sso sub);
  Alcotest.(check (option int))
    "team quantity 3" (Some 3)
    (Subscription.quantity_for_price p_team sub);
  Alcotest.(check int)
    "total licensed qty 4" 4
    (Subscription.total_licensed_quantity sub);

  (* Ambiguous swap/quantity without item_id or price fails on multi-item *)
  (match
     Stripe.Subscriptions.update_quantity service ~owner:owner_a
       ~subscription_id:sub.stripe_subscription_id ~quantity:5 ()
   with
  | Error (Stripe.Subscriptions.Invalid_input _) -> ()
  | _ -> Alcotest.fail "expected ambiguous multi-item quantity update to fail");

  (* Increment team seats by 2 via price selector *)
  let after_inc =
    Result.get_ok
      (Stripe.Subscriptions.increment_quantity service ~owner:owner_a
         ~subscription_id:sub.stripe_subscription_id ~price:p_team ~by:2 ())
  in
  Alcotest.(check (option int))
    "team quantity incremented to 5" (Some 5)
    (Subscription.quantity_for_price p_team after_inc);

  (* Decrement below 1 rejected before calling Stripe *)
  (match
     Stripe.Subscriptions.decrement_quantity service ~owner:owner_a
       ~subscription_id:sub.stripe_subscription_id ~price:p_sso ~by:1 ()
   with
  | Error (Stripe.Subscriptions.Invalid_input _) -> ()
  | _ -> Alcotest.fail "expected decrement to 0 to be rejected");

  (* Add a third price item, then remove the SSO item *)
  let after_add =
    Result.get_ok
      (Stripe.Subscriptions.add_price service ~owner:owner_a
         ~subscription_id:sub.stripe_subscription_id ~price:p_audit ~quantity:2
         ())
  in
  Alcotest.(check int) "now 3 items" 3 (List.length after_add.items);
  Alcotest.(check bool)
    "has audit addon" true
    (Subscription.has_price p_audit after_add);
  let sso_item = Option.get (Subscription.find_item_by_price p_sso after_add) in
  let after_rem =
    Result.get_ok
      (Stripe.Subscriptions.remove_item service ~owner:owner_a
         ~subscription_id:sub.stripe_subscription_id
         ~item_id:sso_item.stripe_item_id ())
  in
  Alcotest.(check int) "now 2 items" 2 (List.length after_rem.items);
  Alcotest.(check bool)
    "sso removed" false
    (Subscription.has_price p_sso after_rem);
  Alcotest.(check bool)
    "owner_b cannot mutate owner_a subscription" true
    (match
       Stripe.Subscriptions.add_price service ~owner:owner_b
         ~subscription_id:sub.stripe_subscription_id ~price:p_sso ()
     with
    | Error Stripe.Subscriptions.Owner_mismatch -> true
    | _ -> false)

let test_swaps_proration_and_failed_upgrade_rollback _dialect pool =
  let _mock, clock = make_clock_pair () in
  seed_users pool;
  let fake, service = setup_inline_service ~clock pool in
  let p_starter = Ids.Price_id.of_string_exn "price_starter_monthly" in
  let p_pro = Ids.Price_id.of_string_exn "price_pro_monthly" in
  let p_annual = Ids.Price_id.of_string_exn "price_pro_annual" in
  let started =
    Result.get_ok
      (Stripe.Checkout.start_subscription service ~owner:owner_a
         ~customer_email:"alice@example.test"
         ~items:
           [ Stripe.Checkout.Price { price = p_starter; quantity = Some 2 } ]
         ~success_url:
           "https://app.example.test/settings/billing?checkout=success"
         ~cancel_url:"https://app.example.test/settings/billing?checkout=cancel"
         ())
  in
  ignore
    (Fake_stripe.deliver_checkout_completed fake ~service
       ~session_id:started.stripe_id ());
  let sub = List.hd (Store.list_subscriptions_for_owner pool owner_a) in
  let now = Fake_stripe.now fake in

  (* 1. Failed upgrade under Pending_if_incomplete keeps old entitlement unchanged *)
  let inv_pending = Ids.Invoice_id.of_string_exn "in_3ds_pending_1" in
  Fake_stripe.simulate_pending_update_on_next_swap fake
    ~latest_invoice_id:inv_pending ();
  let after_pending =
    Result.get_ok
      (Stripe.Subscriptions.swap service ~owner:owner_a
         ~subscription_id:sub.stripe_subscription_id ~price:p_pro
         ~proration_behavior:Stripe.Subscriptions.Create_prorations
         ~payment_behavior:Stripe.Subscriptions.Pending_if_incomplete ())
  in
  Alcotest.(check bool)
    "pending_if_incomplete preserves starter price" true
    (Subscription.has_price p_starter after_pending);
  Alcotest.(check bool)
    "pending_if_incomplete does NOT grant pro early" false
    (Subscription.has_price p_pro after_pending);
  Alcotest.(check (option string))
    "latest_invoice updated for 3DS recovery" (Some "in_3ds_pending_1")
    (Option.map Ids.Invoice_id.to_string after_pending.latest_invoice_id);
  Alcotest.(check bool)
    "entitlement still starter only" false
    (Entitlement.check pool ~now ~owner:owner_a (Entitlement.has_price p_pro));

  (* 2. Failed swap_and_invoice (Error_if_incomplete) returns HTTP 402 and preserves local state *)
  Fake_stripe.fail_next_subscription_update fake
    (Camavel_http.Client.Fake.Respond
       (Camavel_http.Client.Fake.json_response ~status:402
          (`Assoc
             [
               ( "error",
                 `Assoc
                   [
                     ("type", `String "card_error");
                     ("code", `String "card_declined");
                     ("message", `String "Your card was declined.");
                   ] );
             ])));
  (match
     Stripe.Subscriptions.swap_and_invoice service ~owner:owner_a
       ~subscription_id:sub.stripe_subscription_id ~price:p_pro ()
   with
  | Error
      (Stripe.Subscriptions.Stripe_api
         (Stripe.Client.Http_error { status; code; _ }))
    when status = 402 && code = Some "card_declined" ->
      ()
  | _ -> Alcotest.fail "expected 402 card_declined from swap_and_invoice");
  Alcotest.(check bool)
    "failed swap_and_invoice leaves pro denied" false
    (Entitlement.check pool ~now ~owner:owner_a (Entitlement.has_price p_pro));

  (* 3. Successful swap with No_proration + billing_cycle_anchor[type]=now + explicit Idempotency-Key *)
  Fake_stripe.clear_recorded fake;
  let idem = Ids.Idempotency_key.of_string_exn "swap:alice:annual:1" in
  let swapped =
    Result.get_ok
      (Stripe.Subscriptions.swap service ~owner:owner_a
         ~subscription_id:sub.stripe_subscription_id ~price:p_annual ~quantity:4
         ~proration_behavior:Stripe.Subscriptions.No_proration
         ~billing_cycle_anchor:Stripe.Subscriptions.Now ~idempotency_key:idem ())
  in
  Alcotest.(check bool)
    "swapped to annual" true
    (Subscription.has_price p_annual swapped);
  Alcotest.(check (option int))
    "quantity updated to 4" (Some 4) swapped.quantity;
  let recs = Fake_stripe.recorded_requests fake in
  Alcotest.(check int) "1 POST sent" 1 (List.length recs);
  let req = List.hd recs in
  Alcotest.(check (option string))
    "explicit Idempotency-Key attached" (Some "swap:alice:annual:1")
    (Camavel_http.Headers.get req.headers "idempotency-key");
  Alcotest.(check bool)
    "Basil+ billing_cycle_anchor[type]=now encoded" true
    (contains "billing_cycle_anchor%5Btype%5D=now" req.body
    || contains "billing_cycle_anchor[type]=now" req.body);
  Alcotest.(check bool)
    "proration_behavior=none encoded" true
    (contains "proration_behavior=none" req.body)

let test_trials_grace_boundary_resume_and_cancel_now _dialect pool =
  let mock_clock, clock = make_clock_pair ~t:1_800_000_000.0 () in
  seed_users pool;
  let canceled_hook_count = ref 0 in
  let hooks =
    {
      Stripe.Hooks.empty with
      on_subscription_canceled =
        Some
          (fun _tx _sub ->
            incr canceled_hook_count;
            Ok ());
    }
  in
  let fake, service = setup_inline_service ~hooks ~clock pool in
  let p_team = Ids.Price_id.of_string_exn "price_team_monthly" in

  (* 1. Cardless generic trial on org owner *)
  let _org_cust =
    Result.get_ok (Stripe.Customers.ensure service ~owner:org_owner ())
  in
  let t0 = Fake_stripe.now fake in
  let trial_cutoff = add_seconds t0 3_600 in
  Alcotest.(check bool)
    "generic trial rejects past timestamp" true
    (Stripe.Customers.set_generic_trial service ~owner:org_owner
       ~trial_ends_at:(Some (add_seconds t0 (-10)))
    = Error `Invalid_trial_end);
  ignore
    (Result.get_ok
       (Stripe.Customers.set_generic_trial service ~owner:org_owner
          ~trial_ends_at:(Some trial_cutoff)));
  Alcotest.(check bool)
    "org entitled during generic trial" true
    (Entitlement.check pool ~now:t0 ~owner:org_owner
       (Entitlement.subscribed ()));
  Alcotest.(check bool)
    "org not entitled at exact generic trial cutoff" false
    (Entitlement.check pool ~now:trial_cutoff ~owner:org_owner
       (Entitlement.subscribed ()));
  ignore
    (Result.get_ok
       (Stripe.Customers.set_generic_trial service ~owner:org_owner
          ~trial_ends_at:None));
  Alcotest.(check bool)
    "org not entitled after clearing generic trial" false
    (Entitlement.check pool ~now:t0 ~owner:org_owner
       (Entitlement.subscribed ()));

  (* 2. Plan trial -> end_trial_now conversion -> cancel at period end -> grace boundary -> resume -> cancel_now *)
  let started =
    Result.get_ok
      (Stripe.Checkout.start_subscription service ~owner:owner_a
         ~customer_email:"alice@example.test"
         ~items:[ Stripe.Checkout.Price { price = p_team; quantity = Some 1 } ]
         ~trial_days:14
         ~success_url:
           "https://app.example.test/settings/billing?checkout=success"
         ~cancel_url:"https://app.example.test/settings/billing?checkout=cancel"
         ())
  in
  ignore
    (Fake_stripe.deliver_checkout_completed fake ~service
       ~session_id:started.stripe_id ());
  let trialing = List.hd (Store.list_subscriptions_for_owner pool owner_a) in
  Alcotest.(check bool)
    "trialing status" true
    (trialing.stripe_status = Subscription.Trialing);
  Alcotest.(check bool)
    "on_trial true" true
    (Subscription.on_trial ~now:t0 trialing);

  (* End trial immediately -> Active *)
  let active =
    Result.get_ok
      (Stripe.Subscriptions.end_trial_now service ~owner:owner_a
         ~subscription_id:trialing.stripe_subscription_id ())
  in
  Alcotest.(check bool)
    "converted to active" true
    (Subscription.is_active active);

  (* Cancel at period end -> Grace period *)
  let grace =
    Result.get_ok
      (Stripe.Subscriptions.cancel service ~owner:owner_a
         ~subscription_id:active.stripe_subscription_id ())
  in
  Alcotest.(check bool)
    "cancel_at_period_end true" true grace.cancel_at_period_end;
  let cutoff = Option.get grace.ends_at in
  let one_sec_before = add_seconds cutoff (-1) in
  Alcotest.(check bool)
    "entitled 1s before grace cutoff" true
    (Entitlement.check pool ~now:one_sec_before ~owner:owner_a
       (Entitlement.subscribed ~allow_grace:true ()));
  Alcotest.(check bool)
    "denied when allow_grace=false" false
    (Entitlement.check pool ~now:one_sec_before ~owner:owner_a
       (Entitlement.subscribed ~allow_grace:false ()));
  Alcotest.(check bool)
    "denied at exact cutoff second" false
    (Entitlement.check pool ~now:cutoff ~owner:owner_a
       (Entitlement.subscribed ~allow_grace:true ()));

  (* Advance clock to exact cutoff second -> resume must fail with Not_on_grace_period *)
  Eio_mock.Clock.set_time mock_clock (Ptime.to_float_s cutoff);
  (match
     Stripe.Subscriptions.resume service ~owner:owner_a
       ~subscription_id:grace.stripe_subscription_id ()
   with
  | Error Stripe.Subscriptions.Not_on_grace_period -> ()
  | _ -> Alcotest.fail "expected resume at exact cutoff to fail");

  (* Rewind 10s before cutoff -> resume succeeds without Checkout, sending only cancel_at_period_end=false *)
  Eio_mock.Clock.set_time mock_clock
    (Ptime.to_float_s (add_seconds cutoff (-10)));
  Fake_stripe.clear_recorded fake;
  let resumed =
    Result.get_ok
      (Stripe.Subscriptions.resume service ~owner:owner_a
         ~subscription_id:grace.stripe_subscription_id ())
  in
  let resume_posts =
    List.filter
      (fun (r : Camavel_http.Client.recorded_request) ->
        r.meth = Camavel_http.Method.POST)
      (Fake_stripe.recorded_requests fake)
  in
  Alcotest.(check int)
    "1 POST for cancel_at_period_end resume" 1 (List.length resume_posts);
  let resume_body = (List.hd resume_posts).body in
  Alcotest.(check bool)
    "cancel_at_period_end resume sends cancel_at_period_end=false" true
    (contains "cancel_at_period_end=false" resume_body);
  Alcotest.(check bool)
    "cancel_at_period_end resume does NOT send cancel_at" false
    (contains "cancel_at=" resume_body);
  Alcotest.(check bool)
    "resumed cancel_at_period_end=false" false resumed.cancel_at_period_end;
  Alcotest.(check bool)
    "resumed ends_at=None" true
    (Option.is_none resumed.ends_at);
  Alcotest.(check bool)
    "resumed is_active" true
    (Subscription.is_active resumed);

  (* Verify Fake_stripe rejects mutually exclusive cancel_at + cancel_at_period_end with HTTP 400 *)
  let bad_client =
    Stripe.Client.create ~client:(Fake_stripe.client fake)
      ~config:(Stripe.config service)
  in
  (match
     Stripe.Client.post_form bad_client
       ~idempotency_key:
         (Ids.Idempotency_key.of_string_exn "bad-both-cancel-flags")
       ("/v1/subscriptions/"
       ^ Ids.Subscription_id.to_string resumed.stripe_subscription_id)
       [ ("cancel_at_period_end", "false"); ("cancel_at", "") ]
   with
  | Error
      (Stripe.Client.Http_error
         { status = 400; error_type = Some "invalid_request_error"; _ }) ->
      ()
  | _ ->
      Alcotest.fail
        "expected Fake_stripe HTTP 400 invalid_request_error when both \
         cancel_at and cancel_at_period_end are sent");

  (* Schedule cancel_at future timestamp, reject past, then resume sending only cancel_at="" *)
  let now_resumed = Fake_stripe.now fake in
  Alcotest.(check bool)
    "cancel_at rejects past" true
    (match
       Stripe.Subscriptions.cancel_at service ~owner:owner_a
         ~subscription_id:resumed.stripe_subscription_id
         ~at:(add_seconds now_resumed (-5))
         ()
     with
    | Error (Stripe.Subscriptions.Invalid_input _) -> true
    | _ -> false);
  let future_cut = add_seconds now_resumed 86_400 in
  let sched =
    Result.get_ok
      (Stripe.Subscriptions.cancel_at service ~owner:owner_a
         ~subscription_id:resumed.stripe_subscription_id ~at:future_cut ())
  in
  Alcotest.(check bool)
    "cancel_at sets grace period" true
    (Subscription.on_grace_period ~now:now_resumed sched);
  Fake_stripe.clear_recorded fake;
  let resumed_from_cancel_at =
    Result.get_ok
      (Stripe.Subscriptions.resume service ~owner:owner_a
         ~subscription_id:sched.stripe_subscription_id ())
  in
  let resume_at_posts =
    List.filter
      (fun (r : Camavel_http.Client.recorded_request) ->
        r.meth = Camavel_http.Method.POST)
      (Fake_stripe.recorded_requests fake)
  in
  Alcotest.(check int)
    "1 POST for cancel_at resume" 1
    (List.length resume_at_posts);
  let resume_at_body = (List.hd resume_at_posts).body in
  Alcotest.(check bool)
    "cancel_at resume sends cancel_at=" true
    (contains "cancel_at=" resume_at_body);
  Alcotest.(check bool)
    "cancel_at resume does NOT send cancel_at_period_end" false
    (contains "cancel_at_period_end=" resume_at_body);
  Alcotest.(check bool)
    "resumed_from_cancel_at cancel_at_period_end=false" false
    resumed_from_cancel_at.cancel_at_period_end;
  Alcotest.(check bool)
    "resumed_from_cancel_at ends_at=None" true
    (Option.is_none resumed_from_cancel_at.ends_at);
  Alcotest.(check bool)
    "resumed_from_cancel_at is_active" true
    (Subscription.is_active resumed_from_cancel_at);

  (* Immediate cancel_now via DELETE + duplicate webhook/sync hook deduplication + monotonic SQL guard *)
  let canceled =
    Result.get_ok
      (Stripe.Subscriptions.cancel_now service ~owner:owner_a
         ~subscription_id:resumed_from_cancel_at.stripe_subscription_id
         ~prorate:true ())
  in
  Alcotest.(check bool)
    "canceled status" true
    (canceled.stripe_status = Subscription.Canceled);
  Alcotest.(check int)
    "on_subscription_canceled hook fired once on cancel_now" 1
    !canceled_hook_count;
  (* Follow-up customer.subscription.deleted webhook + explicit sync must NOT re-fire on_subscription_canceled *)
  let cust_a = Option.get (Store.find_customer_by_owner pool owner_a) in
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_type:"customer.subscription.deleted"
       ~object_id:
         (Ids.Subscription_id.to_string canceled.stripe_subscription_id)
       ~customer_id:cust_a.stripe_customer_id ());
  ignore
    (Result.get_ok
       (Stripe.Subscriptions.sync service ~owner:owner_a
          ~subscription_id:canceled.stripe_subscription_id));
  Alcotest.(check int)
    "on_subscription_canceled still fired exactly once after webhook + sync" 1
    !canceled_hook_count;
  Alcotest.(check bool)
    "already canceled rejects further cancel" true
    (Stripe.Subscriptions.cancel service ~owner:owner_a
       ~subscription_id:canceled.stripe_subscription_id ()
    = Error Stripe.Subscriptions.Already_canceled);

  (* Stale active upsert MUST NOT regress terminal canceled row *)
  let regressed =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Ok
             (Store.upsert_subscription tx
                ~id:"0194e7c2-5b1a-7c3e-9d40-000000009999"
                ~customer_id:canceled.customer_id
                ~subscription_name:canceled.subscription_name
                ~stripe_subscription_id:canceled.stripe_subscription_id
                ~stripe_status:Subscription.Active ~primary_price_id:p_team
                ~quantity:9 ~currency:Money.Currency.usd
                ~cancel_at_period_end:false ~items:[]
                ~now:(add_seconds now_resumed 60)
                ())))
  in
  Alcotest.(check bool)
    "monotonic SQL guard preserved Canceled" true
    (regressed.stripe_status = Subscription.Canceled)

let test_concurrent_swap_race_serialization _dialect pool =
  let _mock, clock = make_clock_pair () in
  seed_users pool;
  let fake, service = setup_inline_service ~clock pool in
  let p_base = Ids.Price_id.of_string_exn "price_base_monthly" in
  let p_a = Ids.Price_id.of_string_exn "price_tier_a" in
  let p_b = Ids.Price_id.of_string_exn "price_tier_b" in
  let started =
    Result.get_ok
      (Stripe.Checkout.start_subscription service ~owner:owner_a
         ~customer_email:"alice@example.test"
         ~items:[ Stripe.Checkout.Price { price = p_base; quantity = Some 1 } ]
         ~success_url:
           "https://app.example.test/settings/billing?checkout=success"
         ~cancel_url:"https://app.example.test/settings/billing?checkout=cancel"
         ())
  in
  ignore
    (Fake_stripe.deliver_checkout_completed fake ~service
       ~session_id:started.stripe_id ());
  let sub = List.hd (Store.list_subscriptions_for_owner pool owner_a) in
  let res_a = ref None and res_b = ref None in
  Eio.Fiber.both
    (fun () ->
      res_a :=
        Some
          (Stripe.Subscriptions.swap service ~owner:owner_a
             ~subscription_id:sub.stripe_subscription_id ~price:p_a ~quantity:2
             ()))
    (fun () ->
      res_b :=
        Some
          (Stripe.Subscriptions.swap service ~owner:owner_a
             ~subscription_id:sub.stripe_subscription_id ~price:p_b ~quantity:3
             ()));
  Alcotest.(check bool) "fiber A ok" true (Result.is_ok (Option.get !res_a));
  Alcotest.(check bool) "fiber B ok" true (Result.is_ok (Option.get !res_b));
  let final_sub =
    Option.get
      (Store.find_subscription_by_stripe_id pool sub.stripe_subscription_id)
  in
  Alcotest.(check int)
    "exactly 1 item after concurrent swaps" 1
    (List.length final_sub.items);
  Alcotest.(check bool)
    "final price is either tier A or tier B" true
    (Subscription.has_price p_a final_sub
    || Subscription.has_price p_b final_sub)

let test_billing_portal_redirects_and_security _dialect pool =
  let _mock, clock = make_clock_pair () in
  seed_users pool;
  let fake, service = setup_inline_service ~clock pool in
  let p_team = Ids.Price_id.of_string_exn "price_team_monthly" in

  (* Customer missing -> Customer_not_found *)
  Alcotest.(check bool)
    "missing customer rejected" true
    (Stripe.Portal.create_session service ~owner:owner_a
       ~return_url:"https://app.example.test/settings/billing" ()
    = Error Stripe.Portal.Customer_not_found);

  (* Empty allowed_return_origins allowlist fails closed *)
  (match
     Stripe.Portal.create_session service ~owner:owner_a
       ~return_url:"https://app.example.test/settings/billing"
       ~allowed_return_origins:[] ()
   with
  | Error (Stripe.Portal.Invalid_input _) -> ()
  | _ -> Alcotest.fail "expected empty allowed_return_origins to fail closed");

  (* Seed alice and bob with subscriptions *)
  let cs_a =
    Result.get_ok
      (Stripe.Checkout.start_subscription service ~owner:owner_a
         ~customer_email:"alice@example.test"
         ~items:[ Stripe.Checkout.Price { price = p_team; quantity = Some 1 } ]
         ~success_url:
           "https://app.example.test/settings/billing?checkout=success"
         ~cancel_url:"https://app.example.test/settings/billing?checkout=cancel"
         ())
  in
  ignore
    (Fake_stripe.deliver_checkout_completed fake ~service
       ~session_id:cs_a.stripe_id ());
  let cs_b =
    Result.get_ok
      (Stripe.Checkout.start_subscription service ~owner:owner_b
         ~customer_email:"bob@example.test"
         ~items:[ Stripe.Checkout.Price { price = p_team; quantity = Some 1 } ]
         ~success_url:
           "https://app.example.test/settings/billing?checkout=success"
         ~cancel_url:"https://app.example.test/settings/billing?checkout=cancel"
         ())
  in
  ignore
    (Fake_stripe.deliver_checkout_completed fake ~service
       ~session_id:cs_b.stripe_id ());
  let sub_a = List.hd (Store.list_subscriptions_for_owner pool owner_a) in
  let sub_b = List.hd (Store.list_subscriptions_for_owner pool owner_b) in

  (* Open-redirect rejection on sanitize_return_url / Portal.redirect *)
  List.iter
    (fun evil_path ->
      match
        Stripe.Portal.redirect service ~owner:owner_a
          ~app_url:"https://app.example.test" ~return_path:evil_path ()
      with
      | Error (Stripe.Portal.Invalid_input _) -> ()
      | _ -> Alcotest.failf "expected open redirect rejected for %S" evil_path)
    [
      "https://evil.test/phish";
      "//evil.test/phish";
      "/\\evil.test/phish";
      "javascript:alert(1)";
      "/settings\r\nSet-Cookie: bad=1";
    ];

  (* Origin allowlist enforcement *)
  Alcotest.(check bool)
    "disallowed return origin rejected" true
    (match
       Stripe.Portal.create_session service ~owner:owner_a
         ~return_url:"https://evil.test/settings/billing"
         ~allowed_return_origins:[ "https://app.example.test" ]
         ()
     with
    | Error (Stripe.Portal.Invalid_input _) -> true
    | _ -> false);

  (* Cross-tenant deep-link IDOR guard *)
  Alcotest.(check bool)
    "cross-tenant subscription_cancel flow rejected" true
    (Stripe.Portal.create_session service ~owner:owner_a
       ~return_url:"https://app.example.test/settings/billing"
       ~flow:(Stripe.Portal.Subscription_cancel sub_b.stripe_subscription_id) ()
    = Error Stripe.Portal.Owner_mismatch);

  (* Production https:// enforcement on return_url *)
  let live_sk =
    Result.get_ok (Camavel.Secret.of_nonempty_token "sk_live_prod_portal_key")
  in
  let whsec =
    Result.get_ok (Camavel.Secret.of_nonempty_token "whsec_prod_portal_secret")
  in
  let prod_cfg =
    Result.get_ok
      (Stripe.Config.make ~secret_key:live_sk ~webhook_secret:whsec
         ~environment:Stripe.Config.Production ())
  in
  let prod_svc =
    Stripe.create ~pool ~clock ~client:(Fake_stripe.client fake)
      ~config:prod_cfg ()
  in
  Alcotest.(check bool)
    "production rejects http:// return_url" true
    (match
       Stripe.Portal.create_session prod_svc ~owner:owner_a
         ~return_url:"http://app.example.test/settings/billing" ()
     with
    | Error (Stripe.Portal.Invalid_input _) -> true
    | _ -> false);

  (* Valid portal creation with configuration + deep-link flow + Idempotency-Key *)
  let cfg_id = Ids.Portal_configuration_id.of_string_exn "bpc_custom_1" in
  let sess =
    Result.get_ok
      (Stripe.Portal.create_session service ~owner:owner_a
         ~return_url:"https://app.example.test/settings/billing"
         ~allowed_return_origins:[ "https://app.example.test" ]
         ~configuration:cfg_id
         ~flow:(Stripe.Portal.Subscription_update sub_a.stripe_subscription_id)
         ())
  in
  Alcotest.(check bool)
    "portal url hosted on stripe" true
    (String.starts_with ~prefix:"https://billing.stripe.com/p/session/bps_"
       sess.url);
  Alcotest.(check (option string))
    "configuration echoed" (Some "bpc_custom_1")
    (Option.map Ids.Portal_configuration_id.to_string sess.configuration_id);

  (* Redirect negotiation: standard 303, Inertia 409 + X-Inertia-Location, HTMX 200 + HX-Redirect *)
  let r_std =
    Result.get_ok
      (Stripe.Portal.redirect service ~owner:owner_a
         ~app_url:"https://app.example.test" ~return_path:"/settings/billing" ())
  in
  Alcotest.(check int)
    "standard portal redirect 303" 303
    (Camavel_http.Response.status r_std);
  Alcotest.(check bool)
    "Location header set" true
    (Option.is_some (Camavel_http.Response.header r_std "Location"));
  Alcotest.(check (option string))
    "Cache-Control no-store" (Some "no-store, private")
    (Camavel_http.Response.header r_std "Cache-Control");

  let inertia_req =
    Camavel_http.Request.make_test
      ~headers:[ ("X-Inertia", "true") ]
      Camavel_http.Method.POST "/settings/billing/portal"
  in
  let r_inertia =
    Result.get_ok
      (Stripe.Portal.redirect service ~owner:owner_a
         ~app_url:"https://app.example.test" ~return_path:"/settings/billing"
         ~req:inertia_req ())
  in
  Alcotest.(check int)
    "Inertia external redirect 409" 409
    (Camavel_http.Response.status r_inertia);
  Alcotest.(check bool)
    "X-Inertia-Location set" true
    (Option.is_some
       (Camavel_http.Response.header r_inertia "X-Inertia-Location"));

  let htmx_req =
    Camavel_http.Request.make_test
      ~headers:[ ("HX-Request", "true") ]
      Camavel_http.Method.POST "/settings/billing/portal"
  in
  let r_htmx =
    Result.get_ok
      (Stripe.Portal.redirect service ~owner:owner_a
         ~app_url:"https://app.example.test" ~return_path:"/settings/billing"
         ~req:htmx_req ())
  in
  Alcotest.(check int)
    "HTMX redirect 200" 200
    (Camavel_http.Response.status r_htmx);
  Alcotest.(check bool)
    "HX-Redirect set" true
    (Option.is_some (Camavel_http.Response.header r_htmx "HX-Redirect"));

  (* GDPR unlink immediately blocks portal creation *)
  Alcotest.(check bool)
    "unlink alice" true
    (Stripe.Privacy.unlink_billable service ~owner:owner_a);
  Alcotest.(check bool)
    "unlinked customer rejected from portal" true
    (Stripe.Portal.create_session service ~owner:owner_a
       ~return_url:"https://app.example.test/settings/billing" ()
    = Error Stripe.Portal.Customer_not_found)

let test_zero_n_plus_one_query_budget _dialect pool =
  let _mock, clock = make_clock_pair () in
  seed_users pool;
  let now = Option.get (Ptime.of_float_s (Eio.Time.now clock)) in
  let cust =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           Store.upsert_customer tx ~id:"0194e7c2-5b1a-7c3e-9d40-100000000001"
             ~owner:owner_a
             ~stripe_customer_id:(Ids.Customer_id.of_string_exn "cus_nplus1_1")
             ~livemode:false ~now ()))
  in
  (* Seed 5 subscriptions with 2 items each = 10 items *)
  for i = 1 to 5 do
    let sub_uuid = Printf.sprintf "0194e7c2-5b1a-7c3e-9d40-10000000010%d" i in
    let item1_uuid = Printf.sprintf "0194e7c2-5b1a-7c3e-9d40-10000000020%d" i in
    let item2_uuid = Printf.sprintf "0194e7c2-5b1a-7c3e-9d40-10000000030%d" i in
    let p1 =
      Ids.Price_id.of_string_exn (Printf.sprintf "price_slot_%d_base" i)
    in
    let p2 =
      Ids.Price_id.of_string_exn (Printf.sprintf "price_slot_%d_addon" i)
    in
    ignore
      (Result.get_ok
         (Camavel_db.Tx.transaction pool (fun tx ->
              Ok
                (Store.upsert_subscription tx ~id:sub_uuid ~customer_id:cust.id
                   ~subscription_name:(Printf.sprintf "slot_%d" i)
                   ~stripe_subscription_id:
                     (Ids.Subscription_id.of_string_exn
                        (Printf.sprintf "sub_nplus1_%d" i))
                   ~stripe_status:Subscription.Active
                   ~currency:Money.Currency.usd ~current_period_start:now
                   ~current_period_end:(add_seconds now 2_592_000)
                   ~cancel_at_period_end:false
                   ~items:
                     [
                       {
                         Store.id = item1_uuid;
                         stripe_item_id =
                           Ids.Subscription_item_id.of_string_exn
                             (Printf.sprintf "si_nplus1_%d_a" i);
                         stripe_product_id =
                           Ids.Product_id.of_string_exn "prod_nplus1";
                         stripe_price_id = p1;
                         billing_scheme = Subscription.Licensed;
                         meter_event_name = None;
                         quantity = Some i;
                       };
                       {
                         Store.id = item2_uuid;
                         stripe_item_id =
                           Ids.Subscription_item_id.of_string_exn
                             (Printf.sprintf "si_nplus1_%d_b" i);
                         stripe_product_id =
                           Ids.Product_id.of_string_exn "prod_nplus1";
                         stripe_price_id = p2;
                         billing_scheme = Subscription.Licensed;
                         meter_event_name = None;
                         quantity = Some 1;
                       };
                     ]
                   ~now ()))))
  done;
  (* Listing 5 subscriptions + 10 items MUST take at most 2 SQL queries (zero N+1) *)
  let subs =
    Query_counter.with_max_queries ~label:"list_subscriptions_for_customer"
      ~max:2 (fun () ->
        Store.list_subscriptions_for_customer pool ~customer_id:cust.id)
  in
  Alcotest.(check int) "loaded 5 subscriptions" 5 (List.length subs);
  let total_items =
    List.fold_left
      (fun acc (s : Subscription.t) -> acc + List.length s.items)
      0 subs
  in
  Alcotest.(check int) "loaded all 10 items" 10 total_items;
  (* Entitlement check across 5 multi-item subscriptions MUST take at most 3 SQL queries *)
  let entitled =
    Query_counter.with_max_queries ~label:"entitlement_check_multi_sub" ~max:3
      (fun () ->
        Entitlement.check pool ~now ~owner:owner_a
          (Entitlement.has_price ~name:"slot_5"
             (Ids.Price_id.of_string_exn "price_slot_5_addon")))
  in
  Alcotest.(check bool) "slot_5 addon entitled" true entitled

let () =
  Mirage_crypto_rng_unix.use_default ();
  Store.ensure_registered ();
  Alcotest.run "camavel_facture_subscriptions_and_portal"
    [
      ( "multi_item_and_quantities",
        Db_harness.dual_dialect_cases ~migrations_dir
          "multi-item checkout, add/remove items, seat quantities, owner guard"
          test_multi_item_and_quantities );
      ( "swaps_proration_and_rollback",
        Db_harness.dual_dialect_cases ~migrations_dir
          "proration swaps, Pending_if_incomplete & Error_if_incomplete \
           rollback"
          test_swaps_proration_and_failed_upgrade_rollback );
      ( "trials_grace_resume_and_cancel",
        Db_harness.dual_dialect_cases ~migrations_dir
          "generic/plan trials, grace cutoff second, resume, cancel_now, \
           monotonic SQL guard"
          test_trials_grace_boundary_resume_and_cancel_now );
      ( "concurrent_swap_race",
        Db_harness.dual_dialect_cases ~migrations_dir
          "concurrent swap race serialization with customer row locking"
          test_concurrent_swap_race_serialization );
      ( "billing_portal",
        Db_harness.dual_dialect_cases ~migrations_dir
          "Billing Portal redirects, open-redirect hygiene, Production https, \
           and IDOR guard"
          test_billing_portal_redirects_and_security );
      ( "zero_n_plus_one",
        Db_harness.dual_dialect_cases ~migrations_dir
          "zero-N+1 Query_counter budget across multi-item subscriptions"
          test_zero_n_plus_one_query_budget );
    ]
