(* MIT License. Dual-dialect Phase 4 tests for Camavel Facture:
   Config_check preflight verification, Stripe.Adopt existing-customer and
   in-flight Checkout adoption, and incremental webhook adoption hooks.
   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel
   Holdings Inc. *)

open Camavel_facture
module Fake_stripe = Camavel_facture_testing.Fake_stripe
module Db_harness = Camavel_test.Db_harness

let () = Mirage_crypto_rng_unix.use_default ()

let migrations_dir =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      "camavel-facture-phase4-migrations"
  in
  if not (Sys.file_exists dir) then Unix.mkdir dir 0o700;
  let write name contents =
    let path = Filename.concat dir name in
    let oc = open_out_bin path in
    output_string oc contents;
    close_out oc
  in
  write "0000_create_base.sql"
    "CREATE TABLE users (\n\
    \  id UUID PRIMARY KEY,\n\
    \  email TEXT NOT NULL UNIQUE\n\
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
  write "0000_create_base.sqlite.sql"
    "CREATE TABLE users (\n\
    \  id TEXT PRIMARY KEY,\n\
    \  email TEXT NOT NULL UNIQUE\n\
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

let insert_user pool ~id ~email =
  let uid_s = Camavel_shared.Ids.User_id.to_string id in
  let req =
    if Camavel_db.Pool.dialect pool = Camavel_db.Dialect.Postgres then
      Caqti_request.Infix.(
        (Caqti_type.(t2 string string) ->. Caqti_type.unit)
        @@ "INSERT INTO users (id, email) VALUES (?::text::uuid, ?)")
    else
      Caqti_request.Infix.(
        (Caqti_type.(t2 string string) ->. Caqti_type.unit)
        @@ "INSERT INTO users (id, email) VALUES (?, ?)")
  in
  Camavel_db.Query.On_pool.exec ~name:"test_phase4.insert_user" pool req
    (uid_s, email)

let make_clock ?(now_s = 1_798_000_000.0) () =
  let clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time clock now_s;
  (clock :> float Eio.Time.clock_ty Eio.Resource.t)

let mk_user_id ~clock () =
  Result.get_ok
    (Camavel_shared.Ids.User_id.of_string
       (Camavel.Uuid_v7.generate_string ~clock ()))

let contains ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec loop i =
    if nlen = 0 then true
    else if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  loop 0

let assert_no_secrets ~secrets text =
  List.iter
    (fun sec ->
      Alcotest.(check bool)
        "must not leak secret material" false
        (contains ~haystack:text ~needle:sec))
    secrets

let find_check (r : Config_check.report) id =
  match
    List.find_opt (fun (c : Config_check.check_item) -> c.id = id) r.checks
  with
  | Some c -> c
  | None -> Alcotest.fail ("Missing check item: " ^ id)

let test_config_check_preflight_and_redaction () =
  let live_sk = "sk_live_phase4_secret_never_leak_90210" in
  let test_sk = "sk_test_phase4_secret_never_leak_10203" in
  let whsec = "whsec_phase4_secret_never_leak_40506" in
  let bad_sk = "pk_live_not_a_secret_key_70809" in
  let all_secrets = [ live_sk; test_sk; whsec; bad_sk ] in

  (* 1. Optional inactive mode passes when no Stripe vars are present *)
  let empty_src =
    Camavel.Config.Source.of_assoc [ ("APP_ENV", "production") ]
  in
  let r_opt = Config_check.evaluate ~source:empty_src () in
  Alcotest.(check bool) "inactive optional billing passes" true r_opt.ok;
  Alcotest.(check bool) "configured=false" false r_opt.configured;
  Alcotest.(check string)
    "not configured code" "stripe_billing_not_configured"
    (find_check r_opt "stripe_billing_configured").code;

  (* 2. Required mode fails when secrets missing *)
  let r_req =
    Config_check.evaluate ~require_configured:true ~source:empty_src ()
  in
  Alcotest.(check bool) "required mode fails when empty" false r_req.ok;
  Alcotest.(check string)
    "missing sk code" "missing_stripe_secret_key"
    (find_check r_req "stripe_secret_key_mode").code;
  Alcotest.(check string)
    "missing whsec code" "missing_stripe_webhook_secret"
    (find_check r_req "stripe_webhook_sig_guard").code;

  (* 3. Valid production config passes and redacts secrets *)
  let prod_src =
    Camavel.Config.Source.of_assoc
      [
        ("APP_ENV", "production");
        ("STRIPE_SECRET_KEY", live_sk);
        ("STRIPE_WEBHOOK_SECRET", whsec);
      ]
  in
  let r_prod = Config_check.evaluate ~source:prod_src () in
  Alcotest.(check bool) "valid prod passes" true r_prod.ok;
  Alcotest.(check bool) "configured=true" true r_prod.configured;
  Alcotest.(check (option bool))
    "livemode=Some true" (Some true) r_prod.livemode;
  let rendered_json =
    Yojson.Safe.to_string (Config_check.report_to_yojson r_prod)
  in
  let rendered_pp = Format.asprintf "%a" Config_check.pp_report r_prod in
  assert_no_secrets ~secrets:all_secrets rendered_json;
  assert_no_secrets ~secrets:all_secrets rendered_pp;
  Alcotest.(check bool)
    "redacted marker present" true
    (contains ~haystack:rendered_json ~needle:"<REDACTED>");
  (match Config_check.config_of_source ~source:prod_src () with
  | Ok cfg ->
      Alcotest.(check bool) "decoded livemode" true (Stripe.Config.livemode cfg)
  | Error msg -> Alcotest.fail ("Expected valid config_of_source: " ^ msg));

  (* 4. Production guardrails reject test keys, disabled sigs, inline mode, http base *)
  let bad_prod_src =
    Camavel.Config.Source.of_assoc
      [
        ("APP_ENV", "production");
        ("STRIPE_SECRET_KEY", test_sk);
        ("STRIPE_WEBHOOK_SECRET", whsec);
        ("STRIPE_DISABLE_WEBHOOK_SIGNATURE_VERIFICATION", "true");
        ("FACTURE_EXECUTION_MODE", "inline");
        ("STRIPE_API_BASE", "http://127.0.0.1:4242");
      ]
  in
  let r_bad_prod = Config_check.evaluate ~source:bad_prod_src () in
  Alcotest.(check bool) "bad prod fails" false r_bad_prod.ok;
  Alcotest.(check string)
    "test key rejected" "stripe_test_key_in_production"
    (find_check r_bad_prod "stripe_secret_key_mode").code;
  Alcotest.(check string)
    "sig bypass rejected" "webhook_verification_disabled_in_production"
    (find_check r_bad_prod "stripe_webhook_sig_guard").code;
  Alcotest.(check string)
    "inline rejected" "inline_execution_forbidden_in_production"
    (find_check r_bad_prod "stripe_execution_mode").code;
  Alcotest.(check string)
    "http base rejected" "invalid_stripe_api_base"
    (find_check r_bad_prod "stripe_api_transport").code;
  assert_no_secrets ~secrets:all_secrets
    (Yojson.Safe.to_string (Config_check.report_to_yojson r_bad_prod));

  (* 5. Explicit test-key staging override emits Warn with ok=true *)
  let override_src =
    Camavel.Config.Source.of_assoc
      [
        ("APP_ENV", "production");
        ("STRIPE_SECRET_KEY", test_sk);
        ("STRIPE_WEBHOOK_SECRET", whsec);
        ("CAMAVEL_ALLOW_STRIPE_TEST_KEYS_IN_PRODUCTION", "true");
        ("STRIPE_API_VERSION", "2026-10-01.custom");
      ]
  in
  let r_override = Config_check.evaluate ~source:override_src () in
  Alcotest.(check bool) "override warns but passes" true r_override.ok;
  Alcotest.(check bool)
    "test key status is Warn" true
    ((find_check r_override "stripe_secret_key_mode").status = Config_check.Warn);
  Alcotest.(check bool)
    "api version override is Warn" true
    ((find_check r_override "stripe_api_transport").status = Config_check.Warn);

  (* 6. Invalid key prefix never leaks key bytes *)
  let bad_prefix_src =
    Camavel.Config.Source.of_assoc
      [
        ("APP_ENV", "development");
        ("STRIPE_SECRET_KEY", bad_sk);
        ("STRIPE_WEBHOOK_SECRET", whsec);
      ]
  in
  let r_prefix = Config_check.evaluate ~source:bad_prefix_src () in
  Alcotest.(check bool) "bad prefix fails" false r_prefix.ok;
  assert_no_secrets ~secrets:all_secrets
    (Yojson.Safe.to_string (Config_check.report_to_yojson r_prefix));
  (match Config_check.config_of_source ~source:bad_prefix_src () with
  | Ok _ -> Alcotest.fail "Expected bad prefix to fail config_of_source"
  | Error msg -> assert_no_secrets ~secrets:all_secrets msg);

  (* 7. Composing with Camavel.Config_check.report *)
  let base_report : Camavel.Config_check.report =
    {
      target_env = Camavel.Config.App_env.Production;
      ok = true;
      fingerprint = Some "fp_demo";
      checks = [];
      boot_issues = [];
    }
  in
  let merged_ok = Config_check.append_to_report base_report r_prod in
  Alcotest.(check bool) "merged ok=true" true merged_ok.ok;
  Alcotest.(check int)
    "merged check count"
    (List.length r_prod.checks)
    (List.length merged_ok.checks);
  let merged_fail = Config_check.append_to_report base_report r_bad_prod in
  Alcotest.(check bool)
    "merged ok=false when facture fails" false merged_fail.ok

let test_adopt_customer_and_reconcile _dialect pool =
  let clock = make_clock () in
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ~execution_mode:Stripe.Config.Inline_in_request ()
  in
  let u1 = mk_user_id ~clock () in
  let u2 = mk_user_id ~clock () in
  insert_user pool ~id:u1 ~email:"adopt1@example.test";
  insert_user pool ~id:u2 ~email:"adopt2@example.test";
  let owner1 = Billable.user u1 in
  let owner2 = Billable.user u2 in
  let cus1 = Ids.Customer_id.of_string_exn "cus_legacy_verified_1" in
  let cus2 = Ids.Customer_id.of_string_exn "cus_legacy_offline_2" in
  let cus_deleted = Ids.Customer_id.of_string_exn "cus_legacy_deleted_3" in
  let cus_live = Ids.Customer_id.of_string_exn "cus_legacy_livemode_4" in
  let sub1 = Ids.Subscription_id.of_string_exn "sub_legacy_existing_1" in
  let inv1 = Ids.Invoice_id.of_string_exn "in_legacy_existing_1" in
  let price_pro = Ids.Price_id.of_string_exn "price_legacy_pro_monthly" in
  let now_s = Int64.of_float (Eio.Time.now clock) in
  let period_end_s = Int64.add now_s (Int64.of_int (30 * 86_400)) in

  Fake_stripe.set_customer_json fake ~id:cus1
    (`Assoc
       [
         ("id", `String (Ids.Customer_id.to_string cus1));
         ("object", `String "customer");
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
                           ("exp_month", `Int 11);
                           ("exp_year", `Int 2029);
                         ] );
                   ] );
             ] );
       ]);
  Fake_stripe.set_subscription_json fake ~id:sub1
    (Fake_stripe.subscription_json ~id:sub1 ~customer_id:cus1 ~livemode:false
       ~status:"active" ~price_id:price_pro ~quantity:4
       ~current_period_start_s:now_s ~current_period_end_s:period_end_s
       ~latest_invoice_id:inv1 ());
  Fake_stripe.set_invoice_json fake ~id:inv1
    (Fake_stripe.invoice_json ~id:inv1 ~customer_id:cus1 ~subscription_id:sub1
       ~livemode:false ~number:"INV-LEGACY-001" ~status:"paid"
       ~subtotal_minor:11600L ~tax_minor:1160L ~paid_at_s:now_s ~created_s:now_s
       ());
  Fake_stripe.set_customer_json fake ~id:cus_deleted
    (`Assoc
       [
         ("id", `String (Ids.Customer_id.to_string cus_deleted));
         ("deleted", `Bool true);
       ]);
  Fake_stripe.set_customer_json fake ~id:cus_live
    (`Assoc
       [
         ("id", `String (Ids.Customer_id.to_string cus_live));
         ("object", `String "customer");
         ("livemode", `Bool true);
       ]);

  (* 1. Deleted and livemode-mismatched Stripe customers are rejected *)
  (match
     Stripe.Adopt.adopt_customer service ~owner:owner1
       ~stripe_customer_id:cus_deleted ()
   with
  | Error Stripe.Adopt.Customer_deleted_in_stripe -> ()
  | _ -> Alcotest.fail "Expected Customer_deleted_in_stripe");
  (match
     Stripe.Adopt.adopt_customer service ~owner:owner1
       ~stripe_customer_id:cus_live ()
   with
  | Error Stripe.Adopt.Livemode_mismatch -> ()
  | _ -> Alcotest.fail "Expected Livemode_mismatch");

  (* 2. adopt_customer_and_reconcile adopts + pulls subs/items/invoices in one call *)
  let adoption, report =
    Result.get_ok
      (Stripe.Adopt.adopt_customer_and_reconcile service ~owner:owner1
         ~stripe_customer_id:cus1 ())
  in
  (match adoption with
  | Stripe.Adopt.Adopted cust ->
      Alcotest.(check (option string))
        "pm_brand synced" (Some "visa") cust.pm_brand;
      Alcotest.(check (option string))
        "pm_last4 synced" (Some "4242") cust.pm_last4;
      Alcotest.(check bool)
        "tax_exempt synced" true
        (cust.tax_exempt = Store.Reverse)
  | Stripe.Adopt.Already_linked _ ->
      Alcotest.fail "Expected fresh Adopted customer");
  Alcotest.(check int) "1 sub synced" 1 report.subscriptions_updated;
  Alcotest.(check int) "1 invoice synced" 1 report.invoices_synced;
  Alcotest.(check bool)
    "entitlement immediately unlocked" true
    (Entitlement.check pool ~now:(Fake_stripe.now fake) ~owner:owner1
       (Entitlement.has_price ~allow_grace:true price_pro));

  (* 3. Re-adopting same pair is idempotent and cross-owner conflicts fail *)
  (match
     Stripe.Adopt.adopt_customer service ~owner:owner1 ~stripe_customer_id:cus1
       ()
   with
  | Ok (Stripe.Adopt.Already_linked _) -> ()
  | _ -> Alcotest.fail "Expected Already_linked on repeat adoption");
  (match
     Stripe.Adopt.adopt_customer service ~owner:owner2 ~stripe_customer_id:cus1
       ()
   with
  | Error Stripe.Adopt.Stripe_customer_already_linked -> ()
  | _ -> Alcotest.fail "Expected Stripe_customer_already_linked");
  (match
     Stripe.Adopt.adopt_customer service ~owner:owner1 ~stripe_customer_id:cus2
       ~verify_with_stripe:false ()
   with
  | Error (Stripe.Adopt.Owner_already_linked existing_id) ->
      Alcotest.(check string)
        "reports existing cus id"
        (Ids.Customer_id.to_string cus1)
        (Ids.Customer_id.to_string existing_id)
  | _ -> Alcotest.fail "Expected Owner_already_linked");

  (* 4. Offline batch adoption makes zero Stripe HTTP requests *)
  Fake_stripe.clear_recorded fake;
  (match
     Stripe.Adopt.adopt_customer service ~owner:owner2 ~stripe_customer_id:cus2
       ~verify_with_stripe:false ()
   with
  | Ok (Stripe.Adopt.Adopted _) -> ()
  | _ -> Alcotest.fail "Expected offline adoption to succeed");
  Alcotest.(check int)
    "zero Stripe requests on verify_with_stripe=false" 0
    (List.length (Fake_stripe.recorded_requests fake));

  (* 5. Cannot re-adopt an anonymized customer tombstone *)
  Alcotest.(check bool)
    "unlink owner2" true
    (Stripe.Privacy.unlink_billable service ~owner:owner2);
  match
    Stripe.Adopt.adopt_customer service ~owner:owner2 ~stripe_customer_id:cus2
      ~verify_with_stripe:false ()
  with
  | Error Stripe.Adopt.Customer_anonymized -> ()
  | _ -> Alcotest.fail "Expected Customer_anonymized on anonymized cus_id"

let test_adopt_checkout_and_incremental_hooks _dialect pool =
  let clock = make_clock () in
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let reserved_hits = ref [] in
  let unreserved_hits = ref [] in
  let unhandled_hits = ref [] in
  let fail_first_unhandled = ref true in
  let hooks =
    {
      Stripe.Hooks.empty with
      on_checkout_payment_succeeded =
        Some
          (fun _tx payload ->
            reserved_hits :=
              ( Ids.Checkout_session_id.to_string payload.stripe_session_id,
                payload.client_reference_id,
                payload.amount_total_minor )
              :: !reserved_hits;
            Ok ());
      on_unreserved_checkout_completed =
        Some
          (fun _tx payload ->
            unreserved_hits :=
              ( Ids.Checkout_session_id.to_string payload.stripe_session_id,
                payload.client_reference_id,
                payload.amount_total_minor,
                payload.metadata )
              :: !unreserved_hits;
            Ok ());
      on_unhandled_webhook_event =
        Some
          (fun _tx evt ->
            if String.equal evt.event_type "charge.refunded" then (
              if !fail_first_unhandled then (
                fail_first_unhandled := false;
                Error "transient_refund_error")
              else
                let cur_evt =
                  Option.map Ids.Event_id.to_string
                    (Stripe.Reconcile.current_event_id ())
                in
                unhandled_hits :=
                  (evt.event_type, evt.stripe_object_id, cur_evt)
                  :: !unhandled_hits;
                Ok `Handled)
            else Ok `Ignored);
    }
  in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ~execution_mode:Stripe.Config.Inline_in_request ~hooks ()
  in
  let u1 = mk_user_id ~clock () in
  let u2 = mk_user_id ~clock () in
  insert_user pool ~id:u1 ~email:"checkout1@example.test";
  insert_user pool ~id:u2 ~email:"checkout2@example.test";
  let owner1 = Billable.user u1 in
  let owner2 = Billable.user u2 in
  let cus1 = Ids.Customer_id.of_string_exn "cus_adopt_cs_1" in
  let cus2 = Ids.Customer_id.of_string_exn "cus_adopt_cs_2" in
  ignore
    (Result.get_ok
       (Stripe.Adopt.adopt_customer service ~owner:owner1
          ~stripe_customer_id:cus1 ~verify_with_stripe:false ()));
  ignore
    (Result.get_ok
       (Stripe.Adopt.adopt_customer service ~owner:owner2
          ~stripe_customer_id:cus2 ~verify_with_stripe:false ()));

  (* 1. Adopt an in-flight legacy one-time Checkout Session *)
  let cs_adopted =
    Ids.Checkout_session_id.of_string_exn "cs_test_adopted_order_1"
  in
  let amount = Money.usd_cents 4900L in
  (match
     Stripe.Adopt.adopt_checkout_session service ~stripe_session_id:cs_adopted
       ~mode:Store.Payment ~owner:owner1 ~client_reference_id:"order_legacy_42"
       ~expected_amount:amount ()
   with
  | Ok (Stripe.Adopt.Adopted_checkout cs) ->
      Alcotest.(check bool)
        "adopted status is Open" true (cs.status = Store.Open)
  | _ -> Alcotest.fail "Expected Adopted_checkout");
  (* Repeat adoption is idempotent; different owner fails *)
  (match
     Stripe.Adopt.adopt_checkout_session service ~stripe_session_id:cs_adopted
       ~mode:Store.Payment ~owner:owner1 ~client_reference_id:"order_legacy_42"
       ~expected_amount:amount ()
   with
  | Ok (Stripe.Adopt.Already_tracked _) -> ()
  | _ -> Alcotest.fail "Expected Already_tracked");
  (match
     Stripe.Adopt.adopt_checkout_session service ~stripe_session_id:cs_adopted
       ~mode:Store.Payment ~owner:owner2 ()
   with
  | Error Stripe.Adopt.Checkout_already_linked_to_different_owner -> ()
  | _ -> Alcotest.fail "Expected Checkout_already_linked_to_different_owner");

  (* Amount mismatch on adopted checkout is refused *)
  let cs_bad_amt =
    Ids.Checkout_session_id.of_string_exn "cs_test_adopted_bad_amt"
  in
  ignore
    (Result.get_ok
       (Stripe.Adopt.adopt_checkout_session service
          ~stripe_session_id:cs_bad_amt ~mode:Store.Payment
          ~expected_amount:(Money.usd_cents 9900L) ()));
  Fake_stripe.set_checkout_json fake ~id:cs_bad_amt
    (`Assoc
       [
         ("id", `String (Ids.Checkout_session_id.to_string cs_bad_amt));
         ("object", `String "checkout.session");
         ("livemode", `Bool false);
         ("mode", `String "payment");
         ("status", `String "complete");
         ("payment_status", `String "paid");
         ("amount_total", `Int 100);
         ("currency", `String "usd");
       ]);
  let bad_evt = Ids.Event_id.of_string_exn "evt_adopted_bad_amt_1" in
  let resp_bad =
    Fake_stripe.deliver_event fake ~service ~event_id:bad_evt
      ~event_type:"checkout.session.completed"
      ~object_id:(Ids.Checkout_session_id.to_string cs_bad_amt)
      ()
  in
  Alcotest.(check int)
    "webhook accepted 200" 200
    (Camavel_http.Response.status resp_bad);
  let bad_row =
    Option.get (Store.find_webhook_event_by_stripe_id pool bad_evt)
  in
  Alcotest.(check (option string))
    "amount mismatch recorded" (Some "amount_mismatch") bad_row.failure_code;
  Alcotest.(check int)
    "no fulfillment on mismatch" 0
    (List.length !reserved_hits);

  (* Matching webhook completes adopted checkout and fires on_checkout_payment_succeeded once *)
  Fake_stripe.set_checkout_json fake ~id:cs_adopted
    (`Assoc
       [
         ("id", `String (Ids.Checkout_session_id.to_string cs_adopted));
         ("object", `String "checkout.session");
         ("livemode", `Bool false);
         ("mode", `String "payment");
         ("status", `String "complete");
         ("payment_status", `String "paid");
         ("amount_total", `Int 4900);
         ("currency", `String "usd");
         ("customer", `String (Ids.Customer_id.to_string cus1));
         ("client_reference_id", `String "order_legacy_42");
       ]);
  let resp_ok =
    Fake_stripe.deliver_event fake ~service
      ~event_id:(Ids.Event_id.of_string_exn "evt_adopted_ok_1")
      ~event_type:"checkout.session.completed"
      ~object_id:(Ids.Checkout_session_id.to_string cs_adopted)
      ~customer_id:cus1 ()
  in
  Alcotest.(check int)
    "adopted checkout 200" 200
    (Camavel_http.Response.status resp_ok);
  Alcotest.(check int) "reserved hook fired once" 1 (List.length !reserved_hits);
  (* Duplicate delivery must not re-fire *)
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_id:(Ids.Event_id.of_string_exn "evt_adopted_ok_2")
       ~event_type:"checkout.session.completed"
       ~object_id:(Ids.Checkout_session_id.to_string cs_adopted)
       ~customer_id:cus1 ());
  Alcotest.(check int)
    "reserved hook still fired once after replay" 1
    (List.length !reserved_hits);

  (* 2. Unreserved legacy checkout triggers on_unreserved_checkout_completed *)
  let cs_legacy =
    Ids.Checkout_session_id.of_string_exn "cs_test_unreserved_99"
  in
  Fake_stripe.set_checkout_json fake ~id:cs_legacy
    (`Assoc
       [
         ("id", `String (Ids.Checkout_session_id.to_string cs_legacy));
         ("object", `String "checkout.session");
         ("livemode", `Bool false);
         ("mode", `String "payment");
         ("status", `String "complete");
         ("payment_status", `String "paid");
         ("amount_total", `Int 2500);
         ("currency", `String "usd");
         ("client_reference_id", `String "legacy_order_99");
         ("metadata", `Assoc [ ("source", `String "payment_link") ]);
       ]);
  let resp_legacy =
    Fake_stripe.deliver_event fake ~service
      ~event_id:(Ids.Event_id.of_string_exn "evt_unreserved_1")
      ~event_type:"checkout.session.completed"
      ~object_id:(Ids.Checkout_session_id.to_string cs_legacy)
      ()
  in
  Alcotest.(check int)
    "unreserved checkout 200" 200
    (Camavel_http.Response.status resp_legacy);
  Alcotest.(check int)
    "unreserved hook fired once" 1
    (List.length !unreserved_hits);
  (match !unreserved_hits with
  | [ (sid, ref_id, amt, meta) ] ->
      Alcotest.(check string) "session id" "cs_test_unreserved_99" sid;
      Alcotest.(check (option string))
        "client_reference_id" (Some "legacy_order_99") ref_id;
      Alcotest.(check (option int64)) "amount" (Some 2500L) amt;
      Alcotest.(check (option string))
        "metadata" (Some "payment_link")
        (List.assoc_opt "source" meta)
  | _ -> Alcotest.fail "Unexpected unreserved hook payload");

  (* 3. Unhandled event hook handles charge.refunded with retry + ignores unknown *)
  let refund_evt = Ids.Event_id.of_string_exn "evt_charge_refunded_1" in
  let resp_fail =
    Fake_stripe.deliver_event fake ~service ~event_id:refund_evt
      ~event_type:"charge.refunded" ~object_id:"ch_legacy_123" ()
  in
  Alcotest.(check int)
    "transient hook error returns 500 in inline mode" 500
    (Camavel_http.Response.status resp_fail);
  Alcotest.(check int) "no unhandled hit yet" 0 (List.length !unhandled_hits);

  let resp_retry =
    Fake_stripe.deliver_event fake ~service ~event_id:refund_evt
      ~event_type:"charge.refunded" ~object_id:"ch_legacy_123" ()
  in
  Alcotest.(check int)
    "retry succeeds 200" 200
    (Camavel_http.Response.status resp_retry);
  Alcotest.(check int)
    "unhandled hook handled once" 1
    (List.length !unhandled_hits);
  let refund_row =
    Option.get (Store.find_webhook_event_by_stripe_id pool refund_evt)
  in
  Alcotest.(check bool)
    "refund event marked Processed" true
    (refund_row.status = Store.Processed);
  (match !unhandled_hits with
  | [ (et, oid, cur_evt) ] ->
      Alcotest.(check string) "event type" "charge.refunded" et;
      Alcotest.(check (option string)) "object id" (Some "ch_legacy_123") oid;
      Alcotest.(check (option string))
        "current_event_id bound" (Some "evt_charge_refunded_1") cur_evt
  | _ -> Alcotest.fail "Unexpected unhandled hook record");

  let ignored_evt = Ids.Event_id.of_string_exn "evt_other_ignored_1" in
  let resp_ign =
    Fake_stripe.deliver_event fake ~service ~event_id:ignored_evt
      ~event_type:"radar.early_fraud_warning.created" ~object_id:"issfr_1" ()
  in
  Alcotest.(check int)
    "ignored event 200" 200
    (Camavel_http.Response.status resp_ign);
  let ign_row =
    Option.get (Store.find_webhook_event_by_stripe_id pool ignored_evt)
  in
  Alcotest.(check bool)
    "unhandled Ignored recorded as Ignored" true
    (ign_row.status = Store.Ignored)

let () =
  Store.ensure_registered ();
  Alcotest.run "camavel_facture_phase4"
    [
      ( "config_check",
        [
          Alcotest.test_case
            "Config_check preflight matrix, composition, and secret redaction"
            `Quick test_config_check_preflight_and_redaction;
        ] );
      ( "adopt_and_hooks",
        Db_harness.dual_dialect_cases ~migrations_dir
          "adopt existing Stripe customer and reconcile"
          test_adopt_customer_and_reconcile
        @ Db_harness.dual_dialect_cases ~migrations_dir
            "adopt in-flight checkout and incremental webhook hooks"
            test_adopt_checkout_and_incremental_hooks );
    ]
