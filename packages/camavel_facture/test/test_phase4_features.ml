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

let test_config_check_hardening_regressions () =
  let valid_sk = "sk_live_valid_hardening_987654321" in
  let valid_wh = "whsec_valid_hardening_123456789" in

  (* 1. Internal whitespace and control chars in secrets fail both evaluate and config_of_source *)
  let bad_sk_space = "sk_live_has space_secret_value" in
  let bad_sk_crlf = "sk_live_crlf\r\nX-Injected: 1" in
  let bad_wh_tab = "whsec_has\ttab_secret_value" in
  let bad_secrets = [ bad_sk_space; bad_sk_crlf; bad_wh_tab ] in
  List.iter
    (fun bad_sk ->
      let src =
        Camavel.Config.Source.of_assoc
          [
            ("APP_ENV", "production");
            ("STRIPE_SECRET_KEY", bad_sk);
            ("STRIPE_WEBHOOK_SECRET", valid_wh);
          ]
      in
      let r = Config_check.evaluate ~source:src () in
      Alcotest.(check bool) "bad sk fails evaluate" false r.ok;
      Alcotest.(check string)
        "invalid_stripe_secret_key code" "invalid_stripe_secret_key"
        (find_check r "stripe_secret_key_mode").code;
      assert_no_secrets ~secrets:bad_secrets
        (Yojson.Safe.to_string (Config_check.report_to_yojson r));
      match Config_check.config_of_source ~source:src () with
      | Ok _ -> Alcotest.fail "Expected bad sk to fail config_of_source"
      | Error msg -> assert_no_secrets ~secrets:bad_secrets msg)
    [ bad_sk_space; bad_sk_crlf ];

  let wh_tab_src =
    Camavel.Config.Source.of_assoc
      [
        ("APP_ENV", "production");
        ("STRIPE_SECRET_KEY", valid_sk);
        ("STRIPE_WEBHOOK_SECRET", bad_wh_tab);
      ]
  in
  let r_wh_tab = Config_check.evaluate ~source:wh_tab_src () in
  Alcotest.(check bool) "tab in webhook secret fails evaluate" false r_wh_tab.ok;
  Alcotest.(check string)
    "invalid_stripe_webhook_secret code" "invalid_stripe_webhook_secret"
    (find_check r_wh_tab "stripe_webhook_sig_guard").code;
  assert_no_secrets ~secrets:bad_secrets
    (Yojson.Safe.to_string (Config_check.report_to_yojson r_wh_tab));
  (match Config_check.config_of_source ~source:wh_tab_src () with
  | Ok _ ->
      Alcotest.fail "Expected tab in webhook secret to fail config_of_source"
  | Error msg -> assert_no_secrets ~secrets:bad_secrets msg);

  (* 2. Prefix-only keys must never pass stripe_secret_key_mode or config_of_source *)
  List.iter
    (fun prefix_only ->
      let src =
        Camavel.Config.Source.of_assoc
          [
            ("APP_ENV", "development");
            ("STRIPE_SECRET_KEY", prefix_only);
            ("STRIPE_WEBHOOK_SECRET", valid_wh);
          ]
      in
      let r = Config_check.evaluate ~source:src () in
      Alcotest.(check bool) ("prefix-only fails: " ^ prefix_only) false r.ok;
      Alcotest.(check string)
        "invalid_stripe_secret_key_prefix" "invalid_stripe_secret_key_prefix"
        (find_check r "stripe_secret_key_mode").code;
      match Config_check.config_of_source ~source:src () with
      | Ok _ -> Alcotest.fail ("Expected prefix-only to fail: " ^ prefix_only)
      | Error _ -> ())
    [ "sk_live_"; "sk_test_"; "rk_live_"; "rk_test_" ];

  (* 3. Invalid STRIPE_API_BASE and STRIPE_API_VERSION never echo raw URLs or control chars *)
  let bad_base = "https://user:SuperSecretPass@api.stripe.com/v1" in
  let bad_ver = "2026-09-30.endive\r\nX-Injected: yes" in
  let bad_base_src =
    Camavel.Config.Source.of_assoc
      [
        ("APP_ENV", "production");
        ("STRIPE_SECRET_KEY", valid_sk);
        ("STRIPE_WEBHOOK_SECRET", valid_wh);
        ("STRIPE_API_BASE", bad_base);
      ]
  in
  let r_base = Config_check.evaluate ~source:bad_base_src () in
  Alcotest.(check bool) "userinfo api_base fails" false r_base.ok;
  Alcotest.(check string)
    "invalid_stripe_api_base" "invalid_stripe_api_base"
    (find_check r_base "stripe_api_transport").code;
  let base_json =
    Yojson.Safe.to_string (Config_check.report_to_yojson r_base)
  in
  assert_no_secrets ~secrets:[ "SuperSecretPass"; bad_base ] base_json;
  (match Config_check.config_of_source ~source:bad_base_src () with
  | Ok _ -> Alcotest.fail "Expected userinfo api_base to fail config_of_source"
  | Error msg -> assert_no_secrets ~secrets:[ "SuperSecretPass"; bad_base ] msg);

  let bad_ver_src =
    Camavel.Config.Source.of_assoc
      [
        ("APP_ENV", "production");
        ("STRIPE_SECRET_KEY", valid_sk);
        ("STRIPE_WEBHOOK_SECRET", valid_wh);
        ("STRIPE_API_VERSION", bad_ver);
      ]
  in
  let r_ver = Config_check.evaluate ~source:bad_ver_src () in
  Alcotest.(check bool) "control chars api_version fails" false r_ver.ok;
  Alcotest.(check string) "api_version sanitized" "<invalid>" r_ver.api_version;
  Alcotest.(check string)
    "invalid_stripe_api_version" "invalid_stripe_api_version"
    (find_check r_ver "stripe_api_transport").code;
  let ver_json = Yojson.Safe.to_string (Config_check.report_to_yojson r_ver) in
  let ver_pp = Format.asprintf "%a" Config_check.pp_report r_ver in
  assert_no_secrets ~secrets:[ "X-Injected"; "\r"; "\n" ] ver_json;
  assert_no_secrets ~secrets:[ "X-Injected"; "\r"; "\n" ] ver_pp;
  (match Config_check.config_of_source ~source:bad_ver_src () with
  | Ok _ -> Alcotest.fail "Expected bad api_version to fail config_of_source"
  | Error msg -> assert_no_secrets ~secrets:[ "X-Injected"; "\r"; "\n" ] msg);

  (* 4. Invalid APP_ENV fails closed instead of silently downgrading to Development *)
  let typo_env_src =
    Camavel.Config.Source.of_assoc
      [
        ("APP_ENV", "prodction");
        ("STRIPE_SECRET_KEY", "sk_test_would_pass_in_dev_123456");
        ("STRIPE_WEBHOOK_SECRET", valid_wh);
      ]
  in
  let r_typo = Config_check.evaluate ~source:typo_env_src () in
  Alcotest.(check bool) "invalid APP_ENV fails closed" false r_typo.ok;
  Alcotest.(check bool)
    "invalid APP_ENV evaluates under Production posture" true
    (r_typo.target_env = Stripe.Config.Production);
  Alcotest.(check string)
    "invalid_app_env code" "invalid_app_env"
    (find_check r_typo "stripe_app_env").code;
  Alcotest.(check string)
    "test key also rejected under fail-closed Production posture"
    "stripe_test_key_in_production"
    (find_check r_typo "stripe_secret_key_mode").code;
  (match Config_check.config_of_source ~source:typo_env_src () with
  | Ok _ -> Alcotest.fail "Expected invalid APP_ENV to fail config_of_source"
  | Error _ -> ());

  let inactive_typo_src =
    Camavel.Config.Source.of_assoc [ ("APP_ENV", "prodction") ]
  in
  let r_inactive_typo = Config_check.evaluate ~source:inactive_typo_src () in
  Alcotest.(check bool)
    "invalid APP_ENV fails closed even when billing inactive" false
    r_inactive_typo.ok;

  (* 5. config_of_source enforces same tolerance (1..3600) and body cap (1024..1048576) as evaluate *)
  let tol_zero_src =
    Camavel.Config.Source.of_assoc
      [
        ("APP_ENV", "production");
        ("STRIPE_SECRET_KEY", valid_sk);
        ("STRIPE_WEBHOOK_SECRET", valid_wh);
        ("STRIPE_WEBHOOK_TOLERANCE_S", "0");
      ]
  in
  Alcotest.(check bool)
    "tolerance=0 fails evaluate" false
    (Config_check.evaluate ~source:tol_zero_src ()).ok;
  (match Config_check.config_of_source ~source:tol_zero_src () with
  | Ok _ -> Alcotest.fail "Expected tolerance=0 to fail config_of_source"
  | Error _ -> ());

  let body_2mb_src =
    Camavel.Config.Source.of_assoc
      [
        ("APP_ENV", "production");
        ("STRIPE_SECRET_KEY", valid_sk);
        ("STRIPE_WEBHOOK_SECRET", valid_wh);
        ("STRIPE_WEBHOOK_MAX_BODY_BYTES", "2097152");
      ]
  in
  Alcotest.(check bool)
    "max_body_bytes=2MiB fails evaluate" false
    (Config_check.evaluate ~source:body_2mb_src ()).ok;
  match Config_check.config_of_source ~source:body_2mb_src () with
  | Ok _ ->
      Alcotest.fail "Expected max_body_bytes=2MiB to fail config_of_source"
  | Error _ -> ()

let test_adopt_races_and_symmetry _dialect pool =
  let clock = make_clock () in
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ~execution_mode:Stripe.Config.Inline_in_request ()
  in

  (* 1. Concurrent adopt_customer race for same stripe_customer_id across two owners:
        exactly one wins, the other gets Stripe_customer_already_linked, and the
        winning owner's row is never overwritten. *)
  for round = 1 to 6 do
    let u_a = mk_user_id ~clock () in
    let u_b = mk_user_id ~clock () in
    insert_user pool ~id:u_a
      ~email:(Printf.sprintf "race_a_%d@example.test" round);
    insert_user pool ~id:u_b
      ~email:(Printf.sprintf "race_b_%d@example.test" round);
    let owner_a = Billable.user u_a in
    let owner_b = Billable.user u_b in
    let shared_cus =
      Ids.Customer_id.of_string_exn (Printf.sprintf "cus_race_shared_%d" round)
    in
    let res_a, res_b =
      Eio.Fiber.pair
        (fun () ->
          Stripe.Adopt.adopt_customer service ~owner:owner_a
            ~stripe_customer_id:shared_cus ~verify_with_stripe:false ())
        (fun () ->
          Stripe.Adopt.adopt_customer service ~owner:owner_b
            ~stripe_customer_id:shared_cus ~verify_with_stripe:false ())
    in
    match (res_a, res_b) with
    | ( Ok (Stripe.Adopt.Adopted winner),
        Error Stripe.Adopt.Stripe_customer_already_linked ) ->
        let stored =
          Option.get (Store.find_customer_by_stripe_id pool shared_cus)
        in
        Alcotest.(check string) "winner row id preserved" winner.id stored.id;
        Alcotest.(check string)
          "winner owner_id preserved (owner_a)"
          (Billable.owner_id owner_a)
          stored.owner_id;
        Alcotest.(check bool)
          "loser has no customer row" true
          (Option.is_none (Store.find_customer_by_owner pool owner_b))
    | ( Error Stripe.Adopt.Stripe_customer_already_linked,
        Ok (Stripe.Adopt.Adopted winner) ) ->
        let stored =
          Option.get (Store.find_customer_by_stripe_id pool shared_cus)
        in
        Alcotest.(check string) "winner row id preserved" winner.id stored.id;
        Alcotest.(check string)
          "winner owner_id preserved (owner_b)"
          (Billable.owner_id owner_b)
          stored.owner_id;
        Alcotest.(check bool)
          "loser has no customer row" true
          (Option.is_none (Store.find_customer_by_owner pool owner_a))
    | _ ->
        Alcotest.fail
          "Expected exactly one Adopted and one Stripe_customer_already_linked \
           under concurrent cross-owner adoption"
  done;

  (* 2. Concurrent adopt_customer race for same owner with two different cus_* IDs *)
  let u_same = mk_user_id ~clock () in
  insert_user pool ~id:u_same ~email:"race_same_owner@example.test";
  let owner_same = Billable.user u_same in
  let cus_x = Ids.Customer_id.of_string_exn "cus_race_same_owner_x" in
  let cus_y = Ids.Customer_id.of_string_exn "cus_race_same_owner_y" in
  let rx, ry =
    Eio.Fiber.pair
      (fun () ->
        Stripe.Adopt.adopt_customer service ~owner:owner_same
          ~stripe_customer_id:cus_x ~verify_with_stripe:false ())
      (fun () ->
        Stripe.Adopt.adopt_customer service ~owner:owner_same
          ~stripe_customer_id:cus_y ~verify_with_stripe:false ())
  in
  (match (rx, ry) with
  | Ok (Stripe.Adopt.Adopted w), Error (Stripe.Adopt.Owner_already_linked cid)
    ->
      Alcotest.(check string)
        "reported linked cus_x"
        (Ids.Customer_id.to_string w.stripe_customer_id)
        (Ids.Customer_id.to_string cid)
  | Error (Stripe.Adopt.Owner_already_linked cid), Ok (Stripe.Adopt.Adopted w)
    ->
      Alcotest.(check string)
        "reported linked cus_y"
        (Ids.Customer_id.to_string w.stripe_customer_id)
        (Ids.Customer_id.to_string cid)
  | _ ->
      Alcotest.fail
        "Expected one Adopted and one Owner_already_linked under same-owner \
         race");

  (* 3. Symmetric guest (owner=None) vs owned checkout rejection *)
  let u1 = mk_user_id ~clock () in
  let u2 = mk_user_id ~clock () in
  insert_user pool ~id:u1 ~email:"sym_cs_1@example.test";
  insert_user pool ~id:u2 ~email:"sym_cs_2@example.test";
  let owner1 = Billable.user u1 in
  let owner2 = Billable.user u2 in
  ignore
    (Result.get_ok
       (Stripe.Adopt.adopt_customer service ~owner:owner1
          ~stripe_customer_id:(Ids.Customer_id.of_string_exn "cus_sym_cs_1")
          ~verify_with_stripe:false ()));
  ignore
    (Result.get_ok
       (Stripe.Adopt.adopt_customer service ~owner:owner2
          ~stripe_customer_id:(Ids.Customer_id.of_string_exn "cus_sym_cs_2")
          ~verify_with_stripe:false ()));

  let cs_owned = Ids.Checkout_session_id.of_string_exn "cs_test_sym_owned_1" in
  ignore
    (Result.get_ok
       (Stripe.Adopt.adopt_checkout_session service ~stripe_session_id:cs_owned
          ~mode:Store.Payment ~owner:owner1 ()));
  (match
     Stripe.Adopt.adopt_checkout_session service ~stripe_session_id:cs_owned
       ~mode:Store.Payment ()
   with
  | Error Stripe.Adopt.Checkout_already_linked_to_different_owner -> ()
  | _ ->
      Alcotest.fail
        "Expected guest (owner=None) adoption against owned checkout to fail");

  let cs_guest = Ids.Checkout_session_id.of_string_exn "cs_test_sym_guest_1" in
  ignore
    (Result.get_ok
       (Stripe.Adopt.adopt_checkout_session service ~stripe_session_id:cs_guest
          ~mode:Store.Payment ()));
  (match
     Stripe.Adopt.adopt_checkout_session service ~stripe_session_id:cs_guest
       ~mode:Store.Payment ~owner:owner1 ()
   with
  | Error Stripe.Adopt.Checkout_already_linked_to_different_owner -> ()
  | _ -> Alcotest.fail "Expected owned adoption against guest checkout to fail");
  (match
     Stripe.Adopt.adopt_checkout_session service ~stripe_session_id:cs_guest
       ~mode:Store.Payment ()
   with
  | Ok (Stripe.Adopt.Already_tracked _) -> ()
  | _ -> Alcotest.fail "Expected guest repeat adoption to be Already_tracked");

  (* 4. Concurrent adopt_checkout_session race + already-started checkout conflict *)
  let cs_race = Ids.Checkout_session_id.of_string_exn "cs_test_race_adopt_1" in
  let r1, r2 =
    Eio.Fiber.pair
      (fun () ->
        Stripe.Adopt.adopt_checkout_session service ~stripe_session_id:cs_race
          ~mode:Store.Payment ~owner:owner1 ())
      (fun () ->
        Stripe.Adopt.adopt_checkout_session service ~stripe_session_id:cs_race
          ~mode:Store.Payment ~owner:owner2 ())
  in
  (match (r1, r2) with
  | ( Ok (Stripe.Adopt.Adopted_checkout _),
      Error Stripe.Adopt.Checkout_already_linked_to_different_owner )
  | ( Error Stripe.Adopt.Checkout_already_linked_to_different_owner,
      Ok (Stripe.Adopt.Adopted_checkout _) ) ->
      ()
  | _ ->
      Alcotest.fail
        "Expected one Adopted_checkout and one \
         Checkout_already_linked_to_different_owner under concurrent race");

  (* Adopting a session already opened by Checkout.start_payment (different
     idempotency_key) handles stripe_session_id uniqueness cleanly *)
  let started =
    Result.get_ok
      (Stripe.Checkout.start_payment service ~owner:owner1
         ~items:
           [
             Stripe.Checkout.Inline_price_data
               {
                 name = "One-time pack";
                 unit_amount = Money.usd_cents 1500L;
                 quantity = 1;
               };
           ]
         ~expected_amount:(Money.usd_cents 1500L)
         ~success_url:"https://app.example.test/ok"
         ~cancel_url:"https://app.example.test/cancel" ())
  in
  (match
     Stripe.Adopt.adopt_checkout_session service
       ~stripe_session_id:started.stripe_id ~mode:Store.Payment ~owner:owner1 ()
   with
  | Ok (Stripe.Adopt.Already_tracked cs) ->
      Alcotest.(check string) "same checkout row" started.reservation.id cs.id
  | _ -> Alcotest.fail "Expected Already_tracked for owner1's started session");
  match
    Stripe.Adopt.adopt_checkout_session service
      ~stripe_session_id:started.stripe_id ~mode:Store.Payment ~owner:owner2 ()
  with
  | Error Stripe.Adopt.Checkout_already_linked_to_different_owner -> ()
  | _ ->
      Alcotest.fail
        "Expected Checkout_already_linked_to_different_owner for owner2"

let () =
  Store.ensure_registered ();
  Alcotest.run "camavel_facture_phase4"
    [
      ( "config_check",
        [
          Alcotest.test_case
            "Config_check preflight matrix, composition, and secret redaction"
            `Quick test_config_check_preflight_and_redaction;
          Alcotest.test_case
            "Config_check hardening: whitespace/CRLF, prefix-only keys, \
             sanitized transport errors, fail-closed APP_ENV, bounds parity"
            `Quick test_config_check_hardening_regressions;
        ] );
      ( "adopt_and_hooks",
        Db_harness.dual_dialect_cases ~migrations_dir
          "adopt existing Stripe customer and reconcile"
          test_adopt_customer_and_reconcile
        @ Db_harness.dual_dialect_cases ~migrations_dir
            "adopt in-flight checkout and incremental webhook hooks"
            test_adopt_checkout_and_incremental_hooks
        @ Db_harness.dual_dialect_cases ~migrations_dir
            "concurrent Adopt races, SQLite unique matching, and owner symmetry"
            test_adopt_races_and_symmetry );
    ]
