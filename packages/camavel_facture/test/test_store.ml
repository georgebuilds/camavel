(* MIT License. Dual-dialect storage, migration parity, and GDPR unlink tests for Camavel_facture.Store. *)

open Camavel_facture
open Camavel_test

let ptime_of_float f =
  match Ptime.of_float_s f with Some t -> t | None -> assert false

let add_seconds t s =
  match Ptime.add_span t (Ptime.Span.of_int_s s) with Some t -> t | None -> t

let now = ptime_of_float 1_800_000_000.0
let user_id_s = "0194e7c2-5b1a-7c3e-9d40-6f2a8b1c4e90"
let user_id = Result.get_ok (Camavel_shared.Ids.User_id.of_string user_id_s)

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let migrations_dir =
  let dir =
    Filename.concat (Filename.get_temp_dir_name ()) "camavel-facture-migrations"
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

let exec_sql pool sql =
  Camavel_db.Pool.with_connection pool (fun conn ->
      match Camavel_db.Pool.Internal.exec_oneshot conn sql with
      | Ok () -> ()
      | Error err ->
          Alcotest.failf "SQL failed: %s (%s)" sql (Caqti_error.show err))

let insert_user pool =
  exec_sql pool
    (Printf.sprintf
       "INSERT INTO users (id, email, password_hash) VALUES ('%s', \
        'billing-test@example.test', 'x')"
       user_id_s)

let delete_user pool =
  exec_sql pool (Printf.sprintf "DELETE FROM users WHERE id = '%s'" user_id_s)

let tx pool f =
  match Camavel_db.Tx.transaction pool (fun tx -> Ok (f tx)) with
  | Ok v -> v
  | Error () -> Alcotest.fail "transaction failed"

let test_migration_sql_parity () =
  let pg_file = read_file "../migrations/0001_create_billing_tables.sql" in
  let sq_file =
    read_file "../migrations/0001_create_billing_tables.sqlite.sql"
  in
  Alcotest.(check string)
    "postgres_sql matches migration file" pg_file Store.Migration.postgres_sql;
  Alcotest.(check string)
    "sqlite_sql matches migration file" sq_file Store.Migration.sqlite_sql;
  let contains needle haystack =
    let nlen = String.length needle and hlen = String.length haystack in
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0
  in
  (* Verify PII-minimized webhook ledger has zero raw JSON payload column *)
  Alcotest.(check bool)
    "no raw payload column in postgres_sql" false
    (contains "payload" Store.Migration.postgres_sql);
  Alcotest.(check bool)
    "no raw payload column in sqlite_sql" false
    (contains "payload" Store.Migration.sqlite_sql);
  (* Verify SAQ A boundary: no PAN or CVC columns *)
  Alcotest.(check bool)
    "no card_number column" false
    (contains "card_number" Store.Migration.postgres_sql);
  Alcotest.(check bool)
    "no cvc column" false
    (contains "cvc" Store.Migration.postgres_sql);
  let src = Store.Migration.source ~directory:"migrations" in
  Alcotest.(check string) "migration namespace" "camavel_facture" src.namespace;
  (* Verify Camavel_migrations.Splitter parses both dialects cleanly and all 6 tables exist *)
  let pg_stmts =
    Camavel_migrations.Splitter.split_statements Store.Migration.postgres_sql
  in
  let sq_stmts =
    Camavel_migrations.Splitter.split_statements Store.Migration.sqlite_sql
  in
  Alcotest.(check int)
    "matching statement count across PostgreSQL and SQLite migrations"
    (List.length pg_stmts) (List.length sq_stmts);
  Alcotest.(check int)
    "6 tables + 10 indexes = 16 statements" 16 (List.length pg_stmts)

let test_dual_owners_and_gdpr_unlink _dialect pool =
  insert_user pool;
  let user_owner = Billable.user user_id in
  let org_owner = Billable.org_exn "org_acme_42" in
  let cust_user =
    tx pool (fun tx ->
        Result.get_ok
          (Store.upsert_customer tx ~id:"0194e7c2-5b1a-7c3e-9d40-000000000001"
             ~owner:user_owner
             ~stripe_customer_id:(Ids.Customer_id.of_string_exn "cus_user_1")
             ~livemode:false ~pm_kind:"card" ~pm_brand:"visa" ~pm_last4:"4242"
             ~pm_exp_month:8 ~pm_exp_year:2029 ~now ()))
  in
  let cust_org =
    tx pool (fun tx ->
        Result.get_ok
          (Store.upsert_customer tx ~id:"0194e7c2-5b1a-7c3e-9d40-000000000002"
             ~owner:org_owner
             ~stripe_customer_id:(Ids.Customer_id.of_string_exn "cus_org_1")
             ~livemode:false ~tax_exempt:Store.Reverse ~now ()))
  in
  let _cs_user =
    tx pool (fun tx ->
        Store.reserve_checkout tx ~id:"0194e7c2-5b1a-7c3e-9d40-000000000099"
          ~customer_id:cust_user.id ~user_id ~mode:Store.Payment
          ~idempotency_key:
            (Ids.Idempotency_key.of_string_exn "checkout:gdpr-cs-1")
          ~expires_at:(add_seconds now 1800) ~now ())
  in
  Alcotest.(check bool)
    "user customer has user_id" true
    (Option.is_some cust_user.user_id);
  Alcotest.(check bool)
    "org customer has null user_id" true
    (Option.is_none cust_org.user_id);
  Alcotest.(check bool)
    "lookup user owner" true
    (Option.is_some (Store.find_customer_by_owner pool user_owner));
  Alcotest.(check bool)
    "lookup org owner" true
    (Option.is_some (Store.find_customer_by_owner pool org_owner));

  (* GDPR: deleting users row triggers ON DELETE SET NULL without breaking billing_customers *)
  delete_user pool;
  let after_delete =
    Option.get
      (Store.find_customer_by_stripe_id pool
         (Ids.Customer_id.of_string_exn "cus_user_1"))
  in
  Alcotest.(check bool)
    "ON DELETE SET NULL cleared user_id" true
    (Option.is_none after_delete.user_id);

  (* GDPR unlink_billable clears pm_* display fields, sets anonymized_at, and allows re-registration *)
  let unlinked =
    tx pool (fun tx ->
        Store.unlink_billable tx ~owner:user_owner ~tombstone:"erased:tomb-1"
          ~now:(add_seconds now 60))
  in
  Alcotest.(check bool) "unlink succeeded" true unlinked;
  Alcotest.(check bool)
    "active owner lookup now None" true
    (Option.is_none (Store.find_customer_by_owner pool user_owner));
  let erased_row =
    Option.get
      (Store.find_customer_by_stripe_id pool
         (Ids.Customer_id.of_string_exn "cus_user_1"))
  in
  Alcotest.(check bool)
    "pm_last4 cleared" true
    (Option.is_none erased_row.pm_last4);
  Alcotest.(check bool)
    "pm_brand cleared" true
    (Option.is_none erased_row.pm_brand);
  Alcotest.(check bool)
    "anonymized_at recorded" true
    (Option.is_some erased_row.anonymized_at);
  let unlinked_cs =
    tx pool (fun tx ->
        Option.get
          (Store.find_checkout_by_id_tx tx
             "0194e7c2-5b1a-7c3e-9d40-000000000099"))
  in
  Alcotest.(check bool)
    "checkout user_id cleared on unlink" true
    (Option.is_none unlinked_cs.user_id);
  let upsert_res =
    tx pool (fun tx ->
        Store.upsert_customer tx ~id:"0194e7c2-5b1a-7c3e-9d40-000000000098"
          ~owner:user_owner
          ~stripe_customer_id:(Ids.Customer_id.of_string_exn "cus_user_1")
          ~livemode:false ~pm_brand:"visa" ~pm_last4:"4242"
          ~now:(add_seconds now 90) ())
  in
  Alcotest.(check bool)
    "upsert_customer rejects anonymized customer" true
    (upsert_res = Error `Customer_anonymized);
  (* Partial unique index allows re-registering the same owner_kind + owner_id *)
  insert_user pool;
  let reregistered =
    tx pool (fun tx ->
        Result.get_ok
          (Store.upsert_customer tx ~id:"0194e7c2-5b1a-7c3e-9d40-000000000003"
             ~owner:user_owner
             ~stripe_customer_id:(Ids.Customer_id.of_string_exn "cus_user_2")
             ~livemode:false ~now:(add_seconds now 120) ()))
  in
  Alcotest.(check string)
    "new stripe_customer_id after re-register" "cus_user_2"
    (Ids.Customer_id.to_string reregistered.stripe_customer_id);

  (* Payment method replacement: switching card -> non-card clears stale card
     metadata while a pm_kind=None upsert preserves existing payment method. *)
  let with_card =
    tx pool (fun tx ->
        Result.get_ok
          (Store.upsert_customer tx ~id:"0194e7c2-5b1a-7c3e-9d40-000000000003"
             ~owner:user_owner
             ~stripe_customer_id:(Ids.Customer_id.of_string_exn "cus_user_2")
             ~livemode:false ~pm_kind:"card" ~pm_brand:"visa" ~pm_last4:"4242"
             ~pm_exp_month:12 ~pm_exp_year:2030 ~now:(add_seconds now 130) ()))
  in
  Alcotest.(check (option string))
    "card brand set" (Some "visa") with_card.pm_brand;
  let preserved =
    tx pool (fun tx ->
        Result.get_ok
          (Store.upsert_customer tx ~id:"0194e7c2-5b1a-7c3e-9d40-000000000003"
             ~owner:user_owner
             ~stripe_customer_id:(Ids.Customer_id.of_string_exn "cus_user_2")
             ~livemode:false ~now:(add_seconds now 140) ()))
  in
  Alcotest.(check (option string))
    "pm_kind=None preserves card brand" (Some "visa") preserved.pm_brand;
  Alcotest.(check (option string))
    "pm_kind=None preserves card last4" (Some "4242") preserved.pm_last4;
  let switched_sepa =
    tx pool (fun tx ->
        Result.get_ok
          (Store.upsert_customer tx ~id:"0194e7c2-5b1a-7c3e-9d40-000000000003"
             ~owner:user_owner
             ~stripe_customer_id:(Ids.Customer_id.of_string_exn "cus_user_2")
             ~livemode:false ~pm_kind:"sepa_debit" ~now:(add_seconds now 150) ()))
  in
  Alcotest.(check (option string))
    "switched pm_kind to sepa_debit" (Some "sepa_debit") switched_sepa.pm_kind;
  Alcotest.(check (option string))
    "stale card brand cleared on non-card PM" None switched_sepa.pm_brand;
  Alcotest.(check (option string))
    "stale card last4 cleared on non-card PM" None switched_sepa.pm_last4;
  Alcotest.(check (option int))
    "stale card exp_month cleared on non-card PM" None
    switched_sepa.pm_exp_month;
  Alcotest.(check (option int))
    "stale card exp_year cleared on non-card PM" None switched_sepa.pm_exp_year

let test_subscriptions_checkouts_invoices_and_webhooks _dialect pool =
  insert_user pool;
  let owner = Billable.user user_id in
  let cust =
    tx pool (fun tx ->
        Result.get_ok
          (Store.upsert_customer tx ~id:"0194e7c2-5b1a-7c3e-9d40-000000000010"
             ~owner
             ~stripe_customer_id:(Ids.Customer_id.of_string_exn "cus_full_1")
             ~livemode:false ~now ()))
  in
  let price_pro = Ids.Price_id.of_string_exn "price_pro_monthly" in
  let sub =
    tx pool (fun tx ->
        Store.upsert_subscription tx ~id:"0194e7c2-5b1a-7c3e-9d40-000000000011"
          ~customer_id:cust.id ~subscription_name:"default"
          ~stripe_subscription_id:
            (Ids.Subscription_id.of_string_exn "sub_full_1")
          ~stripe_status:Subscription.Active ~primary_price_id:price_pro
          ~quantity:3 ~currency:Money.Currency.usd ~current_period_start:now
          ~current_period_end:(add_seconds now 2_592_000)
          ~cancel_at_period_end:false
          ~items:
            [
              {
                Store.id = "0194e7c2-5b1a-7c3e-9d40-000000000012";
                stripe_item_id = Ids.Subscription_item_id.of_string_exn "si_1";
                stripe_product_id = Ids.Product_id.of_string_exn "prod_1";
                stripe_price_id = price_pro;
                billing_scheme = Subscription.Licensed;
                meter_event_name = None;
                quantity = Some 3;
              };
            ]
          ~now ())
  in
  let retained =
    tx pool (fun tx ->
        Store.upsert_subscription tx ~id:sub.id ~customer_id:cust.id
          ~subscription_name:"default"
          ~stripe_subscription_id:sub.stripe_subscription_id
          ~stripe_status:Subscription.Past_due ~currency:Money.Currency.usd
          ~cancel_at_period_end:false ~items:[] ~now:(add_seconds now (-1)) ())
  in
  Alcotest.(check bool)
    "stale snapshot retains status and items" true
    (retained.stripe_status = Subscription.Active
    && List.length retained.items = 1);
  Alcotest.(check int) "1 subscription item" 1 (List.length sub.items);
  Alcotest.(check bool)
    "entitlement check passes" true
    (Entitlement.check pool ~now ~owner (Entitlement.has_price price_pro));

  (* Checkout reservation round-trip *)
  let reserved =
    tx pool (fun tx ->
        Store.reserve_checkout tx ~id:"0194e7c2-5b1a-7c3e-9d40-000000000013"
          ~customer_id:cust.id ~user_id ~mode:Store.Payment
          ~client_reference_id:"order-42"
          ~idempotency_key:
            (Ids.Idempotency_key.of_string_exn "checkout:order-42")
          ~expected_amount_minor:4900L ~currency:Money.Currency.usd
          ~expires_at:(add_seconds now 1800) ~now ())
  in
  Alcotest.(check bool)
    "initial status reserved" true
    (reserved.status = Store.Reserved);
  let opened =
    tx pool (fun tx ->
        Store.mark_checkout_open tx ~id:reserved.id
          ~stripe_session_id:
            (Ids.Checkout_session_id.of_string_exn "cs_test_99")
          ~now:(add_seconds now 5))
  in
  Alcotest.(check bool) "status open" true (opened.status = Store.Open);
  let completed =
    tx pool (fun tx ->
        Store.mark_checkout_completed tx ~id:reserved.id
          ~payment_status:Store.Paid ~now:(add_seconds now 10) ())
  in
  Alcotest.(check bool)
    "status complete" true
    (completed.status = Store.Complete);
  let after_open =
    tx pool (fun tx ->
        Store.mark_checkout_open tx ~id:reserved.id
          ~stripe_session_id:
            (Ids.Checkout_session_id.of_string_exn "cs_test_99")
          ~now:(add_seconds now 15))
  in
  Alcotest.(check bool)
    "mark_checkout_open does not regress complete" true
    (after_open.status = Store.Complete);
  tx pool (fun tx ->
      Store.mark_checkout_status tx ~id:reserved.id ~status:Store.Expired
        ~now:(add_seconds now 20) ());
  let after_expired =
    tx pool (fun tx -> Option.get (Store.find_checkout_by_id_tx tx reserved.id))
  in
  Alcotest.(check bool)
    "mark_checkout_status does not regress complete to expired" true
    (after_expired.status = Store.Complete);

  (* Invoice round-trip *)
  let inv =
    tx pool (fun tx ->
        Store.upsert_invoice tx ~id:"0194e7c2-5b1a-7c3e-9d40-000000000014"
          ~customer_id:cust.id ~subscription_id:sub.id
          ~stripe_invoice_id:(Ids.Invoice_id.of_string_exn "in_test_1")
          ~number:"INV-2026-0001" ~status:Store.Invoice_paid
          ~currency:Money.Currency.usd ~subtotal_minor:2682L ~tax_minor:218L
          ~total_minor:2900L ~amount_due_minor:0L ~amount_paid_minor:2900L
          ~paid_at:now ~created_at:now ())
  in
  Alcotest.(check int64) "invoice total" 2900L inv.total_minor;
  Alcotest.(check int)
    "list invoices count" 1
    (List.length
       (Store.list_invoices_for_customer pool ~customer_id:cust.id ()));

  (* Webhook event idempotent deduplication *)
  let evt_id = Ids.Event_id.of_string_exn "evt_dedup_1" in
  let first =
    tx pool (fun tx ->
        Store.record_webhook_event tx ~stripe_event_id:evt_id
          ~event_type:"invoice.paid" ~api_version:"2026-09-30.endive"
          ~livemode:false ~stripe_object_id:"in_test_1"
          ~stripe_customer_id:cust.stripe_customer_id ~stripe_created_at:now
          ~received_at:now ())
  in
  let second =
    tx pool (fun tx ->
        Store.record_webhook_event tx ~stripe_event_id:evt_id
          ~event_type:"invoice.paid" ~api_version:"2026-09-30.endive"
          ~livemode:false ~stripe_object_id:"in_test_1"
          ~stripe_customer_id:cust.stripe_customer_id ~stripe_created_at:now
          ~received_at:now ())
  in
  (match (first, second) with
  | `Recorded e1, `Duplicate e2 ->
      Alcotest.(check int64) "duplicate returns same ledger id" e1.id e2.id;
      (* Terminal 'processed' event must not regress to 'failed' *)
      tx pool (fun tx -> Store.mark_webhook_processed tx ~id:e1.id ~now);
      tx pool (fun tx ->
          Store.mark_webhook_failed tx ~id:e1.id
            ~failure_code:"late_worker_error" ~now:(add_seconds now 5));
      let after_proc =
        Option.get (Store.find_webhook_event_by_stripe_id pool evt_id)
      in
      Alcotest.(check bool)
        "mark_webhook_failed preserves processed status" true
        (after_proc.status = Store.Processed);
      Alcotest.(check (option string))
        "mark_webhook_failed leaves processed failure_code None" None
        after_proc.failure_code
  | _ -> Alcotest.fail "expected Recorded then Duplicate");

  (* Terminal 'ignored' event must not regress to 'failed' *)
  let ign_evt_id = Ids.Event_id.of_string_exn "evt_ignored_terminal_1" in
  match
    tx pool (fun tx ->
        Store.record_webhook_event tx ~stripe_event_id:ign_evt_id
          ~event_type:"customer.updated" ~api_version:"2026-09-30.endive"
          ~livemode:false ~stripe_object_id:"cus_full_1"
          ~stripe_customer_id:cust.stripe_customer_id ~stripe_created_at:now
          ~received_at:now ())
  with
  | `Recorded e_ign ->
      tx pool (fun tx -> Store.mark_webhook_ignored tx ~id:e_ign.id ~now);
      tx pool (fun tx ->
          Store.mark_webhook_failed tx ~id:e_ign.id
            ~failure_code:"late_worker_error" ~now:(add_seconds now 5));
      let after_ign =
        Option.get (Store.find_webhook_event_by_stripe_id pool ign_evt_id)
      in
      Alcotest.(check bool)
        "mark_webhook_failed preserves ignored status" true
        (after_ign.status = Store.Ignored);
      Alcotest.(check (option string))
        "mark_webhook_failed leaves ignored failure_code None" None
        after_ign.failure_code
  | `Duplicate _ -> Alcotest.fail "expected fresh ignored webhook event"

let test_opt_in_query_registry () =
  let count_facture () =
    List.length
      (List.filter
         (fun (Camavel_db.Query_registry.Entry e) ->
           String.starts_with ~prefix:"Camavel_facture.Store." e.name)
         (Camavel_db.Query_registry.all ()))
  in
  Alcotest.(check int)
    "opt-in: 0 facture queries before ensure_registered" 0 (count_facture ());
  Store.ensure_registered ();
  Alcotest.(check int)
    "86 facture queries registered after ensure_registered" 86
    (count_facture ());
  Store.ensure_registered ();
  Alcotest.(check int) "ensure_registered is idempotent" 86 (count_facture ())

let () =
  Alcotest.run "camavel_facture_store"
    [
      ( "migrations",
        [
          Alcotest.test_case "opt-in Query_registry registration" `Quick
            test_opt_in_query_registry;
          Alcotest.test_case "SQL file parity & PII/SAQ-A invariants" `Quick
            test_migration_sql_parity;
        ] );
      ( "dual_dialect_customers_gdpr",
        Db_harness.dual_dialect_cases ~migrations_dir
          "dual User+Org owners, ON DELETE SET NULL, and GDPR unlink"
          test_dual_owners_and_gdpr_unlink );
      ( "dual_dialect_all_tables",
        Db_harness.dual_dialect_cases ~migrations_dir
          "subscriptions, checkout reservations, invoices, and webhook ledger"
          test_subscriptions_checkouts_invoices_and_webhooks );
    ]
