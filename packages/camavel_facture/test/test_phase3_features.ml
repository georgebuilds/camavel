(* MIT License. Dual-dialect Phase 3 integration tests for Camavel Facture:
   hosted invoices/receipts, Stripe Tax & Tax IDs, Billing Meters, dunning hooks
   with Mailables + Mail_assertions deduplication, GDPR Privacy, and Prune.
   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel
   Holdings Inc. *)

open Camavel_facture
module Fake_stripe = Camavel_facture_testing.Fake_stripe
module Db_harness = Camavel_test.Db_harness
module Mail_assertions = Camavel_test.Mail_assertions

let () = Mirage_crypto_rng_unix.use_default ()

let migrations_dir =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      "camavel-facture-phase3-migrations"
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
     );\n\
     CREATE TABLE failed_jobs (\n\
    \  id BIGSERIAL PRIMARY KEY,\n\
    \  original_job_id BIGINT NOT NULL CONSTRAINT \
     failed_jobs_original_job_id_key UNIQUE,\n\
    \  queue TEXT NOT NULL,\n\
    \  job_name TEXT NOT NULL,\n\
    \  payload_version INTEGER NOT NULL,\n\
    \  payload JSONB NOT NULL,\n\
    \  last_error TEXT NOT NULL,\n\
    \  failed_at TIMESTAMPTZ NOT NULL DEFAULT now()\n\
     );\n\
     CREATE TABLE mail_outbox_audit (\n\
    \  id BIGSERIAL PRIMARY KEY,\n\
    \  job_id BIGINT NOT NULL CONSTRAINT mail_outbox_audit_job_id_key UNIQUE,\n\
    \  mailable_name TEXT NOT NULL,\n\
    \  queue TEXT NOT NULL DEFAULT 'mail',\n\
    \  payload_version INTEGER NOT NULL DEFAULT 1,\n\
    \  idempotency_key TEXT CONSTRAINT mail_outbox_audit_idempotency_key_key \
     UNIQUE,\n\
    \  recipient_to TEXT NOT NULL,\n\
    \  subject TEXT NOT NULL,\n\
    \  status TEXT NOT NULL DEFAULT 'queued',\n\
    \  driver TEXT,\n\
    \  provider_message_id TEXT,\n\
    \  last_error TEXT,\n\
    \  queued_at TIMESTAMPTZ NOT NULL DEFAULT now(),\n\
    \  sent_at TIMESTAMPTZ\n\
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
     );\n\
     CREATE TABLE failed_jobs (\n\
    \  id INTEGER PRIMARY KEY AUTOINCREMENT,\n\
    \  original_job_id INTEGER NOT NULL CONSTRAINT \
     failed_jobs_original_job_id_key UNIQUE,\n\
    \  queue TEXT NOT NULL,\n\
    \  job_name TEXT NOT NULL,\n\
    \  payload_version INTEGER NOT NULL,\n\
    \  payload TEXT NOT NULL,\n\
    \  last_error TEXT NOT NULL,\n\
    \  failed_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))\n\
     );\n\
     CREATE TABLE mail_outbox_audit (\n\
    \  id INTEGER PRIMARY KEY AUTOINCREMENT,\n\
    \  job_id INTEGER NOT NULL CONSTRAINT mail_outbox_audit_job_id_key UNIQUE,\n\
    \  mailable_name TEXT NOT NULL,\n\
    \  queue TEXT NOT NULL DEFAULT 'mail',\n\
    \  payload_version INTEGER NOT NULL DEFAULT 1,\n\
    \  idempotency_key TEXT CONSTRAINT mail_outbox_audit_idempotency_key_key \
     UNIQUE,\n\
    \  recipient_to TEXT NOT NULL,\n\
    \  subject TEXT NOT NULL,\n\
    \  status TEXT NOT NULL DEFAULT 'queued',\n\
    \  driver TEXT,\n\
    \  provider_message_id TEXT,\n\
    \  last_error TEXT,\n\
    \  queued_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),\n\
    \  sent_at TEXT\n\
     );\n";
  write "0001_create_billing_tables.sql" Store.Migration.postgres_sql;
  write "0001_create_billing_tables.sqlite.sql" Store.Migration.sqlite_sql;
  dir

let setup_schema _pool = ()

let insert_user pool ~id ~email =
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
  Camavel_db.Query.On_pool.exec ~name:"test.insert_user" pool req (id, email)

let delete_user_tx tx ~id =
  let req =
    if Camavel_db.Tx.dialect tx = Camavel_db.Dialect.Postgres then
      Caqti_request.Infix.(
        (Caqti_type.string ->. Caqti_type.unit)
        @@ "DELETE FROM users WHERE id = ?::text::uuid")
    else
      Caqti_request.Infix.(
        (Caqti_type.string ->. Caqti_type.unit)
        @@ "DELETE FROM users WHERE id = ?")
  in
  Camavel_db.Query.exec ~name:"test.delete_user" tx req id

let make_clock ?(now_s = 1_797_000_000.0) () =
  let clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time clock now_s;
  (clock :> float Eio.Time.clock_ty Eio.Resource.t)

let ptime_of_s s =
  match Ptime.of_float_s (Int64.to_float s) with
  | Some t -> t
  | None -> assert false

let ptime_sub t secs = Option.get (Ptime.sub_span t (Ptime.Span.of_int_s secs))
let ptime_add t secs = Option.get (Ptime.add_span t (Ptime.Span.of_int_s secs))

let drain_jobs ~pool ~clock:_ ~registry ~queues =
  let rec loop () =
    match
      Camavel_db.Jobs.claim_next pool ~worker_id:"phase3-test" ~queues
        ~lease_s:30.0
    with
    | None -> ()
    | Some job -> (
        match Camavel_db.Jobs.run_record pool registry job with
        | Ok () -> loop ()
        | Error msg -> Alcotest.fail ("queued job failed: " ^ msg))
  in
  loop ()

let test_invoices_and_hosted_redirects _dialect pool =
  setup_schema pool;
  let clock = make_clock () in
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ()
  in
  let owner_a = Billable.org_exn "org_invoice_a" in
  let owner_b = Billable.org_exn "org_invoice_b" in
  let cust_a =
    Result.get_ok
      (Stripe.Customers.ensure service ~owner:owner_a ~email:"a@example.test" ())
  in
  let cust_b =
    Result.get_ok
      (Stripe.Customers.ensure service ~owner:owner_b ~email:"b@example.test" ())
  in
  let inv1 = Ids.Invoice_id.of_string_exn "in_phase3_001" in
  let inv2 = Ids.Invoice_id.of_string_exn "in_phase3_002" in
  let inv_b = Ids.Invoice_id.of_string_exn "in_phase3_other" in
  let now_s = 1_797_000_000L in
  Fake_stripe.set_invoice_json fake ~id:inv1
    (Fake_stripe.invoice_json ~id:inv1 ~customer_id:cust_a.stripe_customer_id
       ~number:"INV-2026-0001" ~status:"paid" ~subtotal_minor:2900L
       ~tax_minor:580L ~hosted_invoice_url:"https://invoice.stripe.com/i/inv1"
       ~invoice_pdf:"https://pay.stripe.com/invoice/inv1/pdf"
       ~receipt_url:"https://pay.stripe.com/receipts/inv1" ~paid_at_s:now_s
       ~created_s:(Int64.sub now_s 3600L) ());
  (* Basil+ total_taxes array without legacy top-level tax field *)
  Fake_stripe.set_invoice_json fake ~id:inv2
    (`Assoc
       [
         ("id", `String "in_phase3_002");
         ("object", `String "invoice");
         ( "customer",
           `String (Ids.Customer_id.to_string cust_a.stripe_customer_id) );
         ("livemode", `Bool false);
         ("status", `String "open");
         ("currency", `String "usd");
         ("number", `String "INV-2026-0002");
         ("subtotal", `Int 5000);
         ("total_taxes", `List [ `Assoc [ ("amount", `Int 450) ] ]);
         ("total", `Int 5450);
         ("amount_due", `Int 5450);
         ("amount_paid", `Int 0);
         ("hosted_invoice_url", `String "https://invoice.stripe.com/i/inv2");
         ("created", `Intlit (Int64.to_string now_s));
       ]);
  Fake_stripe.set_invoice_json fake ~id:inv_b
    (Fake_stripe.invoice_json ~id:inv_b ~customer_id:cust_b.stripe_customer_id
       ~number:"INV-2026-9999" ~status:"paid"
       ~hosted_invoice_url:"https://invoice.stripe.com/i/inv_b" ~created_s:now_s
       ());

  let synced_list =
    Result.get_ok
      (Stripe.Invoices.sync_customer_invoices service ~owner:owner_a ~limit:10
         ())
  in
  Alcotest.(check int)
    "synced 2 invoices for owner A" 2 (List.length synced_list);
  let stored = Store.list_invoices_for_owner pool owner_a () in
  Alcotest.(check int) "listed 2 invoices for owner A" 2 (List.length stored);
  let stored_inv2 = Option.get (Store.find_invoice_by_stripe_id pool inv2) in
  Alcotest.(check int64)
    "Basil+ total_taxes parsed into tax_minor" 450L stored_inv2.tax_minor;

  (* Fresh hosted URL redirects for Browser, Inertia, and HTMX *)
  let resp_browser =
    Result.get_ok
      (Stripe.Invoices.redirect_hosted service ~owner:owner_a ~invoice_id:inv1
         ~target:Stripe.Invoices.Hosted_invoice ())
  in
  Alcotest.(check int)
    "browser 303" 303
    (Camavel_http.Response.status resp_browser);
  Alcotest.(check (option string))
    "browser Location" (Some "https://invoice.stripe.com/i/inv1")
    (Camavel_http.Headers.get
       (Camavel_http.Response.headers resp_browser)
       "location");
  Alcotest.(check (option string))
    "Cache-Control no-store" (Some "no-store, private")
    (Camavel_http.Headers.get
       (Camavel_http.Response.headers resp_browser)
       "cache-control");

  let inertia_req =
    Camavel_http.Request.make_test
      ~headers:[ ("X-Inertia", "true") ]
      Camavel_http.Method.GET "/settings/billing/invoices/hosted"
  in
  let resp_pdf =
    Result.get_ok
      (Stripe.Invoices.redirect_hosted service ~owner:owner_a ~invoice_id:inv1
         ~target:Stripe.Invoices.Invoice_pdf ~req:inertia_req ())
  in
  Alcotest.(check int) "inertia 409" 409 (Camavel_http.Response.status resp_pdf);
  Alcotest.(check (option string))
    "X-Inertia-Location pdf" (Some "https://pay.stripe.com/invoice/inv1/pdf")
    (Camavel_http.Headers.get
       (Camavel_http.Response.headers resp_pdf)
       "x-inertia-location");

  let htmx_req =
    Camavel_http.Request.make_test
      ~headers:[ ("HX-Request", "true") ]
      Camavel_http.Method.GET "/settings/billing/invoices/hosted"
  in
  let resp_rcpt =
    Result.get_ok
      (Stripe.Invoices.redirect_hosted service ~owner:owner_a ~invoice_id:inv1
         ~target:Stripe.Invoices.Receipt ~req:htmx_req ())
  in
  Alcotest.(check int) "htmx 200" 200 (Camavel_http.Response.status resp_rcpt);
  Alcotest.(check (option string))
    "HX-Redirect receipt" (Some "https://pay.stripe.com/receipts/inv1")
    (Camavel_http.Headers.get
       (Camavel_http.Response.headers resp_rcpt)
       "hx-redirect");

  (* Unavailable PDF/Receipt on open invoice returns Link_unavailable *)
  (match
     Stripe.Invoices.redirect_hosted service ~owner:owner_a ~invoice_id:inv2
       ~target:Stripe.Invoices.Receipt ()
   with
  | Error (Stripe.Invoices.Link_unavailable Stripe.Invoices.Receipt) -> ()
  | _ -> Alcotest.fail "expected Link_unavailable for missing receipt");

  (* Cross-tenant IDOR rejected cleanly *)
  (match
     Stripe.Invoices.redirect_hosted service ~owner:owner_a ~invoice_id:inv_b ()
   with
  | Error Stripe.Invoices.Owner_mismatch -> ()
  | _ -> Alcotest.fail "expected Owner_mismatch on cross-tenant invoice");

  (* Monotonic invoice guards: paid, void, uncollectible, and open->draft *)
  Fake_stripe.set_invoice_json fake ~id:inv1
    (Fake_stripe.invoice_json ~id:inv1 ~customer_id:cust_a.stripe_customer_id
       ~number:"INV-2026-0001" ~status:"open" ~subtotal_minor:2900L
       ~created_s:now_s ());
  let after_stale =
    Result.get_ok (Stripe.Invoices.sync service ~owner:owner_a ~invoice_id:inv1)
  in
  Alcotest.(check bool)
    "paid invoice cannot regress to open" true
    (after_stale.status = Store.Invoice_paid);

  (* open -> draft must not regress *)
  Fake_stripe.set_invoice_json fake ~id:inv2
    (Fake_stripe.invoice_json ~id:inv2 ~customer_id:cust_a.stripe_customer_id
       ~number:"INV-2026-0002" ~status:"draft" ~subtotal_minor:5000L
       ~created_s:now_s ());
  let after_open_to_draft =
    Result.get_ok (Stripe.Invoices.sync service ~owner:owner_a ~invoice_id:inv2)
  in
  Alcotest.(check bool)
    "open invoice cannot regress to draft" true
    (after_open_to_draft.status = Store.Invoice_open);

  (* void -> open/uncollectible must not regress *)
  let inv_void = Ids.Invoice_id.of_string_exn "in_mono_void" in
  Fake_stripe.set_invoice_json fake ~id:inv_void
    (Fake_stripe.invoice_json ~id:inv_void
       ~customer_id:cust_a.stripe_customer_id ~status:"void"
       ~subtotal_minor:1000L ~created_s:now_s ());
  ignore
    (Result.get_ok
       (Stripe.Invoices.sync service ~owner:owner_a ~invoice_id:inv_void));
  Fake_stripe.set_invoice_json fake ~id:inv_void
    (Fake_stripe.invoice_json ~id:inv_void
       ~customer_id:cust_a.stripe_customer_id ~status:"open"
       ~subtotal_minor:1000L ~created_s:now_s ());
  let after_void_stale =
    Result.get_ok
      (Stripe.Invoices.sync service ~owner:owner_a ~invoice_id:inv_void)
  in
  Alcotest.(check bool)
    "void invoice cannot regress to open" true
    (after_void_stale.status = Store.Void);

  (* uncollectible blocks open/draft regressions while permitting paid and void *)
  let inv_uncol_paid = Ids.Invoice_id.of_string_exn "in_mono_uncol_paid" in
  Fake_stripe.set_invoice_json fake ~id:inv_uncol_paid
    (Fake_stripe.invoice_json ~id:inv_uncol_paid
       ~customer_id:cust_a.stripe_customer_id ~status:"uncollectible"
       ~subtotal_minor:1500L ~created_s:now_s ());
  ignore
    (Result.get_ok
       (Stripe.Invoices.sync service ~owner:owner_a ~invoice_id:inv_uncol_paid));
  List.iter
    (fun regressive ->
      Fake_stripe.set_invoice_json fake ~id:inv_uncol_paid
        (Fake_stripe.invoice_json ~id:inv_uncol_paid
           ~customer_id:cust_a.stripe_customer_id ~status:regressive
           ~subtotal_minor:1500L ~created_s:now_s ());
      let kept =
        Result.get_ok
          (Stripe.Invoices.sync service ~owner:owner_a
             ~invoice_id:inv_uncol_paid)
      in
      Alcotest.(check bool)
        ("uncollectible invoice cannot regress to " ^ regressive)
        true
        (kept.status = Store.Uncollectible))
    [ "open"; "draft" ];
  Fake_stripe.set_invoice_json fake ~id:inv_uncol_paid
    (Fake_stripe.invoice_json ~id:inv_uncol_paid
       ~customer_id:cust_a.stripe_customer_id ~status:"paid"
       ~subtotal_minor:1500L ~paid_at_s:now_s ~created_s:now_s ());
  let after_uncol_paid =
    Result.get_ok
      (Stripe.Invoices.sync service ~owner:owner_a ~invoice_id:inv_uncol_paid)
  in
  Alcotest.(check bool)
    "uncollectible invoice can advance to paid" true
    (after_uncol_paid.status = Store.Invoice_paid);

  let inv_uncol_void = Ids.Invoice_id.of_string_exn "in_mono_uncol_void" in
  Fake_stripe.set_invoice_json fake ~id:inv_uncol_void
    (Fake_stripe.invoice_json ~id:inv_uncol_void
       ~customer_id:cust_a.stripe_customer_id ~status:"uncollectible"
       ~subtotal_minor:1500L ~created_s:now_s ());
  ignore
    (Result.get_ok
       (Stripe.Invoices.sync service ~owner:owner_a ~invoice_id:inv_uncol_void));
  Fake_stripe.set_invoice_json fake ~id:inv_uncol_void
    (Fake_stripe.invoice_json ~id:inv_uncol_void
       ~customer_id:cust_a.stripe_customer_id ~status:"void"
       ~subtotal_minor:1500L ~created_s:now_s ());
  let after_uncol_void =
    Result.get_ok
      (Stripe.Invoices.sync service ~owner:owner_a ~invoice_id:inv_uncol_void)
  in
  Alcotest.(check bool)
    "uncollectible invoice can advance to void" true
    (after_uncol_void.status = Store.Void);

  (* Stripe host allowlist for stripe.com subdomains and https:// enforcement on hosted URLs *)
  List.iter
    (fun (label, bad_url) ->
      let inv_bad = Ids.Invoice_id.of_string_exn ("in_bad_" ^ label) in
      Fake_stripe.set_invoice_json fake ~id:inv_bad
        (Fake_stripe.invoice_json ~id:inv_bad
           ~customer_id:cust_a.stripe_customer_id ~status:"paid"
           ~hosted_invoice_url:bad_url ~created_s:now_s ());
      match
        Stripe.Invoices.fetch_hosted_links service ~owner:owner_a
          ~invoice_id:inv_bad
      with
      | Error (Stripe.Invoices.Stripe_api (Stripe.Client.Decode_error _)) -> ()
      | Ok _ ->
          Alcotest.fail
            ("expected hosted URL validation to reject " ^ label ^ ": "
           ^ bad_url)
      | Error err ->
          Alcotest.fail
            ("unexpected error for " ^ label ^ ": "
            ^ Stripe.Invoices.error_to_string err))
    [
      ("attacker_host", "https://attacker.example/phish");
      ("suffix_spoof", "https://stripe.com.attacker.example/phish");
      ("http_stripe", "http://invoice.stripe.com/i/insecure");
      ("javascript_uri", "javascript:alert(1)");
      ("control_chars", "https://invoice.stripe.com/i/ok\r\n");
    ];

  (* Production https:// + stripe.com subdomain enforcement on hosted URLs *)
  let prod_fake = Fake_stripe.create ~clock ~livemode:true () in
  let prod_cfg =
    Result.get_ok
      (Stripe.Config.make
         ~secret_key:(Fake_stripe.secret_key prod_fake)
         ~webhook_secret:(Fake_stripe.webhook_secret prod_fake)
         ~environment:Stripe.Config.Production ())
  in
  let prod_svc =
    Stripe.create ~pool ~clock
      ~client:(Fake_stripe.client prod_fake)
      ~config:prod_cfg ()
  in
  let prod_owner = Billable.org_exn "org_prod_inv" in
  let prod_cus_id = Ids.Customer_id.of_string_exn "cus_prod_unique_99" in
  let prod_now = ptime_of_s now_s in
  ignore
    (Result.get_ok
       (Camavel_db.Tx.transaction pool (fun tx ->
            Store.upsert_customer tx
              ~id:(Camavel.Uuid_v7.generate_string ~clock ())
              ~owner:prod_owner ~stripe_customer_id:prod_cus_id ~livemode:true
              ~now:prod_now ())));
  let inv_http = Ids.Invoice_id.of_string_exn "in_prod_http" in
  Fake_stripe.set_invoice_json prod_fake ~id:inv_http
    (Fake_stripe.invoice_json ~id:inv_http ~customer_id:prod_cus_id
       ~livemode:true ~status:"paid"
       ~hosted_invoice_url:"http://invoice.stripe.com/i/inv" ~created_s:now_s ());
  match
    Stripe.Invoices.fetch_hosted_links prod_svc ~owner:prod_owner
      ~invoice_id:inv_http
  with
  | Error (Stripe.Invoices.Stripe_api (Stripe.Client.Decode_error _)) -> ()
  | Ok _ ->
      Alcotest.fail "expected Production https:// check to reject http:// URL"
  | Error err ->
      Alcotest.fail
        ("unexpected error for Production https:// check: "
        ^ Stripe.Invoices.error_to_string err)

let test_stripe_tax_and_tax_ids _dialect pool =
  setup_schema pool;
  let clock = make_clock () in
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ()
  in
  let owner = Billable.org_exn "org_eu_vat" in
  let cust =
    Result.get_ok
      (Stripe.Customers.ensure service ~owner ~email:"eu@example.test" ())
  in
  (* Checkout with tax_policy_automatic ~collect_tax_id:true automatically sets
     customer_update[address]=auto AND customer_update[name]=auto even without
     passing ~update_name:true *)
  let price = Ids.Price_id.of_string_exn "price_team_monthly" in
  let policy = Stripe.Checkout.tax_policy_automatic ~collect_tax_id:true () in
  let _cs =
    Result.get_ok
      (Stripe.Checkout.start_subscription service ~owner ~tax_policy:policy
         ~items:[ Stripe.Checkout.Price { price; quantity = Some 2 } ]
         ~success_url:"https://app.example.test/ok"
         ~cancel_url:"https://app.example.test/cancel" ())
  in
  let last_req = List.rev (Fake_stripe.recorded_requests fake) |> List.hd in
  let form = Uri.query_of_encoded last_req.body in
  let field k =
    match List.assoc_opt k form with Some (v :: _) -> Some v | _ -> None
  in
  Alcotest.(check (option string))
    "automatic_tax[enabled]=true" (Some "true")
    (field "automatic_tax[enabled]");
  Alcotest.(check (option string))
    "tax_id_collection[enabled]=true" (Some "true")
    (field "tax_id_collection[enabled]");
  Alcotest.(check (option string))
    "customer_update[address]=auto" (Some "auto")
    (field "customer_update[address]");
  Alcotest.(check (option string))
    "customer_update[name]=auto implied by collect_tax_id" (Some "auto")
    (field "customer_update[name]");

  (* Direct ~tax_id_collection:Enabled (without ~tax_policy) also sends
     customer_update[name]=auto *)
  let _cs_direct =
    Result.get_ok
      (Stripe.Checkout.start_subscription service ~owner
         ~subscription_name:"secondary"
         ~tax_id_collection:Stripe.Checkout.Enabled ~reuse_open_session:false
         ~items:[ Stripe.Checkout.Price { price; quantity = Some 1 } ]
         ~success_url:"https://app.example.test/ok"
         ~cancel_url:"https://app.example.test/cancel" ())
  in
  let direct_req = List.rev (Fake_stripe.recorded_requests fake) |> List.hd in
  let direct_form = Uri.query_of_encoded direct_req.body in
  let direct_field k =
    match List.assoc_opt k direct_form with
    | Some (v :: _) -> Some v
    | _ -> None
  in
  Alcotest.(check (option string))
    "direct tax_id_collection sends customer_update[name]=auto" (Some "auto")
    (direct_field "customer_update[name]");

  (* Fake_stripe enforces customer_update[address]=auto and customer_update[name]=auto *)
  let raw_client =
    Stripe.Client.create ~client:(Fake_stripe.client fake)
      ~config:
        (Result.get_ok
           (Stripe.Config.make
              ~secret_key:(Fake_stripe.secret_key fake)
              ~webhook_secret:(Fake_stripe.webhook_secret fake)
              ~environment:Stripe.Config.Test_env ()))
  in
  (match
     Stripe.Client.post_form raw_client
       ~idempotency_key:
         (Ids.Idempotency_key.of_string_exn "idem_missing_addr_update")
       "/v1/checkout/sessions"
       [
         ("mode", "subscription");
         ("customer", Ids.Customer_id.to_string cust.stripe_customer_id);
         ("automatic_tax[enabled]", "true");
         ("line_items[0][price]", "price_team_monthly");
       ]
   with
  | Error (Stripe.Client.Http_error { status = 400; _ }) -> ()
  | _ ->
      Alcotest.fail
        "expected Fake_stripe 400 when automatic_tax lacks \
         customer_update[address]=auto");
  (match
     Stripe.Client.post_form raw_client
       ~idempotency_key:
         (Ids.Idempotency_key.of_string_exn "idem_missing_name_update")
       "/v1/checkout/sessions"
       [
         ("mode", "subscription");
         ("customer", Ids.Customer_id.to_string cust.stripe_customer_id);
         ("tax_id_collection[enabled]", "true");
         ("line_items[0][price]", "price_team_monthly");
       ]
   with
  | Error (Stripe.Client.Http_error { status = 400; _ }) -> ()
  | _ ->
      Alcotest.fail
        "expected Fake_stripe 400 when tax_id_collection lacks \
         customer_update[name]=auto");

  (* Update tax_exempt and verify local persistence *)
  let updated =
    Result.get_ok
      (Stripe.Tax.update_customer_tax_exempt service ~owner
         ~tax_exempt:Store.Reverse ())
  in
  Alcotest.(check bool)
    "customer tax_exempt updated to reverse" true
    (updated.tax_exempt = Store.Reverse);
  let reloaded = Option.get (Store.find_customer_by_owner pool owner) in
  Alcotest.(check bool)
    "persisted reverse tax_exempt" true
    (reloaded.tax_exempt = Store.Reverse);

  (* Create, idempotently replay, list, and delete customer Tax IDs *)
  let idem = Ids.Idempotency_key.of_string_exn "idem_tax_id_eu_vat_1" in
  let tid1 =
    Result.get_ok
      (Stripe.Tax.create_tax_id service ~owner ~tax_type:"eu_vat"
         ~value:"DE123456789" ~idempotency_key:idem ())
  in
  let tid1_replay =
    Result.get_ok
      (Stripe.Tax.create_tax_id service ~owner ~tax_type:"eu_vat"
         ~value:"DE123456789" ~idempotency_key:idem ())
  in
  Alcotest.(check bool)
    "idempotent create returns same txi_ id" true
    (Ids.Tax_id_id.equal tid1.id tid1_replay.id);
  Alcotest.(check string) "tax_type" "eu_vat" tid1.tax_type;
  Alcotest.(check string) "value" "DE123456789" tid1.value;
  Alcotest.(check bool)
    "customer_id matches" true
    (Ids.Customer_id.equal tid1.customer_id cust.stripe_customer_id);

  let listed =
    Result.get_ok (Stripe.Tax.list_customer_tax_ids service ~owner ())
  in
  Alcotest.(check int) "1 tax_id listed" 1 (List.length listed);

  (* Validation failures *)
  (match
     Stripe.Tax.create_tax_id service ~owner ~tax_type:"INVALID TYPE!"
       ~value:"DE123" ()
   with
  | Error (Stripe.Tax.Invalid_input _) -> ()
  | _ -> Alcotest.fail "expected Invalid_input for bad tax_type");
  (match
     Stripe.Tax.create_tax_id service ~owner ~tax_type:"eu_vat" ~value:"   " ()
   with
  | Error (Stripe.Tax.Invalid_input _) -> ()
  | _ -> Alcotest.fail "expected Invalid_input for blank tax_id value");

  (* Delete Tax ID and verify 404 on repeat *)
  Alcotest.(check bool)
    "delete tax_id succeeded" true
    (Result.get_ok (Stripe.Tax.delete_tax_id service ~owner ~tax_id:tid1.id ()));
  (match Stripe.Tax.delete_tax_id service ~owner ~tax_id:tid1.id () with
  | Error Stripe.Tax.Tax_id_not_found -> ()
  | _ -> Alcotest.fail "expected Tax_id_not_found after deletion");
  Alcotest.(check int)
    "0 tax_ids after delete" 0
    (List.length
       (Result.get_ok (Stripe.Tax.list_customer_tax_ids service ~owner ())))

let test_billing_meters _dialect pool =
  setup_schema pool;
  let clock = make_clock ~now_s:1_797_000_000.0 () in
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ()
  in
  let owner = Billable.org_exn "org_metered" in
  let cust =
    Result.get_ok
      (Stripe.Customers.ensure service ~owner ~email:"meter@example.test" ())
  in
  let now = ptime_of_s 1_797_000_000L in
  let idem = Ids.Idempotency_key.of_string_exn "idem_meter_001" in
  let ev =
    Result.get_ok
      (Stripe.Meters.record_event service ~owner ~event_name:"api_requests"
         ~value:420L ~identifier:"req_batch_001" ~timestamp:now
         ~extra_payload:[ ("region", "us-east") ]
         ~idempotency_key:idem ())
  in
  Alcotest.(check string) "identifier" "req_batch_001" ev.identifier;
  Alcotest.(check int64) "value" 420L ev.value;
  Alcotest.(check bool)
    "customer matches" true
    (Ids.Customer_id.equal ev.stripe_customer_id cust.stripe_customer_id);
  Alcotest.(check int)
    "1 meter event recorded in fake" 1
    (List.length (Fake_stripe.meter_events fake));

  (* Same Idempotency-Key replays cleanly *)
  let ev_replay =
    Result.get_ok
      (Stripe.Meters.record_event service ~owner ~event_name:"api_requests"
         ~value:420L ~identifier:"req_batch_001" ~timestamp:now
         ~idempotency_key:idem ())
  in
  Alcotest.(check string)
    "replayed identifier" "req_batch_001" ev_replay.identifier;
  Alcotest.(check int)
    "still 1 meter event in fake" 1
    (List.length (Fake_stripe.meter_events fake));

  (* Different Idempotency-Key with duplicate identifier is rejected *)
  (match
     Stripe.Meters.record_event service ~owner ~event_name:"api_requests"
       ~value:420L ~identifier:"req_batch_001" ~timestamp:now ()
   with
  | Error (Stripe.Meters.Duplicate_identifier "req_batch_001") -> ()
  | _ -> Alcotest.fail "expected Duplicate_identifier on reused identifier");

  (* Input validation checks *)
  (match
     Stripe.Meters.record_event service ~owner ~event_name:"api_requests"
       ~value:(-1L) ~identifier:"req_neg" ()
   with
  | Error (Stripe.Meters.Invalid_input _) -> ()
  | _ -> Alcotest.fail "expected Invalid_input on negative meter value");
  (match
     Stripe.Meters.record_event service ~owner ~event_name:"api_requests"
       ~value:10L ~identifier:"req_too_old"
       ~timestamp:(ptime_sub now (36 * 86_400))
       ()
   with
  | Error (Stripe.Meters.Invalid_input _) -> ()
  | _ -> Alcotest.fail "expected Invalid_input beyond 35-day backdate window");
  (match
     Stripe.Meters.record_event service ~owner ~event_name:"api_requests"
       ~value:10L ~identifier:"req_too_future" ~timestamp:(ptime_add now 600) ()
   with
  | Error (Stripe.Meters.Invalid_input _) -> ()
  | _ -> Alcotest.fail "expected Invalid_input beyond 5-minute future window");
  match
    Stripe.Meters.record_event service ~owner ~event_name:"api_requests"
      ~value:10L ~identifier:"req_bad_extra"
      ~extra_payload:[ ("stripe_customer_id", "cus_spoof") ]
      ()
  with
  | Error (Stripe.Meters.Invalid_input _) -> ()
  | _ -> Alcotest.fail "expected Invalid_input on reserved extra_payload key"

let test_dunning_hooks_mailables_and_deduplication _dialect pool =
  setup_schema pool;
  let clock = make_clock ~now_s:1_797_000_000.0 () in
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let mail_fake = Camavel.Mail.Fake.make ~clock () in
  let app_config = Camavel.Config.make_test () in
  let app_key = app_config.app_key in
  let paid_count = ref 0 in
  let recovered_count = ref 0 in
  let failed_count = ref 0 in
  let sca_count = ref 0 in
  let seen_event_ids = ref [] in
  let hooks =
    {
      Stripe.Hooks.empty with
      on_payment_action_required =
        Some
          (fun tx inv ->
            incr sca_count;
            let evt_id =
              Option.get (Stripe.Reconcile.current_event_id ())
              |> Ids.Event_id.to_string
            in
            seen_event_ids := evt_id :: !seen_event_ids;
            let payload =
              Mailables.payment_action_required_payload_of_invoice
                ~recipient_email:"subscriber@example.test"
                ~action_url:"https://invoice.stripe.com/i/sca_3ds"
                ~billing_url:"https://app.example.test/settings/billing"
                ~event_id:evt_id inv
            in
            ignore
              (Camavel.Mail.queue ~app_key tx Mailables.payment_action_required
                 payload);
            Ok ());
      on_payment_failed =
        Some
          (fun tx inv ->
            incr failed_count;
            let evt_id =
              Option.get (Stripe.Reconcile.current_event_id ())
              |> Ids.Event_id.to_string
            in
            let payload =
              Mailables.payment_failed_payload_of_invoice
                ~recipient_email:"subscriber@example.test"
                ~billing_url:"https://app.example.test/settings/billing"
                ~portal_url:"https://billing.stripe.com/p/session/bps_dunning"
                ~event_id:evt_id inv
            in
            ignore
              (Camavel.Mail.queue ~app_key tx Mailables.payment_failed payload);
            Ok ());
      on_invoice_paid =
        Some
          (fun tx inv ->
            incr paid_count;
            let evt_id =
              Option.get (Stripe.Reconcile.current_event_id ())
              |> Ids.Event_id.to_string
            in
            let payload =
              Mailables.receipt_payload_of_invoice
                ~recipient_email:"subscriber@example.test"
                ~billing_url:"https://app.example.test/settings/billing"
                ~event_id:evt_id inv
            in
            ignore
              (Camavel.Mail.queue ~app_key tx Mailables.payment_receipt payload);
            Ok ());
      on_payment_recovered =
        Some
          (fun _tx _inv ->
            incr recovered_count;
            Ok ());
    }
  in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ~execution_mode:(Stripe.Config.Jobs_queue { queue = "billing" })
      ~hooks ()
  in
  let registry = Camavel_db.Jobs.Registry.create () in
  Stripe.Webhook.register_jobs service registry;
  Mailables.register_all registry ~config:app_config
    ~mail:(Camavel.Mail.Fake.service mail_fake)
    ();

  let owner = Billable.org_exn "org_dunning" in
  let cust =
    Result.get_ok
      (Stripe.Customers.ensure service ~owner ~email:"subscriber@example.test"
         ())
  in
  let sub_id = Ids.Subscription_id.of_string_exn "sub_dunning_1" in
  let inv_id = Ids.Invoice_id.of_string_exn "in_dunning_1" in
  let now_s = 1_797_000_000L in
  Fake_stripe.set_subscription_json fake ~id:sub_id
    (Fake_stripe.subscription_json ~id:sub_id
       ~customer_id:cust.stripe_customer_id ~status:"past_due"
       ~latest_invoice_id:inv_id ());
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_type:"customer.subscription.updated"
       ~object_id:(Ids.Subscription_id.to_string sub_id)
       ~customer_id:cust.stripe_customer_id ());
  drain_jobs ~pool ~clock ~registry ~queues:[ "billing" ];

  (* 1. invoice.payment_action_required (3DS/SCA) *)
  Fake_stripe.set_invoice_json fake ~id:inv_id
    (Fake_stripe.invoice_json ~id:inv_id ~customer_id:cust.stripe_customer_id
       ~subscription_id:sub_id ~number:"INV-DUN-001" ~status:"open"
       ~subtotal_minor:2900L ~tax_minor:290L ~amount_due_minor:3190L
       ~amount_paid_minor:0L ~created_s:now_s ());
  let sca_evt_id = Ids.Event_id.of_string_exn "evt_sca_001" in
  ignore
    (Fake_stripe.deliver_event fake ~service ~event_id:sca_evt_id
       ~event_type:"invoice.payment_action_required" ~object_id:"in_dunning_1"
       ~customer_id:cust.stripe_customer_id ());
  (* Duplicate delivery of same evt_id must NOT double-enqueue *)
  let dup_resp =
    Fake_stripe.deliver_event fake ~service ~event_id:sca_evt_id
      ~event_type:"invoice.payment_action_required" ~object_id:"in_dunning_1"
      ~customer_id:cust.stripe_customer_id ()
  in
  Alcotest.(check int)
    "dup webhook 200" 200
    (Camavel_http.Response.status dup_resp);
  drain_jobs ~pool ~clock ~registry ~queues:[ "billing"; "mail" ];
  (* Re-running reconcile_event_by_stripe_id on processed event must NOT re-fire *)
  ignore (Stripe.Reconcile.reconcile_event_by_stripe_id service sca_evt_id);
  Alcotest.(check int) "SCA hook fired exactly once" 1 !sca_count;
  let sca_mails =
    Mail_assertions.assert_mailable_sent Mailables.payment_action_required
      ~to_email:"subscriber@example.test" mail_fake
  in
  Alcotest.(check int) "1 SCA email delivered" 1 (List.length sca_mails);
  Mail_assertions.assert_both_bodies_present (List.hd sca_mails);
  ignore
    (Mail_assertions.find_link_matching
       ~substring:"invoice.stripe.com/i/sca_3ds" (List.hd sca_mails));

  (* 2. invoice.payment_failed *)
  let fail_evt_id = Ids.Event_id.of_string_exn "evt_fail_001" in
  ignore
    (Fake_stripe.deliver_event fake ~service ~event_id:fail_evt_id
       ~event_type:"invoice.payment_failed" ~object_id:"in_dunning_1"
       ~customer_id:cust.stripe_customer_id ());
  drain_jobs ~pool ~clock ~registry ~queues:[ "billing"; "mail" ];
  Alcotest.(check int) "payment_failed hook fired once" 1 !failed_count;
  let fail_mails =
    Mail_assertions.assert_mailable_sent Mailables.payment_failed
      ~to_email:"subscriber@example.test" mail_fake
  in
  Alcotest.(check int)
    "1 payment_failed email delivered" 1 (List.length fail_mails);
  Mail_assertions.assert_both_bodies_present (List.hd fail_mails);

  (* 3. Recovery: invoice.paid fires on_invoice_paid AND on_payment_recovered *)
  Fake_stripe.set_invoice_json fake ~id:inv_id
    (Fake_stripe.invoice_json ~id:inv_id ~customer_id:cust.stripe_customer_id
       ~subscription_id:sub_id ~number:"INV-DUN-001" ~status:"paid"
       ~subtotal_minor:2900L ~tax_minor:290L ~amount_due_minor:0L
       ~amount_paid_minor:3190L ~paid_at_s:now_s ~created_s:now_s ());
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_id:(Ids.Event_id.of_string_exn "evt_paid_001")
       ~event_type:"invoice.paid" ~object_id:"in_dunning_1"
       ~customer_id:cust.stripe_customer_id ());
  drain_jobs ~pool ~clock ~registry ~queues:[ "billing"; "mail" ];
  Alcotest.(check int) "on_invoice_paid fired once" 1 !paid_count;
  Alcotest.(check int) "on_payment_recovered fired once" 1 !recovered_count;
  let rcpt_mails =
    Mail_assertions.assert_mailable_sent Mailables.payment_receipt
      ~to_email:"subscriber@example.test" mail_fake
  in
  Alcotest.(check int) "1 receipt email delivered" 1 (List.length rcpt_mails);

  (* 4. Delayed invoice.payment_failed & duplicate invoice.paid (new evt_id) after
     already paid must NOT fire dunning or double-send receipts! *)
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_id:(Ids.Event_id.of_string_exn "evt_late_fail_002")
       ~event_type:"invoice.payment_failed" ~object_id:"in_dunning_1"
       ~customer_id:cust.stripe_customer_id ());
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_id:(Ids.Event_id.of_string_exn "evt_late_paid_002")
       ~event_type:"invoice.paid" ~object_id:"in_dunning_1"
       ~customer_id:cust.stripe_customer_id ());
  drain_jobs ~pool ~clock ~registry ~queues:[ "billing"; "mail" ];
  Alcotest.(check int)
    "late fail did not fire on_payment_failed" 1 !failed_count;
  Alcotest.(check int)
    "late paid did not double-fire on_invoice_paid" 1 !paid_count;
  Mail_assertions.assert_sent_count 3 mail_fake;

  (* 5. Normal renewal: active sub + invoice.finalized (open) -> invoice.paid
     must fire on_invoice_paid and must NOT false-fire on_payment_recovered *)
  Fake_stripe.set_subscription_json fake ~id:sub_id
    (Fake_stripe.subscription_json ~id:sub_id
       ~customer_id:cust.stripe_customer_id ~status:"active" ());
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_id:(Ids.Event_id.of_string_exn "evt_sub_active_001")
       ~event_type:"customer.subscription.updated"
       ~object_id:(Ids.Subscription_id.to_string sub_id)
       ~customer_id:cust.stripe_customer_id ());
  drain_jobs ~pool ~clock ~registry ~queues:[ "billing" ];

  let inv_normal = Ids.Invoice_id.of_string_exn "in_normal_renewal_1" in
  Fake_stripe.set_invoice_json fake ~id:inv_normal
    (Fake_stripe.invoice_json ~id:inv_normal
       ~customer_id:cust.stripe_customer_id ~subscription_id:sub_id
       ~number:"INV-NORM-001" ~status:"open" ~subtotal_minor:2900L
       ~amount_due_minor:2900L ~amount_paid_minor:0L ~created_s:now_s ());
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_id:(Ids.Event_id.of_string_exn "evt_norm_fin_001")
       ~event_type:"invoice.finalized" ~object_id:"in_normal_renewal_1"
       ~customer_id:cust.stripe_customer_id ());
  drain_jobs ~pool ~clock ~registry ~queues:[ "billing"; "mail" ];
  Fake_stripe.set_invoice_json fake ~id:inv_normal
    (Fake_stripe.invoice_json ~id:inv_normal
       ~customer_id:cust.stripe_customer_id ~subscription_id:sub_id
       ~number:"INV-NORM-001" ~status:"paid" ~subtotal_minor:2900L
       ~amount_due_minor:0L ~amount_paid_minor:2900L ~paid_at_s:now_s
       ~created_s:now_s ());
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_id:(Ids.Event_id.of_string_exn "evt_norm_paid_001")
       ~event_type:"invoice.paid" ~object_id:"in_normal_renewal_1"
       ~customer_id:cust.stripe_customer_id ());
  drain_jobs ~pool ~clock ~registry ~queues:[ "billing"; "mail" ];
  Alcotest.(check int) "normal renewal fired on_invoice_paid" 2 !paid_count;
  Alcotest.(check int)
    "normal renewal did NOT fire on_payment_recovered" 1 !recovered_count;

  (* 6. Recovery after sub already flipped active before invoice.paid arrives:
     invoice.payment_failed -> sub active -> invoice.paid MUST fire recovery *)
  let inv_recov = Ids.Invoice_id.of_string_exn "in_recov_after_active_1" in
  Fake_stripe.set_invoice_json fake ~id:inv_recov
    (Fake_stripe.invoice_json ~id:inv_recov ~customer_id:cust.stripe_customer_id
       ~subscription_id:sub_id ~number:"INV-RECOV-001" ~status:"open"
       ~subtotal_minor:2900L ~amount_due_minor:2900L ~amount_paid_minor:0L
       ~created_s:now_s ());
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_id:(Ids.Event_id.of_string_exn "evt_recov_fail_001")
       ~event_type:"invoice.payment_failed" ~object_id:"in_recov_after_active_1"
       ~customer_id:cust.stripe_customer_id ());
  drain_jobs ~pool ~clock ~registry ~queues:[ "billing"; "mail" ];
  Alcotest.(check int) "second payment_failed fired" 2 !failed_count;
  Fake_stripe.set_invoice_json fake ~id:inv_recov
    (Fake_stripe.invoice_json ~id:inv_recov ~customer_id:cust.stripe_customer_id
       ~subscription_id:sub_id ~number:"INV-RECOV-001" ~status:"paid"
       ~subtotal_minor:2900L ~amount_due_minor:0L ~amount_paid_minor:2900L
       ~paid_at_s:now_s ~created_s:now_s ());
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_id:(Ids.Event_id.of_string_exn "evt_recov_paid_001")
       ~event_type:"invoice.paid" ~object_id:"in_recov_after_active_1"
       ~customer_id:cust.stripe_customer_id ());
  drain_jobs ~pool ~clock ~registry ~queues:[ "billing"; "mail" ];
  Alcotest.(check int) "recovery invoice paid count" 3 !paid_count;
  Alcotest.(check int)
    "recovery fired via prior dunning ledger even with active sub" 2
    !recovered_count;

  (* 7. Delayed invoice.payment_failed and invoice.payment_action_required after
     subscription is canceled must be suppressed *)
  Fake_stripe.set_subscription_json fake ~id:sub_id
    (Fake_stripe.subscription_json ~id:sub_id
       ~customer_id:cust.stripe_customer_id ~status:"canceled"
       ~canceled_at_s:now_s ~ended_at_s:now_s ());
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_id:(Ids.Event_id.of_string_exn "evt_sub_canceled_001")
       ~event_type:"customer.subscription.deleted"
       ~object_id:(Ids.Subscription_id.to_string sub_id)
       ~customer_id:cust.stripe_customer_id ());
  drain_jobs ~pool ~clock ~registry ~queues:[ "billing" ];

  let inv_after_cancel = Ids.Invoice_id.of_string_exn "in_after_cancel_1" in
  Fake_stripe.set_invoice_json fake ~id:inv_after_cancel
    (Fake_stripe.invoice_json ~id:inv_after_cancel
       ~customer_id:cust.stripe_customer_id ~subscription_id:sub_id
       ~number:"INV-CANC-001" ~status:"open" ~subtotal_minor:2900L
       ~amount_due_minor:2900L ~amount_paid_minor:0L ~created_s:now_s ());
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_id:(Ids.Event_id.of_string_exn "evt_cancel_fail_001")
       ~event_type:"invoice.payment_failed" ~object_id:"in_after_cancel_1"
       ~customer_id:cust.stripe_customer_id ());
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_id:(Ids.Event_id.of_string_exn "evt_cancel_sca_001")
       ~event_type:"invoice.payment_action_required"
       ~object_id:"in_after_cancel_1" ~customer_id:cust.stripe_customer_id ());
  drain_jobs ~pool ~clock ~registry ~queues:[ "billing"; "mail" ];
  Alcotest.(check int)
    "delayed payment_failed suppressed on canceled sub" 2 !failed_count;
  Alcotest.(check int)
    "delayed payment_action_required suppressed on canceled sub" 1 !sca_count;

  (* 8. Mailables control-char rejection before trim and trimmed rendering *)
  let stored_inv_normal =
    Option.get (Store.find_invoice_by_stripe_id pool inv_normal)
  in
  let bad_crlf_payload =
    Mailables.receipt_payload_of_invoice ~recipient_email:"user@example.test"
      ~billing_url:"https://app.example.test/settings/billing\r\n"
      ~event_id:"evt_crlf_test" stored_inv_normal
  in
  (match Mailables.payment_receipt.envelope bad_crlf_payload with
  | Error (`Invalid_header _) -> ()
  | _ -> Alcotest.fail "expected Mailables to reject trailing CRLF in URL");
  let padded_payload =
    Mailables.receipt_payload_of_invoice ~recipient_email:"user@example.test"
      ~billing_url:"  https://app.example.test/settings/billing  "
      ~event_id:"evt_padded_test" stored_inv_normal
  in
  let rendered_text =
    Mailables.payment_receipt.render_text
      Camavel.Mail.Render_context.default_for_validation padded_payload
  in
  Alcotest.(check bool)
    "trimmed billing_url rendered without padding spaces" true
    (not
       (String.length rendered_text > 0 && String.contains rendered_text '\r'));
  Alcotest.(check bool)
    "trimmed URL present cleanly" true
    (let needle =
       "hosted invoice: https://app.example.test/settings/billing\n"
     in
     let nlen = String.length needle and hlen = String.length rendered_text in
     let rec loop i =
       if i + nlen > hlen then false
       else if String.sub rendered_text i nlen = needle then true
       else loop (i + 1)
     in
     loop 0)

let test_gdpr_privacy_and_retention_prune _dialect pool =
  setup_schema pool;
  let clock = make_clock ~now_s:1_797_000_000.0 () in
  let fake = Fake_stripe.create ~clock ~livemode:false () in
  let hook_fired_after_unlink = ref false in
  let sub_hook_fired_after_unlink = ref false in
  let hooks =
    {
      Stripe.Hooks.empty with
      on_payment_failed =
        Some
          (fun _tx _inv ->
            hook_fired_after_unlink := true;
            Ok ());
      on_subscription_synced =
        Some
          (fun _tx _sub ->
            sub_hook_fired_after_unlink := true;
            Ok ());
      on_subscription_canceled =
        Some
          (fun _tx _sub ->
            sub_hook_fired_after_unlink := true;
            Ok ());
    }
  in
  let service =
    Stripe.create_for_test ~pool ~clock ~client:(Fake_stripe.client fake)
      ~secret_key:(Fake_stripe.secret_key fake)
      ~webhook_secret:(Fake_stripe.webhook_secret fake)
      ~execution_mode:Stripe.Config.Inline_in_request ~hooks ()
  in
  let uid_s = Camavel.Uuid_v7.generate_string ~clock () in
  let uid = Result.get_ok (Camavel_shared.Ids.User_id.of_string uid_s) in
  insert_user pool ~id:uid_s ~email:"gdpr@example.test";
  let owner = Billable.user uid in
  let cust =
    Result.get_ok
      (Stripe.Customers.ensure service ~owner ~email:"gdpr@example.test" ())
  in
  (* Create a paid checkout and an expired unpaid checkout *)
  let price = Ids.Price_id.of_string_exn "price_team_monthly" in
  let paid_cs =
    Result.get_ok
      (Stripe.Checkout.start_payment service ~owner
         ~items:
           [
             Stripe.Checkout.Inline_price_data
               {
                 name = "One-time";
                 unit_amount = Money.usd_cents 1500L;
                 quantity = 1;
               };
           ]
         ~expected_amount:(Money.usd_cents 1500L)
         ~success_url:"https://app.example.test/ok"
         ~cancel_url:"https://app.example.test/cancel" ())
  in
  ignore
    (Fake_stripe.deliver_checkout_completed fake ~service
       ~session_id:paid_cs.stripe_id ~amount_total_minor:1500L ~currency:"usd"
       ());
  (* Sync an invoice for statutory financial audit preservation *)
  let inv_id = Ids.Invoice_id.of_string_exn "in_gdpr_audit_1" in
  Fake_stripe.set_invoice_json fake ~id:inv_id
    (Fake_stripe.invoice_json ~id:inv_id ~customer_id:cust.stripe_customer_id
       ~number:"INV-GDPR-1" ~status:"paid" ~subtotal_minor:1500L
       ~created_s:1_797_000_000L ());
  ignore (Stripe.Invoices.sync service ~owner ~invoice_id:inv_id);

  (* Delete user alongside Privacy.unlink_billable_tx in one transaction *)
  let report =
    Result.get_ok
      (Camavel_db.Tx.transaction pool (fun tx ->
           let r = Privacy.unlink_billable_tx tx ~clock ~owner in
           delete_user_tx tx ~id:uid_s;
           Ok r))
  in
  Alcotest.(check bool) "unlinked" true report.unlinked;
  Alcotest.(check bool) "tombstone set" true (Option.is_some report.tombstone);
  Alcotest.(check bool)
    "active owner lookup cleared" true
    (Option.is_none (Store.find_customer_by_owner pool owner));
  let tomb_cust =
    Option.get (Store.find_customer_by_stripe_id pool cust.stripe_customer_id)
  in
  Alcotest.(check bool)
    "anonymized_at set" true
    (Option.is_some tomb_cust.anonymized_at);
  Alcotest.(check bool)
    "user_id cleared" true
    (Option.is_none tomb_cust.user_id);
  Alcotest.(check bool)
    "statutory invoice preserved" true
    (Option.is_some (Store.find_invoice_by_stripe_id pool inv_id));
  let cs_after =
    Option.get (Store.find_checkout_by_stripe_id pool paid_cs.stripe_id)
  in
  Alcotest.(check bool)
    "checkout user_id cleared" true
    (Option.is_none cs_after.user_id);

  (* Delayed customer.updated webhook MUST NOT overwrite pm_* on anonymized customer *)
  Fake_stripe.set_customer_json fake ~id:cust.stripe_customer_id
    (`Assoc
       [
         ("id", `String (Ids.Customer_id.to_string cust.stripe_customer_id));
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
                           ("brand", `String "visa"); ("last4", `String "4242");
                         ] );
                   ] );
             ] );
       ]);
  ignore
    (Fake_stripe.deliver_event fake ~service ~event_type:"customer.updated"
       ~object_id:(Ids.Customer_id.to_string cust.stripe_customer_id)
       ~customer_id:cust.stripe_customer_id ());
  let after_late_cust =
    Option.get (Store.find_customer_by_stripe_id pool cust.stripe_customer_id)
  in
  Alcotest.(check (option string))
    "pm_last4 stays None after delayed customer.updated" None
    after_late_cust.pm_last4;

  (* Delayed invoice.payment_failed on anonymized customer preserves invoice but
     does not fire user-facing dunning hooks *)
  let inv_late = Ids.Invoice_id.of_string_exn "in_gdpr_late_open" in
  Fake_stripe.set_invoice_json fake ~id:inv_late
    (Fake_stripe.invoice_json ~id:inv_late ~customer_id:cust.stripe_customer_id
       ~status:"open" ~subtotal_minor:1000L ~amount_due_minor:1000L
       ~created_s:1_797_000_000L ());
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_type:"invoice.payment_failed" ~object_id:"in_gdpr_late_open"
       ~customer_id:cust.stripe_customer_id ());
  Alcotest.(check bool)
    "no dunning hook fired for anonymized customer" false
    !hook_fired_after_unlink;
  Alcotest.(check bool)
    "non-PII invoice still persisted" true
    (Option.is_some (Store.find_invoice_by_stripe_id pool inv_late));

  (* Delayed customer.subscription.updated on anonymized customer must be
     ignored without upserting subscriptions or firing subscription hooks *)
  let sub_late_id = Ids.Subscription_id.of_string_exn "sub_gdpr_late_1" in
  Fake_stripe.set_subscription_json fake ~id:sub_late_id
    (`Assoc
       [
         ("id", `String (Ids.Subscription_id.to_string sub_late_id));
         ( "customer",
           `String (Ids.Customer_id.to_string cust.stripe_customer_id) );
         ("status", `String "canceled");
         ("currency", `String "usd");
         ("livemode", `Bool false);
         ("items", `Assoc [ ("data", `List []) ]);
       ]);
  ignore
    (Fake_stripe.deliver_event fake ~service
       ~event_type:"customer.subscription.updated"
       ~object_id:(Ids.Subscription_id.to_string sub_late_id)
       ~customer_id:cust.stripe_customer_id ());
  Alcotest.(check bool)
    "no subscription hook fired for anonymized customer" false
    !sub_hook_fired_after_unlink;
  Alcotest.(check bool)
    "no subscription row upserted for anonymized customer" true
    (Option.is_none (Store.find_subscription_by_stripe_id pool sub_late_id));

  (* Known webhook event with missing data.object.id must transition to
     terminal Ignored instead of stranding in Processing *)
  let no_obj_evt_id = Ids.Event_id.of_string_exn "evt_missing_obj_id_1" in
  let no_obj_now = ptime_of_s 1_797_000_000L in
  ignore
    (Camavel_db.Tx.transaction pool (fun tx ->
         ignore
           (Store.record_webhook_event tx ~stripe_event_id:no_obj_evt_id
              ~event_type:"customer.subscription.updated" ~livemode:false
              ~stripe_created_at:no_obj_now ~received_at:no_obj_now ());
         Ok ()));
  let no_obj_res =
    Result.get_ok
      (Stripe.Reconcile.reconcile_event_by_stripe_id service no_obj_evt_id)
  in
  Alcotest.(check bool)
    "missing object id returns Ignored" true
    (no_obj_res = Stripe.Reconcile.Ignored);
  let no_obj_row =
    Option.get (Store.find_webhook_event_by_stripe_id pool no_obj_evt_id)
  in
  Alcotest.(check bool)
    "missing object id persisted as terminal Ignored" true
    (no_obj_row.status = Store.Ignored);

  (* Retention Prune: seed old processed webhook, old failed webhook, and old
     unpaid expired checkout, then test dry-run + real run *)
  let now = ptime_of_s 1_797_000_000L in
  let old_ts = ptime_sub now (100 * 86_400) in
  let old_cs_ts = ptime_sub now (40 * 86_400) in
  ignore
    (Camavel_db.Tx.transaction pool (fun tx ->
         (match
            Store.record_webhook_event tx
              ~stripe_event_id:(Ids.Event_id.of_string_exn "evt_old_proc")
              ~event_type:"invoice.paid" ~livemode:false
              ~stripe_created_at:old_ts ~received_at:old_ts ()
          with
         | `Recorded e -> Store.mark_webhook_processed tx ~id:e.id ~now:old_ts
         | `Duplicate _ -> ());
         (match
            Store.record_webhook_event tx
              ~stripe_event_id:(Ids.Event_id.of_string_exn "evt_old_fail")
              ~event_type:"invoice.paid" ~livemode:false
              ~stripe_created_at:old_ts ~received_at:old_ts ()
          with
         | `Recorded e ->
             Store.mark_webhook_failed tx ~id:e.id ~failure_code:"err"
               ~now:old_ts
         | `Duplicate _ -> ());
         ignore
           (Store.reserve_checkout tx
              ~id:(Camavel.Uuid_v7.generate_string ~clock ())
              ~mode:Store.Subscription
              ~idempotency_key:(Ids.Idempotency_key.of_string_exn "idem_old_cs")
              ~expires_at:old_cs_ts ~now:old_cs_ts ());
         Ok ()));
  let dry =
    Result.get_ok
      (Prune.run ~pool ~now ~webhook_days:90 ~checkout_days:30 ~dry_run:true ())
  in
  Alcotest.(check int)
    "dry-run sees 1 old processed webhook" 1 dry.webhook_events;
  Alcotest.(check int)
    "dry-run sees 1 old unpaid checkout" 1 dry.expired_checkouts;
  Alcotest.(check bool)
    "paid history preserved flag" true dry.preserved_paid_history;

  let real =
    Result.get_ok
      (Prune.run ~pool ~now ~webhook_days:90 ~checkout_days:30 ~dry_run:false ())
  in
  Alcotest.(check int) "pruned 1 webhook" 1 real.webhook_events;
  Alcotest.(check int) "pruned 1 unpaid checkout" 1 real.expired_checkouts;
  Alcotest.(check bool)
    "old processed webhook deleted" true
    (Option.is_none
       (Store.find_webhook_event_by_stripe_id pool
          (Ids.Event_id.of_string_exn "evt_old_proc")));
  Alcotest.(check bool)
    "old failed webhook preserved" true
    (Option.is_some
       (Store.find_webhook_event_by_stripe_id pool
          (Ids.Event_id.of_string_exn "evt_old_fail")));
  Alcotest.(check bool)
    "paid checkout preserved" true
    (Option.is_some (Store.find_checkout_by_stripe_id pool paid_cs.stripe_id));
  ignore price

let () =
  Alcotest.run "camavel_facture_phase3"
    [
      ( "invoices_and_hosted_redirects",
        Db_harness.dual_dialect_cases ~migrations_dir
          "invoices sync, Basil+ tax, fresh hosted redirects, IDOR & https"
          test_invoices_and_hosted_redirects );
      ( "stripe_tax_and_tax_ids",
        Db_harness.dual_dialect_cases ~migrations_dir
          "Checkout tax_policy, customer tax_exempt, Tax IDs CRUD"
          test_stripe_tax_and_tax_ids );
      ( "billing_meters",
        Db_harness.dual_dialect_cases ~migrations_dir
          "Billing Meters validation, duplicate identifier & idempotency"
          test_billing_meters );
      ( "dunning_and_mailables",
        Db_harness.dual_dialect_cases ~migrations_dir
          "dunning hooks, recovery, Mailables & Mail_assertions deduplication"
          test_dunning_hooks_mailables_and_deduplication );
      ( "gdpr_and_prune",
        Db_harness.dual_dialect_cases ~migrations_dir
          "Privacy.unlink_billable, delayed webhook protection & Prune"
          test_gdpr_privacy_and_retention_prune );
    ]
