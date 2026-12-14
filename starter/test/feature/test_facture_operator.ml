(* MIT License. Installed camavel-facture operator CLI integration tests on
   isolated SQLite 3 and PostgreSQL 16 fixtures.
   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel
   Holdings Inc. *)

module Facture = Camavel_facture
module Fake_stripe = Camavel_facture_testing.Fake_stripe
module Harness = Camavel_test.Harness
module Db_harness = Camavel_test.Db_harness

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
      "camavel-facture-operator-migrations"
  in
  if not (Sys.file_exists dir) then Unix.mkdir dir 0o700;
  let src = starter_migrations_dir () in
  Array.iter
    (fun name ->
      if Filename.check_suffix name ".sql" then (
        let contents =
          In_channel.with_open_bin (Filename.concat src name)
            In_channel.input_all
        in
        let oc = open_out_bin (Filename.concat dir name) in
        output_string oc contents;
        close_out oc))
    (Sys.readdir src);
  let write name contents =
    let oc = open_out_bin (Filename.concat dir name) in
    output_string oc contents;
    close_out oc
  in
  write "0099_create_billing_tables.sql" Facture.Store.Migration.postgres_sql;
  write "0099_create_billing_tables.sqlite.sql"
    Facture.Store.Migration.sqlite_sql;
  dir

let read_all channel =
  let buffer = Buffer.create 1024 in
  (try
     while true do
       Buffer.add_string buffer (input_line channel);
       Buffer.add_char buffer '\n'
     done
   with End_of_file -> ());
  Buffer.contents buffer

let run_cli ~database_url ?(include_app_env = true) ?(extra_env = []) args =
  let bin = Sys.argv.(1) in
  let argv = Array.of_list (bin :: args) in
  let overrides =
    ("DATABASE_URL", database_url)
    :: (if include_app_env then [ ("APP_ENV", "test") ] else [])
    @ extra_env
  in
  let keys = List.map fst overrides in
  let base_env =
    Unix.environment () |> Array.to_list
    |> List.filter (fun entry ->
        match String.index_opt entry '=' with
        | None -> true
        | Some index ->
            let key = String.sub entry 0 index in
            (not (List.mem key keys))
            && (not (String.equal key "APP_ENV"))
            && (not (String.equal key "STRIPE_SECRET_KEY"))
            && (not (String.equal key "STRIPE_WEBHOOK_SECRET"))
            && (not (String.equal key "STRIPE_API_BASE"))
            && (not (String.equal key "CAMAVEL_LISTEN_FD"))
            && not (String.equal key "CAMAVEL_READY_FD"))
  in
  let env =
    Array.of_list (base_env @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)
  in
  Eio_unix.run_in_systhread (fun () ->
      let out_channel, in_channel, err_channel =
        Unix.open_process_args_full bin argv env
      in
      close_out in_channel;
      let stdout = read_all out_channel in
      let stderr = read_all err_channel in
      let code =
        match
          Unix.close_process_full (out_channel, in_channel, err_channel)
        with
        | Unix.WEXITED code -> code
        | Unix.WSIGNALED signal -> 128 + signal
        | Unix.WSTOPPED signal -> 128 + signal
      in
      (code, String.trim stdout, String.trim stderr))

let parse_stdout output =
  match Yojson.Safe.from_string output with
  | json -> json
  | exception Yojson.Json_error _ ->
      Alcotest.fail ("CLI stdout was not JSON: " ^ output)

let json_member json key = Yojson.Safe.Util.member key json
let json_string json key = json_member json key |> Yojson.Safe.Util.to_string
let json_bool json key = json_member json key |> Yojson.Safe.Util.to_bool
let json_int json key = json_member json key |> Yojson.Safe.Util.to_int

let contains ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec loop index =
    if nlen = 0 then true
    else if index + nlen > hlen then false
    else if String.sub haystack index nlen = needle then true
    else loop (index + 1)
  in
  loop 0

let assert_no_secrets ~secrets stdout stderr =
  List.iter
    (fun sec ->
      List.iter
        (fun output ->
          Alcotest.(check bool)
            "output must never contain secret material" false
            (contains ~haystack:output ~needle:sec))
        [ stdout; stderr ])
    secrets

let start_mock_stripe_server ~sw ~stdenv ~cus_id ~sub_id ~inv_id ~expected_auth
    =
  let sock =
    Eio.Net.listen ~reuse_addr:true ~backlog:8 ~sw stdenv#net
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr sock with
    | `Tcp (_, port) -> port
    | _ -> Alcotest.fail "expected TCP listening socket"
  in
  let stop_p, stop_r = Eio.Promise.create () in
  let ready_p, ready_r = Eio.Promise.create () in
  let cus_s = Facture.Ids.Customer_id.to_string cus_id in
  let now_s = 1_800_000_000L in
  let period_end_s = Int64.add now_s (Int64.of_int (30 * 86_400)) in
  let handler (req : Camavel_http.Request.t) =
    let auth = Camavel_http.Request.header req "Authorization" in
    let path = Camavel_http.Request.path req in
    if auth <> Some ("Bearer " ^ expected_auth) then
      Camavel_http.Response.json Camavel_http.Status.unauthorized
        (`Assoc
           [
             ( "error",
               `Assoc
                 [
                   ("type", `String "authentication_error");
                   ("message", `String ("Invalid API key: " ^ expected_auth));
                 ] );
           ])
    else if String.equal path ("/v1/customers/" ^ cus_s) then
      Camavel_http.Response.json Camavel_http.Status.ok
        (`Assoc
           [
             ("id", `String cus_s);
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
                               ("exp_month", `Int 12);
                               ("exp_year", `Int 2029);
                             ] );
                       ] );
                 ] );
           ])
    else if String.equal path "/v1/subscriptions" then
      let sub_json =
        Fake_stripe.subscription_json ~id:sub_id ~customer_id:cus_id
          ~livemode:false ~status:"active"
          ~price_id:(Facture.Ids.Price_id.of_string_exn "price_team_monthly")
          ~item_id:
            (Facture.Ids.Subscription_item_id.of_string_exn "si_op_cli_1")
          ~quantity:3 ~current_period_start_s:now_s
          ~current_period_end_s:period_end_s ~latest_invoice_id:inv_id ()
      in
      Camavel_http.Response.json Camavel_http.Status.ok
        (`Assoc [ ("object", `String "list"); ("data", `List [ sub_json ]) ])
    else if String.equal path "/v1/invoices" then
      let inv_json =
        Fake_stripe.invoice_json ~id:inv_id ~customer_id:cus_id
          ~subscription_id:sub_id ~livemode:false ~number:"INV-OP-001"
          ~status:"paid" ~subtotal_minor:8700L ~tax_minor:870L
          ~hosted_invoice_url:"https://invoice.stripe.com/i/op1"
          ~paid_at_s:now_s ~created_s:now_s ()
      in
      Camavel_http.Response.json Camavel_http.Status.ok
        (`Assoc [ ("object", `String "list"); ("data", `List [ inv_json ]) ])
    else
      Camavel_http.Response.json Camavel_http.Status.not_found
        (`Assoc
           [
             ( "error",
               `Assoc
                 [
                   ("type", `String "invalid_request_error");
                   ("message", `String ("Unknown path: " ^ path));
                 ] );
           ])
  in
  let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  Eio.Fiber.fork ~sw (fun () ->
      Camavel_http.Server.serve_socket ~sw ~clock
        ~config:Camavel_http.Server.Config.default ~socket:sock ~stop:stop_p
        ~on_ready:(fun () -> Eio.Promise.resolve ready_r ())
        handler);
  Eio.Promise.await ready_p;
  let api_base = Printf.sprintf "http://127.0.0.1:%d" port in
  let stop () = Eio.Promise.resolve stop_r () in
  (api_base, stop)

let run_e2e ~sw ~stdenv ~pool ~database_url =
  Mirage_crypto_rng_unix.use_default ();
  Starter_test_support.Factories.reset_sequences ();
  let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let now =
    match Ptime.of_float_s (Eio.Time.now clock) with
    | Some t -> t
    | None -> Ptime.epoch
  in
  let user =
    Starter_test_support.Factories.User_factory.create ~verified:true
      ~email:"facture-operator@example.test" pool
  in
  let owner = Facture.Billable.user user.id in
  let owner_arg = "user:" ^ Camavel_shared.Ids.User_id.to_string user.id in
  let cus_id = Facture.Ids.Customer_id.of_string_exn "cus_operator_e2e_1" in
  let sub_id = Facture.Ids.Subscription_id.of_string_exn "sub_operator_e2e_1" in
  let inv_id = Facture.Ids.Invoice_id.of_string_exn "in_operator_e2e_1" in
  let test_sk = "sk_test_operator_secret_never_leak_98765" in
  let live_sk = "sk_live_operator_secret_never_leak_12345" in
  let whsec = "whsec_operator_secret_never_leak_54321" in
  let all_secrets = [ test_sk; live_sk; whsec ] in

  (* Seed active customer + webhook events + expired unpaid checkout + paid checkout *)
  let old_wh_ts =
    Option.get (Ptime.sub_span now (Ptime.Span.of_int_s (120 * 86_400)))
  in
  let old_cs_ts =
    Option.get (Ptime.sub_span now (Ptime.Span.of_int_s (45 * 86_400)))
  in
  let paid_cs_id =
    Facture.Ids.Checkout_session_id.of_string_exn "cs_test_paid_keep"
  in
  ignore
    (Result.get_ok
       (Camavel_db.Tx.transaction pool (fun tx ->
            let cust =
              Result.get_ok
                (Facture.Store.upsert_customer tx
                   ~id:(Camavel.Uuid_v7.generate_string ~clock ())
                   ~owner ~stripe_customer_id:cus_id ~livemode:false ~now ())
            in
            (* Recent processed + recent ignored + old processed + old failed *)
            (match
               Facture.Store.record_webhook_event tx
                 ~stripe_event_id:
                   (Facture.Ids.Event_id.of_string_exn "evt_op_recent_ok")
                 ~event_type:"invoice.paid" ~livemode:false
                 ~stripe_created_at:now ~received_at:now ()
             with
            | `Recorded e ->
                Facture.Store.mark_webhook_processed tx ~id:e.id ~now
            | `Duplicate _ -> ());
            (match
               Facture.Store.record_webhook_event tx
                 ~stripe_event_id:
                   (Facture.Ids.Event_id.of_string_exn "evt_op_recent_ign")
                 ~event_type:"ping.ignored" ~livemode:false
                 ~stripe_created_at:now ~received_at:now ()
             with
            | `Recorded e -> Facture.Store.mark_webhook_ignored tx ~id:e.id ~now
            | `Duplicate _ -> ());
            (match
               Facture.Store.record_webhook_event tx
                 ~stripe_event_id:
                   (Facture.Ids.Event_id.of_string_exn "evt_op_old_proc")
                 ~event_type:"invoice.paid" ~livemode:false
                 ~stripe_created_at:old_wh_ts ~received_at:old_wh_ts ()
             with
            | `Recorded e ->
                Facture.Store.mark_webhook_processed tx ~id:e.id ~now:old_wh_ts
            | `Duplicate _ -> ());
            (match
               Facture.Store.record_webhook_event tx
                 ~stripe_event_id:
                   (Facture.Ids.Event_id.of_string_exn "evt_op_old_fail")
                 ~event_type:"invoice.paid" ~livemode:false
                 ~stripe_created_at:old_wh_ts ~received_at:old_wh_ts ()
             with
            | `Recorded e ->
                Facture.Store.mark_webhook_failed tx ~id:e.id
                  ~failure_code:"timeout" ~now:old_wh_ts
            | `Duplicate _ -> ());
            (* Old expired unpaid checkout (prunable) *)
            ignore
              (Facture.Store.reserve_checkout tx
                 ~id:(Camavel.Uuid_v7.generate_string ~clock ())
                 ~customer_id:cust.id ~user_id:user.id
                 ~mode:Facture.Store.Subscription
                 ~idempotency_key:
                   (Facture.Ids.Idempotency_key.of_string_exn
                      "idem_op_old_unpaid")
                 ~expires_at:old_cs_ts ~now:old_cs_ts ());
            (* Old completed PAID checkout (MUST be preserved!) *)
            let paid_row =
              Facture.Store.reserve_checkout tx
                ~id:(Camavel.Uuid_v7.generate_string ~clock ())
                ~customer_id:cust.id ~user_id:user.id
                ~mode:Facture.Store.Payment
                ~idempotency_key:
                  (Facture.Ids.Idempotency_key.of_string_exn "idem_op_old_paid")
                ~expires_at:old_cs_ts ~now:old_cs_ts ()
            in
            ignore
              (Facture.Store.mark_checkout_completed tx ~id:paid_row.id
                 ~stripe_session_id:paid_cs_id
                 ~payment_status:Facture.Store.Paid ~now:old_cs_ts ());
            Ok ())));

  (* 1. config:check --env production --json (pass with live key, fail with test key) *)
  let code, out, err =
    run_cli ~database_url
      ~extra_env:
        [ ("STRIPE_SECRET_KEY", live_sk); ("STRIPE_WEBHOOK_SECRET", whsec) ]
      [ "config:check"; "--env"; "production"; "--json" ]
  in
  assert_no_secrets ~secrets:all_secrets out err;
  Alcotest.(check int) "config:check live prod exit 0" 0 code;
  let env_json = parse_stdout out in
  Alcotest.(check int) "schemaVersion 1" 1 (json_int env_json "schemaVersion");
  Alcotest.(check bool) "config:check ok" true (json_bool env_json "ok");
  Alcotest.(check string)
    "config:check command" "config:check"
    (json_string env_json "command");

  let fail_code, fail_out, fail_err =
    run_cli ~database_url
      ~extra_env:
        [ ("STRIPE_SECRET_KEY", test_sk); ("STRIPE_WEBHOOK_SECRET", whsec) ]
      [ "config:check"; "--env"; "production"; "--json" ]
  in
  assert_no_secrets ~secrets:all_secrets fail_out fail_err;
  Alcotest.(check int) "config:check test key in prod exit 1" 1 fail_code;
  Alcotest.(check bool)
    "config:check fail ok=false" false
    (json_bool (parse_stdout fail_out) "ok");

  (* 2. customer:reconcile against local loopback mock Stripe HTTP server *)
  let api_base, stop_mock =
    start_mock_stripe_server ~sw ~stdenv ~cus_id ~sub_id ~inv_id
      ~expected_auth:test_sk
  in
  Fun.protect ~finally:stop_mock (fun () ->
      let rec_code, rec_out, rec_err =
        run_cli ~database_url
          ~extra_env:
            [ ("STRIPE_SECRET_KEY", test_sk); ("STRIPE_WEBHOOK_SECRET", whsec) ]
          [
            "customer:reconcile";
            "--owner";
            owner_arg;
            "--api-base";
            api_base;
            "--env";
            "test";
            "--json";
          ]
      in
      assert_no_secrets ~secrets:all_secrets rec_out rec_err;
      Alcotest.(check int) "customer:reconcile exit 0" 0 rec_code;
      Alcotest.(check string) "customer:reconcile empty stderr" "" rec_err;
      let rec_json = parse_stdout rec_out in
      Alcotest.(check bool) "reconcile ok" true (json_bool rec_json "ok");
      let data = json_member rec_json "data" in
      Alcotest.(check string)
        "reconciled cus_" "cus_operator_e2e_1"
        (json_string data "stripeCustomerId");
      Alcotest.(check int)
        "subscriptionsUpdated" 1
        (json_int data "subscriptionsUpdated");
      Alcotest.(check int) "itemsSynced" 1 (json_int data "itemsSynced");
      Alcotest.(check int) "invoicesSynced" 1 (json_int data "invoicesSynced");
      Alcotest.(check string)
        "activeStatus" "active"
        (json_string data "activeStatus");

      (* Verify DB rows were actually persisted by the installed CLI *)
      let sub_stored =
        Option.get (Facture.Store.find_subscription_by_stripe_id pool sub_id)
      in
      Alcotest.(check int)
        "synced subscription item count" 1
        (List.length sub_stored.items);
      let inv_stored =
        Option.get (Facture.Store.find_invoice_by_stripe_id pool inv_id)
      in
      Alcotest.(check int64)
        "synced invoice tax_minor" 870L inv_stored.tax_minor;
      let cust_stored =
        Option.get (Facture.Store.find_customer_by_owner pool owner)
      in
      Alcotest.(check (option string))
        "synced pm_last4" (Some "4242") cust_stored.pm_last4;

      (* Upstream auth error must NEVER echo STRIPE_SECRET_KEY *)
      let bad_auth_code, bad_auth_out, bad_auth_err =
        run_cli ~database_url
          ~extra_env:
            [
              ("STRIPE_SECRET_KEY", "sk_test_wrong_key_for_redaction_check");
              ("STRIPE_WEBHOOK_SECRET", whsec);
            ]
          [
            "customer:reconcile";
            "--stripe-customer";
            "cus_operator_e2e_1";
            "--api-base";
            api_base;
            "--env";
            "test";
            "--json";
          ]
      in
      assert_no_secrets
        ~secrets:("sk_test_wrong_key_for_redaction_check" :: all_secrets)
        bad_auth_out bad_auth_err;
      Alcotest.(check int) "upstream 401 exit 4" 4 bad_auth_code;

      (* Omitting --env / APP_ENV defaults to production and rejects sk_test_ *)
      let prod_default_code, prod_default_out, prod_default_err =
        run_cli ~database_url ~include_app_env:false
          ~extra_env:
            [ ("STRIPE_SECRET_KEY", test_sk); ("STRIPE_WEBHOOK_SECRET", whsec) ]
          [
            "customer:reconcile";
            "--stripe-customer";
            "cus_operator_e2e_1";
            "--api-base";
            api_base;
            "--json";
          ]
      in
      assert_no_secrets ~secrets:all_secrets prod_default_out prod_default_err;
      Alcotest.(check bool)
        "customer:reconcile defaults to production and rejects sk_test_" true
        (prod_default_code <> 0);

      (* HTTPS api_base wires optional TLS transport when built with tls-eio/ca-certs
         (attempting TLS instead of Https_not_configured), or returns a clear
         actionable error in minimal switches without TLS depopts. *)
      let https_api_base =
        if String.starts_with ~prefix:"http://" api_base then
          "https://" ^ String.sub api_base 7 (String.length api_base - 7)
        else api_base
      in
      let https_code, https_out, https_err =
        run_cli ~database_url
          ~extra_env:
            [ ("STRIPE_SECRET_KEY", live_sk); ("STRIPE_WEBHOOK_SECRET", whsec) ]
          [
            "customer:reconcile";
            "--stripe-customer";
            "cus_operator_e2e_1";
            "--api-base";
            https_api_base;
            "--env";
            "production";
            "--json";
          ]
      in
      assert_no_secrets ~secrets:all_secrets https_out https_err;
      let https_json = parse_stdout https_out in
      Alcotest.(check bool)
        "https reconcile ok=false" false
        (json_bool https_json "ok");
      Alcotest.(check bool)
        "https customer:reconcile must not fail with raw Https_not_configured"
        false
        (contains ~haystack:https_out ~needle:"Https_not_configured"
        || contains ~haystack:https_out ~needle:"HTTPS is not configured");
      let first_error_code =
        match json_member https_json "errors" with
        | `List ((`Assoc _ as first) :: _) -> json_string first "code"
        | _ -> Alcotest.fail ("expected errors array in CLI JSON: " ^ https_out)
      in
      match first_error_code with
      | "stripe_api_error" ->
          Alcotest.(check int) "https TLS transport error exit 4" 4 https_code
      | "https_tls_unavailable" ->
          Alcotest.(check int)
            "minimal switch actionable TLS error exit 3" 3 https_code;
          Alcotest.(check bool)
            "actionable error mentions tls-eio and ca-certs" true
            (contains ~haystack:https_out ~needle:"tls-eio"
            && contains ~haystack:https_out ~needle:"ca-certs")
      | other ->
          Alcotest.fail
            ("unexpected https reconcile error code: " ^ other ^ " in "
           ^ https_out));

  (* 3. webhook:status --queue billing --json *)
  let ws_code, ws_out, ws_err =
    run_cli ~database_url [ "webhook:status"; "--queue"; "billing"; "--json" ]
  in
  assert_no_secrets ~secrets:all_secrets ws_out ws_err;
  Alcotest.(check int) "webhook:status exit 0" 0 ws_code;
  let ws_data = json_member (parse_stdout ws_out) "data" in
  Alcotest.(check string) "queue" "billing" (json_string ws_data "queue");
  Alcotest.(check int) "processed24h" 1 (json_int ws_data "processed24h");
  Alcotest.(check int) "ignored24h" 1 (json_int ws_data "ignored24h");
  Alcotest.(check string)
    "rawPayloadStorage" "disabled_pii_minimized"
    (json_string ws_data "rawPayloadStorage");

  (* 4. prune --dry-run followed by real prune *)
  let dry_code, dry_out, dry_err =
    run_cli ~database_url
      [
        "prune";
        "--webhook-days";
        "90";
        "--checkout-days";
        "30";
        "--dry-run";
        "--json";
      ]
  in
  assert_no_secrets ~secrets:all_secrets dry_out dry_err;
  Alcotest.(check int) "prune --dry-run exit 0" 0 dry_code;
  let dry_data = json_member (parse_stdout dry_out) "data" in
  Alcotest.(check bool) "dryRun true" true (json_bool dry_data "dryRun");
  Alcotest.(check int)
    "eligibleWebhookEvents" 1
    (json_int dry_data "eligibleWebhookEvents");
  Alcotest.(check int)
    "eligibleExpiredCheckouts" 1
    (json_int dry_data "eligibleExpiredCheckouts");
  Alcotest.(check bool)
    "preservedPaidHistory" true
    (json_bool dry_data "preservedPaidHistory");

  let prune_code, prune_out, prune_err =
    run_cli ~database_url
      [ "prune"; "--webhook-days"; "90"; "--checkout-days"; "30"; "--json" ]
  in
  assert_no_secrets ~secrets:all_secrets prune_out prune_err;
  Alcotest.(check int) "prune real exit 0" 0 prune_code;
  let prune_data = json_member (parse_stdout prune_out) "data" in
  Alcotest.(check int)
    "prunedWebhookEvents" 1
    (json_int prune_data "prunedWebhookEvents");
  Alcotest.(check int)
    "prunedExpiredCheckouts" 1
    (json_int prune_data "prunedExpiredCheckouts");
  Alcotest.(check bool)
    "paid checkout preserved after CLI prune" true
    (Option.is_some (Facture.Store.find_checkout_by_stripe_id pool paid_cs_id));
  Alcotest.(check bool)
    "failed webhook preserved after CLI prune" true
    (Option.is_some
       (Facture.Store.find_webhook_event_by_stripe_id pool
          (Facture.Ids.Event_id.of_string_exn "evt_op_old_fail")));

  (* 5. privacy:unlink --owner user:<uuid> --json *)
  let unl_code, unl_out, unl_err =
    run_cli ~database_url [ "privacy:unlink"; "--owner"; owner_arg; "--json" ]
  in
  assert_no_secrets ~secrets:all_secrets unl_out unl_err;
  Alcotest.(check int) "privacy:unlink exit 0" 0 unl_code;
  let unl_data = json_member (parse_stdout unl_out) "data" in
  Alcotest.(check bool) "unlinked true" true (json_bool unl_data "unlinked");
  Alcotest.(check bool)
    "customer anonymized in DB" true
    (Option.is_none (Facture.Store.find_customer_by_owner pool owner));
  Alcotest.(check bool)
    "statutory invoice preserved after privacy:unlink" true
    (Option.is_some (Facture.Store.find_invoice_by_stripe_id pool inv_id));
  (* Idempotent repeat *)
  let unl2_code, unl2_out, _ =
    run_cli ~database_url [ "privacy:unlink"; "--owner"; owner_arg; "--json" ]
  in
  Alcotest.(check int) "privacy:unlink repeat exit 0" 0 unl2_code;
  Alcotest.(check bool)
    "repeat unlinked false" false
    (json_bool (json_member (parse_stdout unl2_out) "data") "unlinked");

  (* 6. Secret-leak negative tests on invalid CLI arguments *)
  List.iter
    (fun args ->
      let bad_code, bad_out, bad_err = run_cli ~database_url args in
      Alcotest.(check bool)
        "invalid invocation exits non-zero" true (bad_code <> 0);
      assert_no_secrets ~secrets:all_secrets bad_out bad_err)
    [
      [ "prune"; "--webhook-days"; test_sk; "--json" ];
      [ "privacy:unlink"; "--owner"; live_sk; "--json" ];
      [ "webhook:status"; "--database-url"; whsec; "--json" ];
      [ "customer:reconcile"; "--stripe-customer"; live_sk; "--json" ];
      [
        "config:check";
        "--env";
        "production";
        "--api-base";
        "https://" ^ live_sk ^ "@api.stripe.com?secret=" ^ whsec;
        "--json";
      ];
    ]

let run_fixture pool uri =
  Harness.run_eio @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  run_e2e ~sw ~stdenv ~pool ~database_url:(Uri.to_string uri)

let () =
  let argv = [| Sys.argv.(0) |] in
  Alcotest.run ~argv "test_facture_operator"
    [
      ( "end_to_end",
        [
          Alcotest.test_case "installed camavel-facture CLI on SQLite 3" `Quick
            (fun () ->
              Db_harness.with_sqlite_pool
                ~migrations_dir:combined_migrations_dir run_fixture);
          Alcotest.test_case "installed camavel-facture CLI on PostgreSQL 16"
            `Quick (fun () ->
              Db_harness.skip_unless_postgres ();
              Db_harness.with_postgres_pool
                ~migrations_dir:combined_migrations_dir
                ~isolation:Db_harness.Disposable_database run_fixture);
        ] );
    ]
