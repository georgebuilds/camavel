(* MIT License. Unit tests for Camavel_facture domain types and Stripe.Config. *)

open Camavel_facture

let ptime_of_float f =
  match Ptime.of_float_s f with Some t -> t | None -> assert false

let secret s = Result.get_ok (Camavel.Secret.of_nonempty_token s)

let test_branded_ids () =
  Alcotest.(check bool)
    "valid cus_" true
    (Result.is_ok (Ids.Customer_id.of_string "cus_12345"));
  Alcotest.(check bool)
    "reject wrong prefix for cus_" true
    (Result.is_error (Ids.Customer_id.of_string "sub_12345"));
  Alcotest.(check bool)
    "reject bare prefix" true
    (Result.is_error (Ids.Customer_id.of_string "cus_"));
  Alcotest.(check bool)
    "price_ accepted" true
    (Result.is_ok (Ids.Price_id.of_string "price_team_monthly"));
  Alcotest.(check bool)
    "legacy plan_ accepted" true
    (Result.is_ok (Ids.Price_id.of_string "plan_legacy_1"));
  Alcotest.(check bool)
    "reject invalid price prefix" true
    (Result.is_error (Ids.Price_id.of_string "prod_123"));
  Alcotest.(check bool)
    "reject whitespace in id" true
    (Result.is_error (Ids.Event_id.of_string "evt_bad id"));
  Alcotest.(check bool)
    "reject ? in stripe id" true
    (Result.is_error (Ids.Customer_id.of_string "cus_abc?expand=1"));
  Alcotest.(check bool)
    "reject # in stripe id" true
    (Result.is_error (Ids.Subscription_id.of_string "sub_abc#frag"));
  Alcotest.(check bool)
    "reject % in stripe id" true
    (Result.is_error (Ids.Checkout_session_id.of_string "cs_abc%2fdef"));
  Alcotest.(check bool)
    "reject / in stripe id" true
    (Result.is_error (Ids.Invoice_id.of_string "in_abc/def"));
  Alcotest.(check bool)
    "valid bps_" true
    (Result.is_ok (Ids.Portal_session_id.of_string "bps_test_1234"));
  Alcotest.(check bool)
    "reject wrong prefix for bps_" true
    (Result.is_error (Ids.Portal_session_id.of_string "bpc_test_1234"));
  Alcotest.(check bool)
    "valid bpc_" true
    (Result.is_ok (Ids.Portal_configuration_id.of_string "bpc_live_5678"));
  Alcotest.(check bool)
    "reject wrong prefix for bpc_" true
    (Result.is_error (Ids.Portal_configuration_id.of_string "bps_live_5678"));
  Alcotest.(check bool)
    "valid txi_" true
    (Result.is_ok (Ids.Tax_id_id.of_string "txi_123456"));
  Alcotest.(check bool)
    "reject wrong prefix for txi_" true
    (Result.is_error (Ids.Tax_id_id.of_string "cus_123456"));
  Alcotest.(check bool)
    "reject slash in txi_" true
    (Result.is_error (Ids.Tax_id_id.of_string "txi_abc/def"))

let test_money_and_currency () =
  let usd = Money.Currency.of_string_exn "USD" in
  Alcotest.(check string)
    "normalized lowercase" "usd"
    (Money.Currency.to_string usd);
  Alcotest.(check bool)
    "reject bad currency" true
    (Result.is_error (Money.Currency.of_string "us"));
  let a = Money.usd_cents 2900L in
  let b = Money.usd_cents 150L in
  let sum = Result.get_ok (Money.add a b) in
  Alcotest.(check int64) "usd addition" 3050L (Money.amount_minor sum);
  Alcotest.(check string) "usd format" "$29.00 USD" (Money.format_display a);
  let eur = Money.make ~amount_minor:1000L ~currency:Money.Currency.eur in
  (match Money.add a eur with
  | Error (`Currency_mismatch _) -> ()
  | _ -> Alcotest.fail "expected cross-currency addition to fail");
  let max_usd = Money.usd_cents Int64.max_int in
  (match Money.add max_usd (Money.usd_cents 1L) with
  | Error `Overflow -> ()
  | _ -> Alcotest.fail "expected int64 overflow detection");
  let jpy = Money.make ~amount_minor:500L ~currency:Money.Currency.jpy in
  Alcotest.(check string)
    "jpy zero-decimal format" "500 JPY" (Money.format_display jpy);
  Alcotest.(check string)
    "eur format does not duplicate prefix" "10.00 EUR"
    (Money.format_display eur);
  let gbp = Money.make ~amount_minor:2550L ~currency:Money.Currency.gbp in
  Alcotest.(check string)
    "gbp format consistent" "25.50 GBP" (Money.format_display gbp);
  let min_usd = Money.usd_cents Int64.min_int in
  Alcotest.(check string)
    "Int64.min_int usd exact" "-$92233720368547758.08 USD"
    (Money.format_display min_usd);
  let min_jpy =
    Money.make ~amount_minor:Int64.min_int ~currency:Money.Currency.jpy
  in
  Alcotest.(check string)
    "Int64.min_int jpy exact" "-9223372036854775808 JPY"
    (Money.format_display min_jpy)

let test_billable_owners () =
  let uid =
    Result.get_ok
      (Camavel_shared.Ids.User_id.of_string
         "0194e7c2-5b1a-7c3e-9d40-6f2a8b1c4e90")
  in
  let u = Billable.user uid in
  Alcotest.(check string) "user kind" "user" (Billable.owner_kind u);
  Alcotest.(check bool)
    "user_id present" true
    (Option.is_some (Billable.user_id_opt u));
  let org = Billable.org_exn "acme-workspace" in
  Alcotest.(check string)
    "org default kind" "organization" (Billable.owner_kind org);
  Alcotest.(check bool)
    "org has no user_id" true
    (Option.is_none (Billable.user_id_opt org));
  Alcotest.(check bool)
    "org kind cannot collide with user" true
    (Result.is_error (Billable.org ~kind:"user" "123"));
  let roundtrip =
    Result.get_ok
      (Billable.of_columns ~owner_kind:(Billable.owner_kind org)
         ~owner_id:(Billable.owner_id org))
  in
  Alcotest.(check bool)
    "org column roundtrip" true
    (Billable.equal org roundtrip)

let test_subscription_predicates () =
  let t0 = ptime_of_float 1_800_000_000.0 in
  let t_future = ptime_of_float 1_800_100_000.0 in
  let t_past = ptime_of_float 1_799_900_000.0 in
  let price = Ids.Price_id.of_string_exn "price_pro_monthly" in
  let base_sub : Subscription.t =
    {
      id = "sub-row-1";
      customer_id = "cust-row-1";
      subscription_name = Subscription.default_name;
      stripe_subscription_id = Ids.Subscription_id.of_string_exn "sub_1";
      stripe_status = Subscription.Active;
      primary_price_id = Some price;
      quantity = Some 3;
      currency = Money.Currency.usd;
      trial_ends_at = None;
      current_period_start = Some t_past;
      current_period_end = Some t_future;
      cancel_at_period_end = false;
      ends_at = None;
      canceled_at = None;
      latest_invoice_id = None;
      stripe_synced_at = t0;
      created_at = t_past;
      updated_at = t0;
      items = [];
    }
  in
  Alcotest.(check bool)
    "active valid" true
    (Subscription.valid ~now:t0 base_sub);
  Alcotest.(check bool)
    "has_price matches" true
    (Subscription.has_price price base_sub);
  let grace =
    { base_sub with cancel_at_period_end = true; ends_at = Some t_future }
  in
  Alcotest.(check bool)
    "on_grace_period true" true
    (Subscription.on_grace_period ~now:t0 grace);
  Alcotest.(check bool)
    "valid with allow_grace=true" true
    (Subscription.valid ~allow_grace:true ~now:t0 grace);
  Alcotest.(check bool)
    "invalid with allow_grace=false" false
    (Subscription.valid ~allow_grace:false ~now:t0 grace);
  Alcotest.(check bool)
    "grace expired at cutoff" false
    (Subscription.valid ~allow_grace:true ~now:t_future grace);
  Alcotest.(check bool)
    "can_resume true before cutoff" true
    (Subscription.can_resume ~now:t0 grace);
  Alcotest.(check bool)
    "can_resume false at exact cutoff" false
    (Subscription.can_resume ~now:t_future grace);
  Alcotest.(check bool)
    "has_ended true at exact cutoff" true
    (Subscription.has_ended ~now:t_future grace);
  Alcotest.(check int)
    "total_licensed_quantity fallback" 3
    (Subscription.total_licensed_quantity base_sub);
  Alcotest.(check (option int))
    "quantity_for_price fallback" (Some 3)
    (Subscription.quantity_for_price price base_sub);
  let trialing =
    {
      base_sub with
      stripe_status = Subscription.Trialing;
      trial_ends_at = Some t_future;
    }
  in
  Alcotest.(check bool)
    "trialing valid" true
    (Subscription.valid ~now:t0 trialing);
  let past_due = { base_sub with stripe_status = Subscription.Past_due } in
  Alcotest.(check bool)
    "past_due denied by default" false
    (Subscription.valid ~now:t0 past_due);
  Alcotest.(check bool)
    "past_due allowed when opted in" true
    (Subscription.valid ~allow_past_due:true ~now:t0 past_due);
  let past_due_canceling =
    { past_due with cancel_at_period_end = true; ends_at = Some t_future }
  in
  Alcotest.(check bool)
    "past_due with future ends_at has_ended is false" false
    (Subscription.has_ended ~now:t0 past_due_canceling);
  Alcotest.(check bool)
    "past_due at ends_at cutoff has_ended is true" true
    (Subscription.has_ended ~now:t_future past_due_canceling);
  let paused_canceling =
    {
      base_sub with
      stripe_status = Subscription.Paused;
      cancel_at_period_end = true;
      ends_at = Some t_future;
    }
  in
  Alcotest.(check bool)
    "paused with future ends_at has_ended is false" false
    (Subscription.has_ended ~now:t0 paused_canceling);
  Alcotest.(check bool)
    "paused at ends_at cutoff has_ended is true" true
    (Subscription.has_ended ~now:t_future paused_canceling);
  let incomplete = { base_sub with stripe_status = Subscription.Incomplete } in
  Alcotest.(check bool)
    "incomplete denied" false
    (Subscription.valid ~now:t0 incomplete)

let test_stripe_config_guardrails_and_redaction () =
  let test_sk = secret "sk_test_super_secret_token_value" in
  let live_sk = secret "sk_live_super_secret_token_value" in
  let bad_sk = secret "pk_live_not_a_secret_key" in
  let whsec = secret "whsec_super_secret_webhook_signing_key" in
  Alcotest.(check bool)
    "reject non-secret key prefix" true
    (Stripe.Config.make ~secret_key:bad_sk ~webhook_secret:whsec ()
    = Error Stripe.Config.Invalid_secret_key_prefix);
  Alcotest.(check bool)
    "reject test key in production" true
    (Stripe.Config.make ~secret_key:test_sk ~webhook_secret:whsec
       ~environment:Stripe.Config.Production ()
    = Error Stripe.Config.Test_key_forbidden_in_production);
  Alcotest.(check bool)
    "reject disabled webhook verification in production" true
    (Stripe.Config.make ~secret_key:live_sk ~webhook_secret:whsec
       ~environment:Stripe.Config.Production
       ~disable_webhook_signature_verification:true ()
    = Error Stripe.Config.Webhook_verification_disabled_in_production);
  Alcotest.(check bool)
    "reject Inline_in_request in production" true
    (Stripe.Config.make ~secret_key:live_sk ~webhook_secret:whsec
       ~environment:Stripe.Config.Production
       ~execution_mode:Stripe.Config.Inline_in_request ()
    = Error Stripe.Config.Inline_execution_forbidden_in_production);
  Alcotest.(check bool)
    "reject http:// api_base in production" true
    (Stripe.Config.make ~secret_key:live_sk ~webhook_secret:whsec
       ~environment:Stripe.Config.Production ~api_base:"http://api.stripe.com"
       ()
    = Error (Stripe.Config.Invalid_api_base "http://api.stripe.com"));
  Alcotest.(check bool)
    "allow http:// api_base in development" true
    (Result.is_ok
       (Stripe.Config.make ~secret_key:test_sk ~webhook_secret:whsec
          ~environment:Stripe.Config.Development
          ~api_base:"http://127.0.0.1:12111" ()));
  let live_cfg =
    Result.get_ok
      (Stripe.Config.make ~secret_key:live_sk ~webhook_secret:whsec
         ~environment:Stripe.Config.Production ())
  in
  Alcotest.(check string)
    "pinned Stripe-Version" "2026-09-30.endive"
    (Stripe.Config.api_version live_cfg);
  Alcotest.(check bool)
    "livemode true for sk_live_" true
    (Stripe.Config.livemode live_cfg);
  let rendered = Format.asprintf "%a" Stripe.Config.pp live_cfg in
  let contains needle haystack =
    let nlen = String.length needle and hlen = String.length haystack in
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0
  in
  Alcotest.(check bool)
    "pp redacts secret_key" false
    (contains "sk_live_super_secret_token_value" rendered);
  Alcotest.(check bool)
    "pp redacts webhook_secret" false
    (contains "whsec_super_secret_webhook_signing_key" rendered);
  Alcotest.(check bool)
    "pp shows <REDACTED>" true
    (contains "<REDACTED>" rendered);
  Alcotest.(check bool)
    "Reconcile.current_event_id returns None outside Eio" true
    (Option.is_none (Stripe.Reconcile.current_event_id ()));
  let check_api_base_redacted ~label ~api_base ~forbidden =
    match
      Stripe.Config.make ~secret_key:live_sk ~webhook_secret:whsec ~api_base
        ~environment:Stripe.Config.Production ()
    with
    | Ok _ -> Alcotest.fail ("Expected Invalid_api_base for " ^ label)
    | Error err ->
        let msg = Stripe.Config.error_to_string err in
        List.iter
          (fun secret_part ->
            Alcotest.(check bool)
              (Printf.sprintf "%s omits %s" label secret_part)
              false (contains secret_part msg))
          forbidden
  in
  check_api_base_redacted ~label:"userinfo+query+path"
    ~api_base:
      "https://user:secret_pass_token@api.stripe.com/secret_path?key=secret_query#frag_secret"
    ~forbidden:
      [ "secret_pass_token"; "secret_path"; "secret_query"; "frag_secret" ];
  check_api_base_redacted ~label:"control-char-before-at"
    ~api_base:"https://sk_live_secret\n@api.stripe.com"
    ~forbidden:[ "sk_live_secret" ];
  check_api_base_redacted ~label:"whitespace-userinfo"
    ~api_base:"http://user:secret pass@api.stripe.com"
    ~forbidden:[ "secret"; "pass" ];
  check_api_base_redacted ~label:"bare-secret"
    ~api_base:"sk_live_bare_secret_token"
    ~forbidden:[ "sk_live_bare_secret_token" ]

let () =
  Alcotest.run "camavel_facture_domain"
    [
      ( "domain",
        [
          Alcotest.test_case "branded IDs" `Quick test_branded_ids;
          Alcotest.test_case "money and currency" `Quick test_money_and_currency;
          Alcotest.test_case "dual billable owners" `Quick test_billable_owners;
          Alcotest.test_case "subscription predicates" `Quick
            test_subscription_predicates;
          Alcotest.test_case "Stripe.Config guardrails and redaction" `Quick
            test_stripe_config_guardrails_and_redaction;
        ] );
    ]
