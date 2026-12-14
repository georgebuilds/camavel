(* MIT License. Standalone operator CLI for Camavel Facture.
   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel Holdings Inc. *)

module Ids = Camavel_facture.Ids
module Billable = Camavel_facture.Billable
module Subscription = Camavel_facture.Subscription
module Store = Camavel_facture.Store
module Privacy = Camavel_facture.Privacy
module Prune = Camavel_facture.Prune
module Stripe = Camavel_facture.Stripe

type response = {
  status : int;
  command : string;
  data : Yojson.Safe.t;
  errors : Yojson.Safe.t list;
  output : string;
}

let success ~command ~data ~output =
  { status = 0; command; data; errors = []; output }

let response_json result =
  `Assoc
    [
      ("schemaVersion", `Int 1);
      ("ok", `Bool (result.status = 0));
      ("command", `String result.command);
      ("data", result.data);
      ("errors", `List result.errors);
    ]

let rfc3339 = Ptime.to_rfc3339 ~tz_offset_s:0

(* Scrub any Stripe secret key, restricted key, webhook secret, or Bearer token
   pattern in addition to explicit Camavel.Secret.t redaction so credentials
   never enter stdout or stderr under any failure path. *)
let is_token_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' | '.' | '=' | '+' | '/' ->
      true
  | _ -> false

let scrub_prefix_tokens ~prefix text =
  let plen = String.length prefix in
  let tlen = String.length text in
  if plen = 0 || tlen < plen then text
  else
    let buf = Buffer.create tlen in
    let i = ref 0 in
    while !i < tlen do
      if !i + plen <= tlen && String.sub text !i plen = prefix then (
        Buffer.add_string buf Camavel.Secret.redacted;
        let j = ref (!i + plen) in
        while !j < tlen && is_token_char text.[!j] do
          incr j
        done;
        i := !j)
      else (
        Buffer.add_char buf text.[!i];
        incr i)
    done;
    Buffer.contents buf

let scrub_bearer text =
  let lower = String.lowercase_ascii text in
  let prefix = "bearer " in
  let plen = String.length prefix in
  let tlen = String.length text in
  if tlen < plen then text
  else
    let buf = Buffer.create tlen in
    let i = ref 0 in
    while !i < tlen do
      if !i + plen <= tlen && String.sub lower !i plen = prefix then (
        Buffer.add_string buf "Bearer ";
        Buffer.add_string buf Camavel.Secret.redacted;
        let j = ref (!i + plen) in
        while !j < tlen && text.[!j] = ' ' do
          incr j
        done;
        while !j < tlen && is_token_char text.[!j] do
          incr j
        done;
        i := !j)
      else (
        Buffer.add_char buf text.[!i];
        incr i)
    done;
    Buffer.contents buf

let scrub_secrets ?(secrets = []) text =
  let text =
    if secrets = [] then text else Camavel_http.Client.redact ~secrets text
  in
  text
  |> scrub_prefix_tokens ~prefix:"sk_live_"
  |> scrub_prefix_tokens ~prefix:"sk_test_"
  |> scrub_prefix_tokens ~prefix:"rk_live_"
  |> scrub_prefix_tokens ~prefix:"rk_test_"
  |> scrub_prefix_tokens ~prefix:"whsec_"
  |> scrub_bearer

let command_error ?(secrets = []) ~command ~status ~code message =
  let safe_msg = scrub_secrets ~secrets message in
  let item =
    `Assoc
      [
        ("code", `String code); ("message", `String safe_msg); ("details", `Null);
      ]
  in
  { status; command; data = `Null; errors = [ item ]; output = safe_msg }

let invalid_usage ?(secrets = []) ~command message =
  command_error ~secrets ~command ~status:2 ~code:"invalid_argument" message

let runtime_error ?(secrets = []) ~command message =
  command_error ~secrets ~command ~status:4 ~code:"runtime_error" message

let dotenv_pairs () =
  try
    let contents = In_channel.with_open_bin ".env" In_channel.input_all in
    match Camavel.Dotenv.parse_string contents with
    | Ok pairs -> pairs
    | Error _ -> []
  with Sys_error _ -> []

let env_or_dotenv key =
  match Sys.getenv_opt key with
  | Some raw when String.length (String.trim raw) > 0 -> Some (String.trim raw)
  | _ -> (
      match List.assoc_opt key (dotenv_pairs ()) with
      | Some raw when String.length (String.trim raw) > 0 ->
          Some (String.trim raw)
      | _ -> None)

let env_secrets () =
  [ "STRIPE_SECRET_KEY"; "STRIPE_WEBHOOK_SECRET"; "DATABASE_URL" ]
  |> List.filter_map (fun k ->
      Option.bind (env_or_dotenv k) (fun raw ->
          Result.to_option (Camavel.Secret.of_nonempty_token raw)))

let resolve_database_url ~command raw_opt =
  let raw_opt =
    match raw_opt with
    | Some raw when String.length (String.trim raw) > 0 ->
        Some (String.trim raw)
    | _ -> env_or_dotenv "DATABASE_URL"
  in
  match raw_opt with
  | None ->
      Error
        (command_error ~command ~status:3 ~code:"missing_database_url"
           "Missing database URL: pass --database-url URI, set DATABASE_URL, \
            or define DATABASE_URL in .env.")
  | Some raw -> (
      match Camavel_db.Database_url.parse raw with
      | Ok parsed -> Ok parsed
      | Error _ ->
          Error
            (command_error ~command ~status:3 ~code:"invalid_database_url"
               "Invalid database URL."))

let parse_environment raw =
  match String.lowercase_ascii (String.trim raw) with
  | "dev" | "development" | "local" -> Ok Stripe.Config.Development
  | "test" | "testing" -> Ok Stripe.Config.Test_env
  | "stage" | "staging" -> Ok Stripe.Config.Staging
  | "prod" | "production" -> Ok Stripe.Config.Production
  | _ ->
      Error
        "Invalid --env value: expected development, test, staging, or \
         production."

let parse_owner raw =
  let trimmed = String.trim raw in
  match String.index_opt trimmed ':' with
  | None ->
      Error
        "Invalid --owner format: expected user:<uuid> or <org_kind>:<org_id>."
  | Some idx ->
      let kind = String.sub trimmed 0 idx in
      let id = String.sub trimmed (idx + 1) (String.length trimmed - idx - 1) in
      Billable.of_columns ~owner_kind:kind ~owner_id:id

let with_eio_pool database_url f =
  let uri = Camavel_db.Database_url.expose_uri_for_driver database_url in
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let cfg =
    Camavel_db.Pool.default_config ~max_size:2
      ~application_name:"camavel_facture_cli" uri
  in
  Camavel_db.Pool.with_pool ~sw ~clock:stdenv#clock ~stdenv ~config:cfg
    (fun pool ->
      let now =
        match Ptime.of_float_s (Eio.Time.now stdenv#clock) with
        | Some now -> now
        | None -> Ptime.epoch
      in
      let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
      let net = (stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t) in
      f ~pool ~now ~clock ~net)

(* === config:check === *)

let config_check_action env_opt api_base_opt =
  let command = "config:check" in
  let env_raw =
    match env_opt with
    | Some s -> s
    | None -> Option.value ~default:"production" (env_or_dotenv "APP_ENV")
  in
  match parse_environment env_raw with
  | Error msg -> invalid_usage ~command msg
  | Ok environment ->
      let env_name = Stripe.Client.environment_to_string environment in
      let sk_raw = env_or_dotenv "STRIPE_SECRET_KEY" in
      let wh_raw = env_or_dotenv "STRIPE_WEBHOOK_SECRET" in
      let api_version =
        Option.value ~default:Stripe.Config.default_api_version
          (env_or_dotenv "STRIPE_API_VERSION")
      in
      let api_base =
        match api_base_opt with
        | Some s when String.length (String.trim s) > 0 -> String.trim s
        | _ ->
            Option.value ~default:Stripe.Config.default_api_base
              (env_or_dotenv "STRIPE_API_BASE")
      in
      let allow_test_in_prod =
        match env_or_dotenv "CAMAVEL_ALLOW_STRIPE_TEST_KEYS_IN_PRODUCTION" with
        | Some ("true" | "1" | "yes") -> true
        | _ -> false
      in
      let checks = ref [] in
      let errors = ref [] in
      let add_check c = checks := c :: !checks in
      let add_error code message =
        errors :=
          `Assoc
            [
              ("code", `String code);
              ("message", `String message);
              ("details", `Null);
            ]
          :: !errors
      in
      let secret_key_opt =
        match sk_raw with
        | None ->
            add_check
              (`Assoc
                 [
                   ("id", `String "stripe_secret_key_mode");
                   ("status", `String "fail");
                   ("code", `String "missing_stripe_secret_key");
                   ("secret", `String Camavel.Secret.redacted);
                 ]);
            add_error "missing_stripe_secret_key"
              "STRIPE_SECRET_KEY is not configured.";
            None
        | Some raw -> (
            match Camavel.Secret.of_nonempty_token raw with
            | Error _ ->
                add_check
                  (`Assoc
                     [
                       ("id", `String "stripe_secret_key_mode");
                       ("status", `String "fail");
                       ("code", `String "invalid_stripe_secret_key");
                       ("secret", `String Camavel.Secret.redacted);
                     ]);
                add_error "invalid_stripe_secret_key"
                  "STRIPE_SECRET_KEY is invalid.";
                None
            | Ok s -> Some s)
      in
      let webhook_secret_opt =
        match wh_raw with
        | None ->
            add_check
              (`Assoc
                 [
                   ("id", `String "stripe_webhook_sig_guard");
                   ("status", `String "fail");
                   ("code", `String "missing_stripe_webhook_secret");
                   ("secret", `String Camavel.Secret.redacted);
                 ]);
            add_error "missing_stripe_webhook_secret"
              "STRIPE_WEBHOOK_SECRET is not configured.";
            None
        | Some raw -> (
            match Camavel.Secret.of_nonempty_token raw with
            | Error _ ->
                add_check
                  (`Assoc
                     [
                       ("id", `String "stripe_webhook_sig_guard");
                       ("status", `String "fail");
                       ("code", `String "invalid_stripe_webhook_secret");
                       ("secret", `String Camavel.Secret.redacted);
                     ]);
                add_error "invalid_stripe_webhook_secret"
                  "STRIPE_WEBHOOK_SECRET is invalid.";
                None
            | Ok s -> Some s)
      in
      (match (secret_key_opt, webhook_secret_opt) with
      | Some secret_key, Some webhook_secret -> (
          match
            Stripe.Config.make ~secret_key ~webhook_secret ~api_version
              ~api_base ~environment
              ~allow_test_keys_in_production:allow_test_in_prod ()
          with
          | Ok cfg ->
              let mode_code =
                if Stripe.Config.livemode cfg then "live_key_verified"
                else "test_key_verified"
              in
              add_check
                (`Assoc
                   [
                     ("id", `String "stripe_secret_key_mode");
                     ("status", `String "pass");
                     ("code", `String mode_code);
                     ("secret", `String Camavel.Secret.redacted);
                   ]);
              add_check
                (`Assoc
                   [
                     ("id", `String "stripe_webhook_sig_guard");
                     ("status", `String "pass");
                     ( "toleranceSeconds",
                       `Int (Stripe.Config.webhook_tolerance_s cfg) );
                   ]);
              add_check
                (`Assoc
                   [
                     ("id", `String "stripe_api_version_pin");
                     ("status", `String "pass");
                     ("version", `String (Stripe.Config.api_version cfg));
                   ])
          | Error err ->
              let msg =
                scrub_secrets
                  ~secrets:[ secret_key; webhook_secret ]
                  (Stripe.Config.error_to_string err)
              in
              add_check
                (`Assoc
                   [
                     ("id", `String "stripe_config_guard");
                     ("status", `String "fail");
                     ("code", `String "invalid_stripe_config");
                     ("secret", `String Camavel.Secret.redacted);
                   ]);
              add_error "invalid_stripe_config" msg)
      | _ ->
          add_check
            (`Assoc
               [
                 ("id", `String "stripe_api_version_pin");
                 ("status", `String "pass");
                 ("version", `String api_version);
               ]));
      let checks_list = List.rev !checks in
      let errors_list = List.rev !errors in
      let data =
        `Assoc
          [ ("targetEnv", `String env_name); ("checks", `List checks_list) ]
      in
      if errors_list = [] then
        success ~command ~data
          ~output:
            (Printf.sprintf
               "Stripe billing config check passed for %s (api_version=%s, \
                secrets=%s)."
               env_name api_version Camavel.Secret.redacted)
      else
        {
          status = 1;
          command;
          data;
          errors = errors_list;
          output =
            Printf.sprintf
              "Stripe billing config check failed for %s (%d issue(s))."
              env_name (List.length errors_list);
        }

(* === customer:reconcile === *)

let reconcile_action db_url_opt owner_opt stripe_customer_opt invoice_limit
    api_base_opt env_opt =
  let command = "customer:reconcile" in
  let secrets = env_secrets () in
  if invoice_limit < 1 || invoice_limit > 100 then
    invalid_usage ~secrets ~command "--invoice-limit must be between 1 and 100."
  else
    let target_res =
      match (owner_opt, stripe_customer_opt) with
      | Some raw_owner, None -> (
          match parse_owner raw_owner with
          | Ok owner -> Ok (`Owner owner)
          | Error msg -> Error (invalid_usage ~secrets ~command msg))
      | None, Some raw_cus -> (
          match Ids.Customer_id.of_string (String.trim raw_cus) with
          | Ok cus_id -> Ok (`Stripe_customer cus_id)
          | Error _ ->
              Error
                (invalid_usage ~secrets ~command
                   "Invalid --stripe-customer: expected a valid cus_* \
                    identifier."))
      | Some _, Some _ ->
          Error
            (invalid_usage ~secrets ~command
               "Pass either --owner or --stripe-customer, not both.")
      | None, None ->
          Error
            (invalid_usage ~secrets ~command
               "Pass --owner KIND:ID or --stripe-customer cus_....")
    in
    match target_res with
    | Error res -> res
    | Ok target -> (
        let env_raw =
          match env_opt with
          | Some s -> s
          | None -> Option.value ~default:"production" (env_or_dotenv "APP_ENV")
        in
        match parse_environment env_raw with
        | Error msg -> invalid_usage ~secrets ~command msg
        | Ok environment -> (
            match resolve_database_url ~command db_url_opt with
            | Error res -> res
            | Ok database_url -> (
                let sk_res =
                  match env_or_dotenv "STRIPE_SECRET_KEY" with
                  | None ->
                      Error
                        (command_error ~secrets ~command ~status:3
                           ~code:"missing_stripe_secret_key"
                           "Missing STRIPE_SECRET_KEY in environment or .env.")
                  | Some raw -> (
                      match Camavel.Secret.of_nonempty_token raw with
                      | Ok s -> Ok s
                      | Error _ ->
                          Error
                            (command_error ~secrets ~command ~status:3
                               ~code:"invalid_stripe_secret_key"
                               "Invalid STRIPE_SECRET_KEY."))
                in
                let wh_res =
                  match env_or_dotenv "STRIPE_WEBHOOK_SECRET" with
                  | None ->
                      Error
                        (command_error ~secrets ~command ~status:3
                           ~code:"missing_stripe_webhook_secret"
                           "Missing STRIPE_WEBHOOK_SECRET in environment or \
                            .env.")
                  | Some raw -> (
                      match Camavel.Secret.of_nonempty_token raw with
                      | Ok s -> Ok s
                      | Error _ ->
                          Error
                            (command_error ~secrets ~command ~status:3
                               ~code:"invalid_stripe_webhook_secret"
                               "Invalid STRIPE_WEBHOOK_SECRET."))
                in
                match (sk_res, wh_res) with
                | Error res, _ | _, Error res -> res
                | Ok secret_key, Ok webhook_secret -> (
                    let secrets = secret_key :: webhook_secret :: secrets in
                    let api_base =
                      match api_base_opt with
                      | Some s when String.length (String.trim s) > 0 ->
                          String.trim s
                      | _ ->
                          Option.value ~default:Stripe.Config.default_api_base
                            (env_or_dotenv "STRIPE_API_BASE")
                    in
                    let api_version =
                      Option.value ~default:Stripe.Config.default_api_version
                        (env_or_dotenv "STRIPE_API_VERSION")
                    in
                    let allow_test_in_prod =
                      match
                        env_or_dotenv
                          "CAMAVEL_ALLOW_STRIPE_TEST_KEYS_IN_PRODUCTION"
                      with
                      | Some ("true" | "1" | "yes") -> true
                      | _ -> false
                    in
                    match
                      Stripe.Config.make ~secret_key ~webhook_secret
                        ~api_version ~api_base ~environment
                        ~allow_test_keys_in_production:allow_test_in_prod ()
                    with
                    | Error err ->
                        command_error ~secrets ~command ~status:3
                          ~code:"invalid_stripe_config"
                          (Stripe.Config.error_to_string err)
                    | Ok config -> (
                        let needs_https =
                          String.starts_with ~prefix:"https://"
                            (String.lowercase_ascii
                               (Stripe.Config.api_base config))
                        in
                        let https_res =
                          if not needs_https then Ok None
                          else
                            match Cli_https.build_https_wrapper () with
                            | Ok (Cli_https.Configured wrapper) ->
                                Ok (Some wrapper)
                            | Ok Cli_https.Unavailable ->
                                Error
                                  (command_error ~secrets ~command ~status:3
                                     ~code:"https_tls_unavailable"
                                     "HTTPS transport is not enabled in this \
                                      camavel-facture build. Install optional \
                                      dependencies tls-eio and ca-certs and \
                                      rebuild camavel_facture to reconcile \
                                      against https:// Stripe endpoints.")
                            | Error reason ->
                                Error
                                  (command_error ~secrets ~command ~status:4
                                     ~code:"tls_config_error" reason)
                        in
                        match https_res with
                        | Error res -> res
                        | Ok https -> (
                            let run ~pool ~now:_ ~clock ~net =
                              Mirage_crypto_rng_unix.use_default ();
                              let http_client =
                                Camavel_http.Client.make ?https ~net ~clock
                                  ~redact_secrets:[ secret_key; webhook_secret ]
                                  ()
                              in
                              let service =
                                Stripe.create ~pool ~clock ~client:http_client
                                  ~config ()
                              in
                              let res =
                                match target with
                                | `Owner owner ->
                                    Stripe.Reconcile.reconcile_customer service
                                      ~owner ~invoice_limit ()
                                | `Stripe_customer stripe_customer_id ->
                                    Stripe.Reconcile
                                    .reconcile_customer_by_stripe_id service
                                      ~stripe_customer_id ~invoice_limit ()
                              in
                              match res with
                              | Error Stripe.Reconcile.Customer_not_found ->
                                  command_error ~secrets ~command ~status:1
                                    ~code:"customer_not_found"
                                    "No active billing customer found."
                              | Error Stripe.Reconcile.Customer_anonymized ->
                                  command_error ~secrets ~command ~status:1
                                    ~code:"customer_anonymized"
                                    "Cannot reconcile an anonymized billing \
                                     customer."
                              | Error (Stripe.Reconcile.Stripe_api api_err) ->
                                  command_error ~secrets ~command ~status:4
                                    ~code:"stripe_api_error"
                                    (Stripe.Client.api_error_to_string api_err)
                              | Error (Stripe.Reconcile.Decode_failed msg) ->
                                  command_error ~secrets ~command ~status:4
                                    ~code:"stripe_decode_error" msg
                              | Ok report ->
                                  let scid_s =
                                    Ids.Customer_id.to_string
                                      report.stripe_customer_id
                                  in
                                  let active_status_json =
                                    match report.active_status with
                                    | Some st ->
                                        `String
                                          (Subscription.status_to_string st)
                                    | None -> `Null
                                  in
                                  let period_end_json =
                                    match report.current_period_end with
                                    | Some ts -> `String (rfc3339 ts)
                                    | None -> `Null
                                  in
                                  let data =
                                    `Assoc
                                      [
                                        ("stripeCustomerId", `String scid_s);
                                        ("livemode", `Bool report.livemode);
                                        ( "subscriptionsUpdated",
                                          `Int report.subscriptions_updated );
                                        ("itemsSynced", `Int report.items_synced);
                                        ( "invoicesSynced",
                                          `Int report.invoices_synced );
                                        ("activeStatus", active_status_json);
                                        ("currentPeriodEnd", period_end_json);
                                      ]
                                  in
                                  let output =
                                    Printf.sprintf
                                      "Reconciled %s (livemode=%b, \
                                       subscriptions=%d, items=%d, \
                                       invoices=%d, status=%s)."
                                      scid_s report.livemode
                                      report.subscriptions_updated
                                      report.items_synced report.invoices_synced
                                      (match report.active_status with
                                      | Some st ->
                                          Subscription.status_to_string st
                                      | None -> "none")
                                  in
                                  success ~command ~data ~output
                            in
                            try with_eio_pool database_url run
                            with _ ->
                              runtime_error ~secrets ~command
                                "Customer reconciliation failed."))))))

(* === webhook:status === *)

let webhook_status_action db_url_opt queue window_hours =
  let command = "webhook:status" in
  let secrets = env_secrets () in
  if window_hours < 1 || window_hours > 8_760 then
    invalid_usage ~secrets ~command "--window-hours must be between 1 and 8760."
  else
    match
      try
        Camavel_db.Jobs.validate_queue_name queue;
        Ok ()
      with Invalid_argument msg -> Error msg
    with
    | Error msg -> invalid_usage ~secrets ~command msg
    | Ok () -> (
        match resolve_database_url ~command db_url_opt with
        | Error res -> res
        | Ok database_url -> (
            let run ~pool ~now ~clock:_ ~net:_ =
              let since =
                match
                  Ptime.sub_span now
                    (Ptime.Span.of_int_s (window_hours * 3_600))
                with
                | Some t -> t
                | None -> Ptime.epoch
              in
              let ledger = Store.webhook_ledger_stats pool ~since in
              let ready_depth, oldest_lag_s =
                match Camavel_db.Jobs.queue_lag_stats ~queue pool with
                | Ok stats -> (stats.ready_depth, stats.oldest_lag_s)
                | Error _ -> (0, 0.0)
              in
              let data =
                `Assoc
                  [
                    ("queue", `String queue);
                    ("readyDepth", `Int ready_depth);
                    ("oldestLagSeconds", `Float oldest_lag_s);
                    ("windowHours", `Int window_hours);
                    ("pending", `Int ledger.pending);
                    ("processing", `Int ledger.processing);
                    ("processed24h", `Int ledger.processed_since);
                    ("ignored24h", `Int ledger.ignored_since);
                    ("failed24h", `Int ledger.failed_since);
                    ("totalLedgerRows", `Int ledger.total);
                    ("rawPayloadStorage", `String "disabled_pii_minimized");
                  ]
              in
              let output =
                Printf.sprintf
                  "queue=%s ready_depth=%d oldest_lag_s=%.1f pending=%d \
                   processing=%d processed=%d ignored=%d failed=%d \
                   raw_payload_storage=disabled_pii_minimized"
                  queue ready_depth oldest_lag_s ledger.pending
                  ledger.processing ledger.processed_since ledger.ignored_since
                  ledger.failed_since
              in
              success ~command ~data ~output
            in
            try with_eio_pool database_url run
            with _ ->
              runtime_error ~secrets ~command
                "Webhook status inspection failed."))

(* === prune === *)

let prune_action db_url_opt dry_run webhook_days checkout_days =
  let command = "prune" in
  let secrets = env_secrets () in
  match resolve_database_url ~command db_url_opt with
  | Error res -> res
  | Ok database_url -> (
      let run ~pool ~now ~clock:_ ~net:_ =
        match Prune.run ~pool ~now ~webhook_days ~checkout_days ~dry_run () with
        | Error (`Invalid_retention message) ->
            invalid_usage ~secrets ~command message
        | Error `Transaction_failed ->
            command_error ~secrets ~command ~status:4 ~code:"transaction_failed"
              "Could not prune webhook events and expired checkout sessions."
        | Ok report ->
            success ~command
              ~data:(Prune.report_to_yojson report)
              ~output:(Format.asprintf "%a" Prune.pp_report report)
      in
      try with_eio_pool database_url run
      with _ -> runtime_error ~secrets ~command "Billing pruning failed.")

(* === privacy:unlink === *)

let privacy_unlink_action db_url_opt owner_raw =
  let command = "privacy:unlink" in
  let secrets = env_secrets () in
  match parse_owner owner_raw with
  | Error msg -> invalid_usage ~secrets ~command msg
  | Ok owner -> (
      match resolve_database_url ~command db_url_opt with
      | Error res -> res
      | Ok database_url -> (
          let run ~pool ~now:_ ~clock ~net:_ =
            Mirage_crypto_rng_unix.use_default ();
            let report =
              Privacy.unlink_billable_with_report ~pool ~clock ~owner
            in
            success ~command
              ~data:(Privacy.unlink_report_to_yojson report)
              ~output:(Format.asprintf "%a" Privacy.pp_unlink_report report)
          in
          try with_eio_pool database_url run
          with _ ->
            runtime_error ~secrets ~command "GDPR billable unlinking failed."))

(* === Cmdliner wiring === *)

let json_flag =
  Cmdliner.Arg.(
    value & flag
    & info [ "json" ]
        ~doc:"Emit deterministic schemaVersion 1 JSON output on stdout.")

let database_url_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "database-url" ] ~docv:"URI"
        ~doc:
          "Database connection URI (defaults to DATABASE_URL env var or .env).")

let env_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "env" ] ~docv:"ENV"
        ~doc:"Target environment: development, test, staging, or production.")

let api_base_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "api-base" ] ~docv:"URL"
        ~doc:
          "Stripe API base URL (defaults to STRIPE_API_BASE or \
           https://api.stripe.com).")

let config_check_cmd =
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "config:check"
       ~doc:"Validate Stripe billing credentials, key mode, and API pin.")
    Cmdliner.Term.(
      const (fun json env api_base -> (json, config_check_action env api_base))
      $ json_flag $ env_arg $ api_base_arg)

let reconcile_cmd =
  let owner =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "owner" ] ~docv:"KIND:ID"
          ~doc:"Billable owner such as user:<uuid> or organization:<id>.")
  in
  let stripe_customer =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "stripe-customer" ] ~docv:"CUS_ID"
          ~doc:"Stripe customer identifier (cus_*).")
  in
  let invoice_limit =
    Cmdliner.Arg.(
      value & opt int 50
      & info [ "invoice-limit" ] ~docv:"N"
          ~doc:"Maximum recent invoices to reconcile (1..100, default 50).")
  in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "customer:reconcile"
       ~doc:
         "Pull authoritative customer, subscription, and invoice state from \
          Stripe.")
    Cmdliner.Term.(
      const (fun json db owner cus inv_limit api_base env ->
          (json, reconcile_action db owner cus inv_limit api_base env))
      $ json_flag $ database_url_arg $ owner $ stripe_customer $ invoice_limit
      $ api_base_arg $ env_arg)

let webhook_status_cmd =
  let queue =
    Cmdliner.Arg.(
      value
      & opt string Stripe.Config.default_webhook_queue
      & info [ "queue" ] ~docv:"QUEUE"
          ~doc:"Billing reconciliation queue name (default billing).")
  in
  let window_hours =
    Cmdliner.Arg.(
      value & opt int 24
      & info [ "window-hours" ] ~docv:"HOURS"
          ~doc:"Lookback window in hours for ledger counters (default 24).")
  in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "webhook:status"
       ~doc:
         "Inspect billing queue lag and PII-minimized webhook ledger counters.")
    Cmdliner.Term.(
      const (fun json db queue window_hours ->
          (json, webhook_status_action db queue window_hours))
      $ json_flag $ database_url_arg $ queue $ window_hours)

let prune_cmd =
  let dry_run =
    Cmdliner.Arg.(
      value & flag
      & info [ "dry-run" ] ~doc:"Count eligible rows without deleting them.")
  in
  let webhook_days =
    Cmdliner.Arg.(
      value
      & opt int (Prune.webhook_retention_days_from_env ())
      & info [ "webhook-days" ] ~docv:"DAYS"
          ~doc:
            "Processed/ignored webhook ledger retention in days (default 90).")
  in
  let checkout_days =
    Cmdliner.Arg.(
      value
      & opt int (Prune.checkout_retention_days_from_env ())
      & info [ "checkout-days" ] ~docv:"DAYS"
          ~doc:
            "Expired unpaid checkout reservation retention in days (default \
             30).")
  in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "prune"
       ~doc:
         "Prune processed/ignored webhook ledger rows and expired unpaid \
          checkout reservations.")
    Cmdliner.Term.(
      const (fun json db dry_run webhook_days checkout_days ->
          (json, prune_action db dry_run webhook_days checkout_days))
      $ json_flag $ database_url_arg $ dry_run $ webhook_days $ checkout_days)

let privacy_unlink_cmd =
  let owner =
    Cmdliner.Arg.(
      required
      & opt (some string) None
      & info [ "owner" ] ~docv:"KIND:ID"
          ~doc:"Billable owner to anonymize (user:<uuid> or organization:<id>).")
  in
  Cmdliner.Cmd.v
    (Cmdliner.Cmd.info "privacy:unlink"
       ~doc:
         "Anonymize a local billing customer row while preserving non-PII \
          financial records.")
    Cmdliner.Term.(
      const (fun json db owner -> (json, privacy_unlink_action db owner))
      $ json_flag $ database_url_arg $ owner)

let run ~argv =
  let info =
    Cmdliner.Cmd.info "camavel-facture" ~version:Camavel.Version.current
      ~doc:"Operator CLI for Camavel Facture Stripe billing."
  in
  let cmd =
    Cmdliner.Cmd.group info
      [
        config_check_cmd;
        reconcile_cmd;
        webhook_status_cmd;
        prune_cmd;
        privacy_unlink_cmd;
      ]
  in
  (* Cmdliner diagnostics can quote raw CLI arguments; silence them so pasted
     credentials are never echoed to stderr. *)
  let diagnostics = Format.make_formatter (fun _ _ _ -> ()) (fun () -> ()) in
  let secrets = env_secrets () in
  let print_result ~json result =
    let safe_output = scrub_secrets ~secrets result.output in
    if result.status <> 0 then prerr_endline safe_output;
    if json then
      let raw_json = Yojson.Safe.to_string (response_json result) in
      print_endline (scrub_secrets ~secrets raw_json)
    else if result.status = 0 then print_endline safe_output;
    result.status
  in
  match Cmdliner.Cmd.eval_value ~err:diagnostics ~argv cmd with
  | Ok (`Help | `Version) -> 0
  | Ok (`Ok (json, result)) -> print_result ~json result
  | Error _ ->
      let json = Array.exists (String.equal "--json") argv in
      print_result ~json
        (invalid_usage ~secrets ~command:"cli"
           "Invalid command or arguments. See --help.")
