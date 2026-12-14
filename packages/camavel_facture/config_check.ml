(* MIT License. Production preflight verifier for Camavel Facture Stripe billing.
   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel
   Holdings Inc. *)

type severity = Camavel.Config_check.severity = Pass | Warn | Fail
type check_item = Camavel.Config_check.check_item

type report = {
  target_env : Stripe_client.environment;
  ok : bool;
  configured : bool;
  livemode : bool option;
  api_version : string;
  checks : check_item list;
}

let severity_to_string = function
  | Pass -> "pass"
  | Warn -> "warn"
  | Fail -> "fail"

let environment_of_app_env = function
  | Camavel.Config.App_env.Development -> Stripe_client.Development
  | Camavel.Config.App_env.Test -> Stripe_client.Test_env
  | Camavel.Config.App_env.Production -> Stripe_client.Production

let parse_environment raw =
  match String.lowercase_ascii (String.trim raw) with
  | "dev" | "development" | "local" -> Ok Stripe_client.Development
  | "test" | "testing" -> Ok Stripe_client.Test_env
  | "stage" | "staging" -> Ok Stripe_client.Staging
  | "prod" | "production" -> Ok Stripe_client.Production
  | _ ->
      Error
        "Invalid environment: expected development, test, staging, or \
         production."

let parse_bool_flag src ~key ~default =
  match Camavel.Config.Source.optional_nonempty src ~key with
  | None -> default
  | Some raw -> (
      match String.lowercase_ascii (String.trim raw) with
      | "true" | "1" | "yes" -> true
      | "false" | "0" | "no" -> false
      | _ -> default)

let parse_int_opt src ~key ~default =
  match Camavel.Config.Source.optional_nonempty src ~key with
  | None -> Ok default
  | Some raw -> (
      match int_of_string_opt (String.trim raw) with
      | Some n -> Ok n
      | None -> Error (Printf.sprintf "%s must be a whole integer." key))

let parse_execution_mode src =
  let queue =
    Option.value ~default:Stripe_client.default_webhook_queue
      (Camavel.Config.Source.optional_nonempty src ~key:"FACTURE_WEBHOOK_QUEUE")
  in
  match
    Camavel.Config.Source.optional_nonempty src ~key:"FACTURE_EXECUTION_MODE"
  with
  | None -> Ok (Stripe_client.Jobs_queue { queue })
  | Some raw -> (
      match String.lowercase_ascii (String.trim raw) with
      | "jobs" | "jobs_queue" | "queue" ->
          Ok (Stripe_client.Jobs_queue { queue })
      | "inline" | "inline_in_request" -> Ok Stripe_client.Inline_in_request
      | _ ->
          Error "FACTURE_EXECUTION_MODE must be either \"jobs\" or \"inline\".")

let has_any_billing_var ~api_base_override src =
  Option.is_some api_base_override
  || List.exists
       (fun key ->
         Option.is_some (Camavel.Config.Source.optional_nonempty src ~key))
       [
         "STRIPE_SECRET_KEY";
         "STRIPE_WEBHOOK_SECRET";
         "STRIPE_API_BASE";
         "STRIPE_API_VERSION";
         "STRIPE_WEBHOOK_TOLERANCE_S";
         "STRIPE_WEBHOOK_MAX_BODY_BYTES";
         "STRIPE_DISABLE_WEBHOOK_SIGNATURE_VERIFICATION";
         "FACTURE_EXECUTION_MODE";
         "FACTURE_WEBHOOK_QUEUE";
         "CAMAVEL_ALLOW_STRIPE_TEST_KEYS_IN_PRODUCTION";
       ]

let min_webhook_tolerance_s = 1
let max_webhook_tolerance_s = 3_600
let min_webhook_max_body_bytes = 1_024
let max_webhook_max_body_bytes = 1_048_576

let has_whitespace_or_control s =
  let found = ref false in
  for i = 0 to String.length s - 1 do
    let code = Char.code (String.unsafe_get s i) in
    if code <= 0x20 || code >= 0x7f then found := true
  done;
  !found

let optional_raw_nonempty src ~key =
  match Camavel.Config.Source.get src key with
  | None -> None
  | Some raw -> if String.length (String.trim raw) = 0 then None else Some raw

let parse_header_safe_secret raw =
  if String.length raw = 0 || has_whitespace_or_control raw then Error `Invalid
  else
    match Camavel.Secret.of_nonempty_token raw with
    | Ok sec -> Ok sec
    | Error _ -> Error `Invalid

let classify_secret_key_mode raw =
  if
    String.length raw > 8
    && (String.starts_with ~prefix:"sk_live_" raw
       || String.starts_with ~prefix:"rk_live_" raw)
  then Some Stripe_client.Live
  else if
    String.length raw > 8
    && (String.starts_with ~prefix:"sk_test_" raw
       || String.starts_with ~prefix:"rk_test_" raw)
  then Some Stripe_client.Test
  else None

let resolve_target_env ?target_env source =
  match target_env with
  | Some env -> Ok env
  | None -> (
      match Camavel.Config.Source.optional_nonempty source ~key:"APP_ENV" with
      | None -> Ok Stripe_client.Development
      | Some raw -> parse_environment raw)

let sanitize_config_error = function
  | Stripe_client.Invalid_api_base _ ->
      "STRIPE_API_BASE must be a valid http(s) URL without userinfo or control \
       characters (https:// is required in production)."
  | Stripe_client.Invalid_api_version _ ->
      "STRIPE_API_VERSION must be a non-empty single-line version token \
       without whitespace or control characters."
  | Stripe_client.Invalid_queue_name _ ->
      "FACTURE_WEBHOOK_QUEUE must be a valid Camavel_db.Jobs queue name."
  | err -> Stripe_client.config_error_to_string err

let check_item ~id ~key ~status ~code ~message ?remediation () : check_item =
  { Camavel.Config_check.id; key; status; code; message; remediation }

let evaluate ?target_env ?api_base_override ?(require_configured = false)
    ~source () =
  let env_res = resolve_target_env ?target_env source in
  let target_env, env_checks =
    match env_res with
    | Ok env -> (env, [])
    | Error msg ->
        (* Fail closed under Production rules when APP_ENV is unrecognized so a
           typo never silently downgrades to Development. *)
        ( Stripe_client.Production,
          [
            check_item ~id:"stripe_app_env" ~key:"APP_ENV" ~status:Fail
              ~code:"invalid_app_env" ~message:msg
              ~remediation:
                "Set APP_ENV to development, test, staging, or production."
              ();
          ] )
  in
  let raw_api_version_opt =
    optional_raw_nonempty source ~key:"STRIPE_API_VERSION"
  in
  let api_version_valid, raw_api_version, safe_api_version =
    match raw_api_version_opt with
    | None ->
        ( true,
          Stripe_client.default_api_version,
          Stripe_client.default_api_version )
    | Some raw ->
        if has_whitespace_or_control raw then (false, raw, "<invalid>")
        else (true, raw, raw)
  in
  let configured =
    require_configured || has_any_billing_var ~api_base_override source
  in
  if not configured then
    let item =
      check_item ~id:"stripe_billing_configured" ~key:"STRIPE_SECRET_KEY"
        ~status:Pass ~code:"stripe_billing_not_configured"
        ~message:
          "Stripe billing is not configured in this environment (optional \
           add-on inactive)."
        ()
    in
    let checks = env_checks @ [ item ] in
    let ok = List.for_all (fun (c : check_item) -> c.status <> Fail) checks in
    {
      target_env;
      ok;
      configured = false;
      livemode = None;
      api_version = safe_api_version;
      checks;
    }
  else
    let allow_test_in_prod =
      parse_bool_flag source ~key:"CAMAVEL_ALLOW_STRIPE_TEST_KEYS_IN_PRODUCTION"
        ~default:false
    in
    let disable_sig_verify =
      parse_bool_flag source
        ~key:"STRIPE_DISABLE_WEBHOOK_SIGNATURE_VERIFICATION" ~default:false
    in
    let api_base =
      match api_base_override with
      | Some raw when String.length (String.trim raw) > 0 -> raw
      | _ ->
          Option.value ~default:Stripe_client.default_api_base
            (optional_raw_nonempty source ~key:"STRIPE_API_BASE")
    in
    let sk_raw = optional_raw_nonempty source ~key:"STRIPE_SECRET_KEY" in
    let wh_raw = optional_raw_nonempty source ~key:"STRIPE_WEBHOOK_SECRET" in
    let sk_sec_opt, livemode, sk_check =
      match sk_raw with
      | None ->
          ( None,
            None,
            check_item ~id:"stripe_secret_key_mode" ~key:"STRIPE_SECRET_KEY"
              ~status:Fail ~code:"missing_stripe_secret_key"
              ~message:"STRIPE_SECRET_KEY is not configured."
              ~remediation:
                "Set STRIPE_SECRET_KEY to a valid Stripe secret or restricted \
                 key."
              () )
      | Some raw -> (
          match parse_header_safe_secret raw with
          | Error `Invalid ->
              ( None,
                None,
                check_item ~id:"stripe_secret_key_mode" ~key:"STRIPE_SECRET_KEY"
                  ~status:Fail ~code:"invalid_stripe_secret_key"
                  ~message:
                    "STRIPE_SECRET_KEY contains invalid whitespace or control \
                     characters."
                  ~remediation:
                    "Set STRIPE_SECRET_KEY to a single-line token without \
                     whitespace."
                  () )
          | Ok sec -> (
              match classify_secret_key_mode raw with
              | None ->
                  ( None,
                    None,
                    check_item ~id:"stripe_secret_key_mode"
                      ~key:"STRIPE_SECRET_KEY" ~status:Fail
                      ~code:"invalid_stripe_secret_key_prefix"
                      ~message:
                        "STRIPE_SECRET_KEY must use a recognized Stripe secret \
                         or restricted key mode."
                      ~remediation:
                        "Configure a live key (sk_live_ or rk_live_) in \
                         production or a test key (sk_test_ or rk_test_) in \
                         non-production environments."
                      () )
              | Some Stripe_client.Live ->
                  ( Some sec,
                    Some true,
                    check_item ~id:"stripe_secret_key_mode"
                      ~key:"STRIPE_SECRET_KEY" ~status:Pass
                      ~code:"live_key_verified"
                      ~message:
                        (Printf.sprintf
                           "STRIPE_SECRET_KEY live mode verified (secret=%s)."
                           Camavel.Secret.redacted)
                      () )
              | Some Stripe_client.Test ->
                  if target_env = Stripe_client.Production then
                    if allow_test_in_prod then
                      ( Some sec,
                        Some false,
                        check_item ~id:"stripe_secret_key_mode"
                          ~key:"STRIPE_SECRET_KEY" ~status:Warn
                          ~code:"stripe_test_key_allowed_in_production"
                          ~message:
                            "STRIPE_SECRET_KEY uses test mode in production \
                             under explicit \
                             CAMAVEL_ALLOW_STRIPE_TEST_KEYS_IN_PRODUCTION=true \
                             override."
                          ~remediation:
                            "Switch to a live Stripe key and unset \
                             CAMAVEL_ALLOW_STRIPE_TEST_KEYS_IN_PRODUCTION \
                             before accepting live payments."
                          () )
                    else
                      ( Some sec,
                        Some false,
                        check_item ~id:"stripe_secret_key_mode"
                          ~key:"STRIPE_SECRET_KEY" ~status:Fail
                          ~code:"stripe_test_key_in_production"
                          ~message:
                            "Stripe test keys are forbidden in production \
                             without explicit override."
                          ~remediation:
                            "Configure a live STRIPE_SECRET_KEY, or set \
                             CAMAVEL_ALLOW_STRIPE_TEST_KEYS_IN_PRODUCTION=true \
                             strictly for staging."
                          () )
                  else
                    ( Some sec,
                      Some false,
                      check_item ~id:"stripe_secret_key_mode"
                        ~key:"STRIPE_SECRET_KEY" ~status:Pass
                        ~code:"test_key_verified"
                        ~message:
                          (Printf.sprintf
                             "STRIPE_SECRET_KEY test mode verified (secret=%s)."
                             Camavel.Secret.redacted)
                        () )))
    in
    let tolerance_res =
      parse_int_opt source ~key:"STRIPE_WEBHOOK_TOLERANCE_S"
        ~default:Stripe_client.default_webhook_tolerance_s
    in
    let max_body_res =
      parse_int_opt source ~key:"STRIPE_WEBHOOK_MAX_BODY_BYTES"
        ~default:Stripe_client.default_webhook_max_body_bytes
    in
    let wh_sec_opt, wh_check =
      if disable_sig_verify && target_env = Stripe_client.Production then
        ( None,
          check_item ~id:"stripe_webhook_sig_guard"
            ~key:"STRIPE_DISABLE_WEBHOOK_SIGNATURE_VERIFICATION" ~status:Fail
            ~code:"webhook_verification_disabled_in_production"
            ~message:
              "Disabling Stripe-Signature webhook verification is forbidden in \
               production."
            ~remediation:
              "Unset STRIPE_DISABLE_WEBHOOK_SIGNATURE_VERIFICATION and \
               configure STRIPE_WEBHOOK_SECRET."
            () )
      else
        match (wh_raw, tolerance_res, max_body_res) with
        | None, _, _ ->
            ( None,
              check_item ~id:"stripe_webhook_sig_guard"
                ~key:"STRIPE_WEBHOOK_SECRET" ~status:Fail
                ~code:"missing_stripe_webhook_secret"
                ~message:
                  "STRIPE_WEBHOOK_SECRET is required whenever Stripe billing \
                   is configured."
                ~remediation:
                  "Set STRIPE_WEBHOOK_SECRET from your Stripe webhook endpoint \
                   configuration."
                () )
        | _, Error msg, _ ->
            ( None,
              check_item ~id:"stripe_webhook_sig_guard"
                ~key:"STRIPE_WEBHOOK_TOLERANCE_S" ~status:Fail
                ~code:"invalid_webhook_tolerance" ~message:msg
                ~remediation:
                  "Set STRIPE_WEBHOOK_TOLERANCE_S between 1 and 3600 seconds."
                () )
        | _, _, Error msg ->
            ( None,
              check_item ~id:"stripe_webhook_sig_guard"
                ~key:"STRIPE_WEBHOOK_MAX_BODY_BYTES" ~status:Fail
                ~code:"invalid_webhook_max_body_bytes" ~message:msg
                ~remediation:
                  "Set STRIPE_WEBHOOK_MAX_BODY_BYTES between 1024 and 1048576 \
                   bytes."
                () )
        | Some raw, Ok tol, Ok max_bytes -> (
            match parse_header_safe_secret raw with
            | Error `Invalid ->
                ( None,
                  check_item ~id:"stripe_webhook_sig_guard"
                    ~key:"STRIPE_WEBHOOK_SECRET" ~status:Fail
                    ~code:"invalid_stripe_webhook_secret"
                    ~message:
                      "STRIPE_WEBHOOK_SECRET contains invalid whitespace or \
                       control characters."
                    ~remediation:
                      "Set STRIPE_WEBHOOK_SECRET to a single-line signing \
                       secret."
                    () )
            | Ok sec ->
                if
                  tol < min_webhook_tolerance_s || tol > max_webhook_tolerance_s
                then
                  ( Some sec,
                    check_item ~id:"stripe_webhook_sig_guard"
                      ~key:"STRIPE_WEBHOOK_TOLERANCE_S" ~status:Fail
                      ~code:"invalid_webhook_tolerance"
                      ~message:
                        (Printf.sprintf
                           "STRIPE_WEBHOOK_TOLERANCE_S (%d) must be between %d \
                            and %d seconds."
                           tol min_webhook_tolerance_s max_webhook_tolerance_s)
                      ~remediation:
                        "Set STRIPE_WEBHOOK_TOLERANCE_S to 300 (5 minutes) or \
                         another value in 1..3600."
                      () )
                else if
                  max_bytes < min_webhook_max_body_bytes
                  || max_bytes > max_webhook_max_body_bytes
                then
                  ( Some sec,
                    check_item ~id:"stripe_webhook_sig_guard"
                      ~key:"STRIPE_WEBHOOK_MAX_BODY_BYTES" ~status:Fail
                      ~code:"invalid_webhook_max_body_bytes"
                      ~message:
                        (Printf.sprintf
                           "STRIPE_WEBHOOK_MAX_BODY_BYTES (%d) must be between \
                            %d and %d bytes."
                           max_bytes min_webhook_max_body_bytes
                           max_webhook_max_body_bytes)
                      ~remediation:
                        "Set STRIPE_WEBHOOK_MAX_BODY_BYTES to 262144 (256 KiB) \
                         or another value in 1024..1048576."
                      () )
                else if disable_sig_verify then
                  ( Some sec,
                    check_item ~id:"stripe_webhook_sig_guard"
                      ~key:"STRIPE_DISABLE_WEBHOOK_SIGNATURE_VERIFICATION"
                      ~status:Warn ~code:"webhook_verification_disabled"
                      ~message:
                        "Stripe-Signature verification is disabled in a \
                         non-production environment."
                      ~remediation:
                        "Unset STRIPE_DISABLE_WEBHOOK_SIGNATURE_VERIFICATION \
                         before deploying."
                      () )
                else
                  ( Some sec,
                    check_item ~id:"stripe_webhook_sig_guard"
                      ~key:"STRIPE_WEBHOOK_SECRET" ~status:Pass
                      ~code:"webhook_signature_guard_ok"
                      ~message:
                        (Printf.sprintf
                           "Stripe-Signature verification enforced \
                            (tolerance=%ds, max_body=%d bytes, secret=%s)."
                           tol max_bytes Camavel.Secret.redacted)
                      () ))
    in
    let exec_mode_res, exec_check =
      match parse_execution_mode source with
      | Error msg ->
          ( Error msg,
            check_item ~id:"stripe_execution_mode" ~key:"FACTURE_EXECUTION_MODE"
              ~status:Fail ~code:"invalid_execution_mode" ~message:msg
              ~remediation:
                "Set FACTURE_EXECUTION_MODE=jobs (default) or inline \
                 (non-production only)."
              () )
      | Ok Stripe_client.Inline_in_request ->
          if target_env = Stripe_client.Production then
            ( Error "inline_in_production",
              check_item ~id:"stripe_execution_mode"
                ~key:"FACTURE_EXECUTION_MODE" ~status:Fail
                ~code:"inline_execution_forbidden_in_production"
                ~message:
                  "Inline webhook execution is forbidden in production; use \
                   durable Camavel_db.Jobs queueing."
                ~remediation:
                  "Unset FACTURE_EXECUTION_MODE or set \
                   FACTURE_EXECUTION_MODE=jobs and run the billing worker."
                () )
          else
            ( Ok Stripe_client.Inline_in_request,
              check_item ~id:"stripe_execution_mode"
                ~key:"FACTURE_EXECUTION_MODE" ~status:Pass
                ~code:"execution_mode_inline_non_prod"
                ~message:
                  "Inline webhook execution enabled for non-production \
                   environment."
                () )
      | Ok (Stripe_client.Jobs_queue { queue } as mode) -> (
          match
            try
              Camavel_db.Jobs.validate_queue_name queue;
              Ok ()
            with Invalid_argument msg -> Error msg
          with
          | Error msg ->
              ( Error msg,
                check_item ~id:"stripe_execution_mode"
                  ~key:"FACTURE_WEBHOOK_QUEUE" ~status:Fail
                  ~code:"invalid_webhook_queue" ~message:msg
                  ~remediation:
                    "Set FACTURE_WEBHOOK_QUEUE to a valid queue name such as \
                     billing."
                  () )
          | Ok () ->
              ( Ok mode,
                check_item ~id:"stripe_execution_mode"
                  ~key:"FACTURE_EXECUTION_MODE" ~status:Pass
                  ~code:"execution_mode_jobs_ok"
                  ~message:
                    (Printf.sprintf
                       "Webhook reconciliation uses durable Camavel_db.Jobs \
                        queue %S."
                       queue)
                  () ))
    in
    let dummy_sk =
      Result.get_ok
        (Camavel.Secret.of_nonempty_token
           (if target_env = Stripe_client.Production then
              "sk_live_preflight_probe_placeholder"
            else "sk_test_preflight_probe_placeholder"))
    in
    let dummy_wh =
      Result.get_ok
        (Camavel.Secret.of_nonempty_token "whsec_preflight_probe_placeholder")
    in
    let transport_check =
      if not api_version_valid then
        check_item ~id:"stripe_api_transport" ~key:"STRIPE_API_VERSION"
          ~status:Fail ~code:"invalid_stripe_api_version"
          ~message:
            "STRIPE_API_VERSION must be a non-empty single-line version token \
             without whitespace or control characters."
          ~remediation:
            (Printf.sprintf "Unset STRIPE_API_VERSION or pin %s."
               Stripe_client.default_api_version)
          ()
      else
        match
          Stripe_client.make_config ~secret_key:dummy_sk
            ~webhook_secret:dummy_wh ~api_version:raw_api_version ~api_base
            ~environment:target_env ()
        with
        | Error (Stripe_client.Invalid_api_base _) ->
            check_item ~id:"stripe_api_transport" ~key:"STRIPE_API_BASE"
              ~status:Fail ~code:"invalid_stripe_api_base"
              ~message:
                "STRIPE_API_BASE must be a valid http(s) URL without userinfo \
                 or control characters (https:// is required in production)."
              ~remediation:
                "Set STRIPE_API_BASE to https://api.stripe.com (https:// is \
                 required in production)."
              ()
        | Error (Stripe_client.Invalid_api_version _) ->
            check_item ~id:"stripe_api_transport" ~key:"STRIPE_API_VERSION"
              ~status:Fail ~code:"invalid_stripe_api_version"
              ~message:
                "STRIPE_API_VERSION must be a non-empty single-line version \
                 token without whitespace or control characters."
              ~remediation:
                (Printf.sprintf "Unset STRIPE_API_VERSION or pin %s."
                   Stripe_client.default_api_version)
              ()
        | Error err ->
            check_item ~id:"stripe_api_transport" ~key:"STRIPE_API_BASE"
              ~status:Fail ~code:"invalid_stripe_transport"
              ~message:(sanitize_config_error err)
              ()
        | Ok _ ->
            if String.equal safe_api_version Stripe_client.default_api_version
            then
              check_item ~id:"stripe_api_transport" ~key:"STRIPE_API_VERSION"
                ~status:Pass ~code:"stripe_api_version_pinned"
                ~message:
                  (Printf.sprintf
                     "Stripe API transport verified (api_version=%s)."
                     safe_api_version)
                ()
            else
              check_item ~id:"stripe_api_transport" ~key:"STRIPE_API_VERSION"
                ~status:Warn ~code:"stripe_api_version_override"
                ~message:
                  (Printf.sprintf
                     "STRIPE_API_VERSION is overridden to %s (pinned default \
                      is %s)."
                     safe_api_version Stripe_client.default_api_version)
                ~remediation:
                  (Printf.sprintf
                     "Verify webhook and Basil+ JSON compatibility or revert \
                      to %s."
                     Stripe_client.default_api_version)
                ()
    in
    (* Cross-check with Stripe_client.make_config when all individual inputs are
       present so preflight and runtime config construction cannot drift. *)
    let extra_checks =
      match
        (sk_sec_opt, wh_sec_opt, exec_mode_res, tolerance_res, max_body_res)
      with
      | ( Some secret_key,
          Some webhook_secret,
          Ok execution_mode,
          Ok tol,
          Ok max_b )
        when sk_check.status <> Fail && wh_check.status <> Fail
             && exec_check.status <> Fail
             && transport_check.status <> Fail -> (
          match
            Stripe_client.make_config ~secret_key ~webhook_secret
              ~api_version:raw_api_version ~api_base ~environment:target_env
              ~execution_mode ~webhook_tolerance_s:tol
              ~webhook_max_body_bytes:max_b
              ~allow_test_keys_in_production:allow_test_in_prod
              ~disable_webhook_signature_verification:disable_sig_verify ()
          with
          | Ok _ -> []
          | Error err ->
              [
                check_item ~id:"stripe_config_guard" ~key:"STRIPE_SECRET_KEY"
                  ~status:Fail ~code:"invalid_stripe_config"
                  ~message:(sanitize_config_error err)
                  ();
              ])
      | _ -> []
    in
    let checks =
      env_checks
      @ [ sk_check; wh_check; exec_check; transport_check ]
      @ extra_checks
    in
    let ok = List.for_all (fun (c : check_item) -> c.status <> Fail) checks in
    {
      target_env;
      ok;
      configured = true;
      livemode;
      api_version = safe_api_version;
      checks;
    }

let config_of_source ?target_env ?api_base_override ~source () =
  match resolve_target_env ?target_env source with
  | Error msg -> Error msg
  | Ok target_env -> (
      let api_version_res =
        match optional_raw_nonempty source ~key:"STRIPE_API_VERSION" with
        | None -> Ok Stripe_client.default_api_version
        | Some raw ->
            if has_whitespace_or_control raw then
              Error
                "STRIPE_API_VERSION must be a non-empty single-line version \
                 token without whitespace or control characters."
            else Ok raw
      in
      let api_base =
        match api_base_override with
        | Some raw when String.length (String.trim raw) > 0 -> raw
        | _ ->
            Option.value ~default:Stripe_client.default_api_base
              (optional_raw_nonempty source ~key:"STRIPE_API_BASE")
      in
      let allow_test_in_prod =
        parse_bool_flag source
          ~key:"CAMAVEL_ALLOW_STRIPE_TEST_KEYS_IN_PRODUCTION" ~default:false
      in
      let disable_sig_verify =
        parse_bool_flag source
          ~key:"STRIPE_DISABLE_WEBHOOK_SIGNATURE_VERIFICATION" ~default:false
      in
      match
        ( api_version_res,
          optional_raw_nonempty source ~key:"STRIPE_SECRET_KEY",
          optional_raw_nonempty source ~key:"STRIPE_WEBHOOK_SECRET",
          parse_execution_mode source,
          parse_int_opt source ~key:"STRIPE_WEBHOOK_TOLERANCE_S"
            ~default:Stripe_client.default_webhook_tolerance_s,
          parse_int_opt source ~key:"STRIPE_WEBHOOK_MAX_BODY_BYTES"
            ~default:Stripe_client.default_webhook_max_body_bytes )
      with
      | Error msg, _, _, _, _, _ -> Error msg
      | _, None, _, _, _, _ -> Error "STRIPE_SECRET_KEY is not configured."
      | _, _, None, _, _, _ -> Error "STRIPE_WEBHOOK_SECRET is not configured."
      | _, _, _, Error msg, _, _ -> Error msg
      | _, _, _, _, Error msg, _ -> Error msg
      | _, _, _, _, _, Error msg -> Error msg
      | ( Ok api_version,
          Some sk_raw,
          Some wh_raw,
          Ok execution_mode,
          Ok tol,
          Ok max_bytes ) -> (
          if tol < min_webhook_tolerance_s || tol > max_webhook_tolerance_s then
            Error
              (Printf.sprintf
                 "STRIPE_WEBHOOK_TOLERANCE_S (%d) must be between %d and %d \
                  seconds."
                 tol min_webhook_tolerance_s max_webhook_tolerance_s)
          else if
            max_bytes < min_webhook_max_body_bytes
            || max_bytes > max_webhook_max_body_bytes
          then
            Error
              (Printf.sprintf
                 "STRIPE_WEBHOOK_MAX_BODY_BYTES (%d) must be between %d and %d \
                  bytes."
                 max_bytes min_webhook_max_body_bytes max_webhook_max_body_bytes)
          else
            match
              (parse_header_safe_secret sk_raw, parse_header_safe_secret wh_raw)
            with
            | Error `Invalid, _ ->
                Error
                  "STRIPE_SECRET_KEY contains invalid whitespace or control \
                   characters."
            | _, Error `Invalid ->
                Error
                  "STRIPE_WEBHOOK_SECRET contains invalid whitespace or \
                   control characters."
            | Ok secret_key, Ok webhook_secret -> (
                match
                  Stripe_client.make_config ~secret_key ~webhook_secret
                    ~api_version ~api_base ~environment:target_env
                    ~execution_mode ~webhook_tolerance_s:tol
                    ~webhook_max_body_bytes:max_bytes
                    ~allow_test_keys_in_production:allow_test_in_prod
                    ~disable_webhook_signature_verification:disable_sig_verify
                    ()
                with
                | Ok cfg -> Ok cfg
                | Error err -> Error (sanitize_config_error err))))

let append_to_report (base : Camavel.Config_check.report) (r : report) :
    Camavel.Config_check.report =
  { base with ok = base.ok && r.ok; checks = base.checks @ r.checks }

let check_item_to_yojson (c : check_item) : Yojson.Safe.t =
  `Assoc
    [
      ("id", `String c.id);
      ("key", `String c.key);
      ("status", `String (severity_to_string c.status));
      ("code", `String c.code);
      ("message", `String c.message);
      ( "remediation",
        match c.remediation with None -> `Null | Some r -> `String r );
    ]

let report_to_yojson (r : report) : Yojson.Safe.t =
  let passed =
    List.fold_left
      (fun n (c : check_item) -> if c.status = Pass then n + 1 else n)
      0 r.checks
  in
  let warnings =
    List.fold_left
      (fun n (c : check_item) -> if c.status = Warn then n + 1 else n)
      0 r.checks
  in
  let failed =
    List.fold_left
      (fun n (c : check_item) -> if c.status = Fail then n + 1 else n)
      0 r.checks
  in
  `Assoc
    [
      ("targetEnv", `String (Stripe_client.environment_to_string r.target_env));
      ("configured", `Bool r.configured);
      ("livemode", match r.livemode with None -> `Null | Some b -> `Bool b);
      ("apiVersion", `String r.api_version);
      ( "summary",
        `Assoc
          [
            ("passed", `Int passed);
            ("warnings", `Int warnings);
            ("failed", `Int failed);
          ] );
      ("checks", `List (List.map check_item_to_yojson r.checks));
    ]

let pp_report fmt (r : report) =
  let env_name = Stripe_client.environment_to_string r.target_env in
  if not r.configured then
    Format.fprintf fmt
      "Stripe billing config check passed for %s (optional add-on inactive)."
      env_name
  else if r.ok then
    Format.fprintf fmt
      "Stripe billing config check passed for %s (api_version=%s, secrets=%s)."
      env_name r.api_version Camavel.Secret.redacted
  else
    let failed =
      List.fold_left
        (fun n (c : check_item) -> if c.status = Fail then n + 1 else n)
        0 r.checks
    in
    Format.fprintf fmt
      "Stripe billing config check failed for %s (%d issue(s))." env_name failed
