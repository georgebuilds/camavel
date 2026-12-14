(** Production preflight verifier for Camavel Facture Stripe billing
    configuration.

    Evaluates Stripe environment variables from [Camavel.Config.Source.t]
    without retaining or echoing raw [STRIPE_SECRET_KEY],
    [STRIPE_WEBHOOK_SECRET], or [Authorization] bytes in messages, logs, or JSON
    reports.

    Can run standalone (backing [camavel-facture config:check]) or compose with
    [Camavel.Config_check.report] via {!append_to_report} without adding
    [camavel_facture] to core [camavel] dependencies.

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
(** Structured Stripe billing preflight report. Does not contain raw secret
    material or key prefixes. *)

val environment_of_app_env :
  Camavel.Config.App_env.t -> Stripe_client.environment
(** Maps core [Camavel.Config.App_env.t] values to
    {!type:Stripe_client.environment}. *)

val parse_environment : string -> (Stripe_client.environment, string) result
(** Parses ["development"], ["local"], ["test"], ["staging"], or ["production"]
    (case-insensitive) into {!type:Stripe_client.environment}. *)

val evaluate :
  ?target_env:Stripe_client.environment ->
  ?api_base_override:string ->
  ?require_configured:bool ->
  source:Camavel.Config.Source.t ->
  unit ->
  report
(** Evaluates Stripe billing operational readiness from [source].

    When [require_configured = false] (default) and no Stripe billing
    environment variables are present in [source], returns [configured = false],
    [ok = true], and a single passing [stripe_billing_configured] item so
    applications where billing is optional pass preflight cleanly.

    When [require_configured = true] or any Stripe billing variable is set,
    enforces: 1. [stripe_secret_key_mode]: [STRIPE_SECRET_KEY] is present with a
    valid Stripe key mode, and test keys are rejected in [Production] unless
    [CAMAVEL_ALLOW_STRIPE_TEST_KEYS_IN_PRODUCTION=true] (which emits [Warn]). 2.
    [stripe_webhook_sig_guard]: [STRIPE_WEBHOOK_SECRET] is present whenever
    billing is configured, disabling webhook signature verification is rejected
    in [Production], and optional [STRIPE_WEBHOOK_TOLERANCE_S] and
    [STRIPE_WEBHOOK_MAX_BODY_BYTES] stay within valid bounds. 3.
    [stripe_execution_mode]: [FACTURE_EXECUTION_MODE=inline] is rejected in
    [Production] (requiring durable [Camavel_db.Jobs] queueing) and
    [FACTURE_WEBHOOK_QUEUE] is a valid queue name. 4. [stripe_api_transport]:
    [STRIPE_API_BASE] uses [https://] in [Production] without userinfo or
    control characters, and [STRIPE_API_VERSION] is validated against the pinned
    [2026-09-30.endive] baseline. *)

val config_of_source :
  ?target_env:Stripe_client.environment ->
  ?api_base_override:string ->
  source:Camavel.Config.Source.t ->
  unit ->
  (Stripe_client.config, string) result
(** Decodes a validated {!type:Stripe_client.config} from [source] using the
    same environment variable contract as {!evaluate}. Returned error messages
    never contain raw secret bytes. *)

val append_to_report :
  Camavel.Config_check.report -> report -> Camavel.Config_check.report
(** Merges a Stripe billing preflight {!report} into an existing
    [Camavel.Config_check.report], combining [checks] and [ok]. *)

val report_to_yojson : report -> Yojson.Safe.t
(** Deterministic JSON summary compatible with [schemaVersion: 1] envelopes. *)

val pp_report : Format.formatter -> report -> unit
(** Human-readable summary guaranteed free of raw secret material. *)
