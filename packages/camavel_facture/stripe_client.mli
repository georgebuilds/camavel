(** Low-level Stripe REST transport wrapper over an injected
    [Camavel_http.Client.t].

    Pins [Stripe-Version] to [2026-09-30.endive] by default, attaches
    [Authorization: Bearer] from [Camavel.Secret.t], enforces [Idempotency-Key]
    headers on mutating POST requests, and scrubs every configured secret from
    returned errors. *)

(** {1 Constants and configuration} *)

val default_api_version : string
(** Equal to ["2026-09-30.endive"]. *)

val default_api_base : string
(** Equal to ["https://api.stripe.com"]. *)

val default_webhook_queue : string
(** Equal to ["billing"]. *)

val default_webhook_tolerance_s : int
(** Equal to [300] seconds. *)

val default_webhook_max_body_bytes : int
(** Equal to [262_144] bytes (256 KiB). *)

type key_mode = Test | Live

val key_mode_to_string : key_mode -> string
val equal_key_mode : key_mode -> key_mode -> bool
val pp_key_mode : Format.formatter -> key_mode -> unit

type environment = Development | Test_env | Staging | Production

val environment_to_string : environment -> string
val equal_environment : environment -> environment -> bool
val pp_environment : Format.formatter -> environment -> unit

type execution_mode = Jobs_queue of { queue : string } | Inline_in_request

val equal_execution_mode : execution_mode -> execution_mode -> bool
val pp_execution_mode : Format.formatter -> execution_mode -> unit

type config_error =
  | Invalid_secret_key_prefix
  | Test_key_forbidden_in_production
  | Webhook_verification_disabled_in_production
  | Inline_execution_forbidden_in_production
  | Invalid_webhook_tolerance of int
  | Invalid_webhook_max_body_bytes of int
  | Invalid_api_version of string
  | Invalid_api_base of string
  | Invalid_queue_name of string

val pp_config_error : Format.formatter -> config_error -> unit
val config_error_to_string : config_error -> string

type config

val make_config :
  secret_key:Camavel.Secret.t ->
  webhook_secret:Camavel.Secret.t ->
  ?api_version:string ->
  ?api_base:string ->
  ?environment:environment ->
  ?execution_mode:execution_mode ->
  ?webhook_tolerance_s:int ->
  ?webhook_max_body_bytes:int ->
  ?allow_test_keys_in_production:bool ->
  ?disable_webhook_signature_verification:bool ->
  unit ->
  (config, config_error) result
(** Validates Stripe key mode ([sk_test_] / [rk_test_] vs [sk_live_] /
    [rk_live_]), environment guardrails, webhook verification settings, and
    execution mode. Never retains or echoes raw secret material in errors. *)

val secret_key : config -> Camavel.Secret.t
val webhook_secret : config -> Camavel.Secret.t
val key_mode : config -> key_mode
val livemode : config -> bool
val api_version : config -> string
val api_base : config -> string
val environment : config -> environment
val execution_mode : config -> execution_mode
val webhook_tolerance_s : config -> int
val webhook_max_body_bytes : config -> int
val webhook_verification_enabled : config -> bool

val pp_config : Format.formatter -> config -> unit
(** Prints configuration metadata with [<REDACTED>] placeholders for secrets. *)

(** {1 HTTP transport} *)

type api_error =
  | Http_error of {
      status : Camavel_http.Status.t;
      code : string option;
      error_type : string option;
      message : string;
      request_id : string option;
    }
  | Transport_error of Camavel_http.Client.error
  | Decode_error of string

val is_retryable_error : api_error -> bool
(** [true] for transport timeouts/errors, HTTP [409], HTTP [429], and HTTP [5xx]
    responses where retrying with the same [Idempotency-Key] is safe. *)

val pp_api_error : Format.formatter -> api_error -> unit
val api_error_to_string : api_error -> string

type t

val create : client:Camavel_http.Client.t -> config:config -> t
val config : t -> config

val get :
  t ->
  ?query:(string * string) list ->
  string ->
  (Yojson.Safe.t, api_error) result
(** Sends an authenticated [GET] request to [api_base ^ path] with
    [Stripe-Version] and automatic secret redaction. *)

val post_form :
  t ->
  idempotency_key:Ids.Idempotency_key.t ->
  string ->
  (string * string) list ->
  (Yojson.Safe.t, api_error) result
(** Sends an authenticated [POST] [application/x-www-form-urlencoded] request to
    [api_base ^ path] with [Stripe-Version], [Idempotency-Key], and automatic
    secret redaction. *)

val delete :
  t ->
  ?query:(string * string) list ->
  string ->
  (Yojson.Safe.t, api_error) result
(** Sends an authenticated [DELETE] request to [api_base ^ path] with
    [Stripe-Version] and automatic secret redaction. *)
