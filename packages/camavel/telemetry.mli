(** Structured JSON logging, W3C correlation IDs, secret redaction, Prometheus
    metrics, and lifecycle hooks. *)

(** {1 Modules and types} *)

module Correlation_id : sig
  type t

  val header_name : string
  (** Equal to ["X-Request-Id"]. *)

  val traceparent_header_name : string
  (** Equal to ["traceparent"]. *)

  val generate : unit -> t
  (** Mints 16 non-zero CSPRNG bytes via [Mirage_crypto_rng.generate 16] and
      encodes them as 32 lowercase ASCII hex characters (128-bit ID). *)

  val generate_uuid_v4 : unit -> t
  (** Mints an RFC 9562 version-4 UUID
      (["xxxxxxxx-xxxx-4xxx-yxxx-xxxxxxxxxxxx"]) over 16 CSPRNG bytes. *)

  val new_trace_id : unit -> string
  (** Mints 16 non-zero CSPRNG bytes as 32 lowercase ASCII hex characters. *)

  val new_span_id : unit -> string
  (** Mints 8 non-zero CSPRNG bytes as 16 lowercase ASCII hex characters. *)

  val of_header :
    string -> (t, Camavel_db.Trace_context.request_id_error) result

  val to_string : t -> string
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit

  val of_incoming_headers :
    request_id:string option ->
    traceparent:string option ->
    unit ->
    Camavel_db.Trace_context.t
  (** Validates [request_id] and [traceparent], preserving valid upstream
      identifiers, deriving or minting a 32-hex [trace_id] and fresh 16-hex root
      [span_id], and falling back to CSPRNG [generate ()] whenever inputs are
      absent or malformed. *)

  val current : unit -> t option

  val current_or_sentinel : unit -> string
  (** Returns [to_string id] when bound in the current fiber, or ["none"]. *)

  val current_trace_context : unit -> Camavel_db.Trace_context.t option
  val with_correlation_id : t -> (unit -> 'a) -> 'a
  val with_trace_context : Camavel_db.Trace_context.t -> (unit -> 'a) -> 'a
end

module Redactor : sig
  type t

  val create : ?extra_secrets:(string * Secret.t) list -> Config.t -> t
  (** Compiles secret literal matchers (raw, standard Base64, URL-safe Base64,
      and lowercase/uppercase hex encodings of [config.app_key], optional
      [config.metrics_bearer_token], and [extra_secrets], skipping literals
      shorter than 8 bytes) alongside [Camavel_db.Database_url.redact_raw] and
      case-insensitive sensitive key matchers. *)

  val with_extra_secrets : t -> (string * Secret.t) list -> t

  val add_pattern : t -> string -> t
  (** Registers one Perl-compatible regular expression whose matches are
      replaced with ["<REDACTED>"] in free text, headers, and JSON strings.
      Raises [Invalid_argument] when the pattern does not compile. *)

  val with_patterns : t -> string list -> t
  (** Registers several patterns in order. *)

  val is_sensitive_key : string -> bool
  (** Returns [true] case-insensitively for ["authorization"],
      ["proxy-authorization"], ["cookie"], ["set-cookie"], ["x-csrf-token"],
      ["x-xsrf-token"], ["x-api-key"], and any field whose normalized
      snake/kebab/camel tokens include ["password"], ["passwd"], ["pwd"],
      ["pass"], ["secret"], ["token"], ["api_key"], ["apikey"], ["private_key"],
      or ["database_url"]. *)

  val scrub_string : t -> string -> string
  val scrub_headers : t -> (string * string) list -> (string * string) list

  val scrub_yojson : t -> Yojson.Safe.t -> Yojson.Safe.t
  (** Recursively traverses [`Assoc] and [`List] nodes, replacing values under
      [is_sensitive_key] with [`String "<REDACTED>"] and scrubbing [`String]
      leaves through [scrub_string]. *)
end

module Log : sig
  type format = Config.log_format = Json | Pretty

  val format_of_string : string -> (format, string) result
  val format_to_string : format -> string
  val level_of_string : string -> (Logs.level, string) result
  val level_to_string : Logs.level -> string
  val component_tag : string Logs.Tag.def
  val event_tag : string Logs.Tag.def
  val duration_ms_tag : float Logs.Tag.def
  val error_ref_tag : string Logs.Tag.def
  val fields_tag : (string * Yojson.Safe.t) list Logs.Tag.def

  val make_json_reporter :
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    redactor:Redactor.t ->
    output:(string -> unit) ->
    unit ->
    Logs.reporter
  (** Builds a thread- and fiber-safe single-line NDJSON [Logs.reporter]
      emitting canonical keys ["timestamp"], ["level"], ["correlationId"],
      ["traceId"], ["spanId"], ["component"], ["event"], ["message"],
      ["durationMs"], and ["fields"] (plus ["errorRef"] when present). *)

  val install :
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    redactor:Redactor.t ->
    ?format:format ->
    ?level:Logs.level ->
    ?output:(string -> unit) ->
    unit ->
    unit

  val emit :
    level:Logs.level ->
    component:string ->
    event:string ->
    ?duration_ms:float ->
    ?error_ref:string ->
    ?fields:(string * Yojson.Safe.t) list ->
    string ->
    unit

  val debug :
    component:string ->
    event:string ->
    ?duration_ms:float ->
    ?fields:(string * Yojson.Safe.t) list ->
    string ->
    unit

  val info :
    component:string ->
    event:string ->
    ?duration_ms:float ->
    ?fields:(string * Yojson.Safe.t) list ->
    string ->
    unit

  val warn :
    component:string ->
    event:string ->
    ?duration_ms:float ->
    ?fields:(string * Yojson.Safe.t) list ->
    string ->
    unit

  val error :
    component:string ->
    event:string ->
    ?duration_ms:float ->
    ?error_ref:string ->
    ?fields:(string * Yojson.Safe.t) list ->
    string ->
    unit
end

module Hooks : sig
  type http_span = {
    trace_id : string;
    span_id : string;
    parent_span_id : string option;
    sampled : bool;
    correlation_id : string;
    meth : string;
    path : string;
    status : int;
    duration_ms : float;
    error_ref : string option;
  }

  type db_span = {
    trace_id : string option;
    span_id : string;
    parent_span_id : string option;
    sampled : bool;
    correlation_id : string;
    dialect : Camavel_db.Dialect.t;
    query_name : string;
    op : string;
    in_transaction : bool;
    duration_ms : float;
    succeeded : bool;
  }

  type job_stage =
    | Enqueued
    | Claimed
    | Succeeded
    | Retried of { delay_s : float; error : string }
    | Failed_archived of { poison : bool; error : string }
    | Lease_lost
    | Released_on_shutdown

  type job_span = {
    trace_id : string;
    span_id : string;
    parent_span_id : string option;
    sampled : bool;
    correlation_id : string;
    worker_id : string option;
    job_id : int64;
    queue : string;
    job_name : string;
    attempt : int;
    duration_ms : float option;
    stage : job_stage;
  }

  type t = {
    on_http_request : http_span -> unit;
    on_db_query : db_span -> unit;
    on_job_lifecycle : job_span -> unit;
  }

  val noop : t
  val compose : t -> t -> t
end

module Metrics : sig
  type pool_snapshot = {
    dialect : string;
    max_size : int;
    in_use : int;
    idle : int;
    active_txs : int;
    poisoned_total : int;
    saturation_ratio : float;
  }

  type queue_snapshot = { ready_depth : int; oldest_lag_seconds : float }

  type snapshot = {
    uptime_seconds : float;
    http_requests_in_flight : int;
    http_requests_2xx_total : int;
    http_requests_3xx_total : int;
    http_requests_4xx_total : int;
    http_requests_5xx_total : int;
    http_request_duration_ms_total : float;
    http_unhandled_exceptions_total : int;
    db_queries_total : int;
    db_query_errors_total : int;
    db_query_duration_ms_total : float;
    jobs_enqueued_total : int;
    jobs_in_flight : int;
    jobs_succeeded_total : int;
    jobs_retried_total : int;
    jobs_failed_total : int;
    pool : pool_snapshot option;
    queue : queue_snapshot option;
  }

  val snapshot_to_yojson : snapshot -> Yojson.Safe.t
  (** Emits [{"schemaVersion": 1, ...}] JSON metrics snapshot. *)

  val snapshot_to_prometheus : snapshot -> string
  (** Emits Prometheus text exposition format [0.0.4] with [# HELP] and [# TYPE]
      declarations for every counter and gauge. *)
end

type t

val create :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  config:Config.t ->
  ?hooks:Hooks.t ->
  unit ->
  t

val redactor : t -> Redactor.t

val set_hooks : t -> Hooks.t -> unit
(** Atomically swaps the [Hooks.t] record without locks. *)

val add_hooks : t -> Hooks.t -> unit
val uptime_seconds : t -> float
val record_unhandled_exception : t -> error_ref:string -> unit

val install_process_hooks : t -> unit
(** Installs [Camavel_db.Observer.set_telemetry_hook] and
    [Camavel_db.Jobs.set_enqueue_hook] so every database query and job enqueue
    emits redacted logs, [Hooks.db_span] / [Hooks.job_span] events, and atomic
    metrics updates automatically. *)

val metrics_snapshot :
  ?pool:Camavel_db.Pool.t ->
  ?include_queue_lag:bool ->
  ?queue_lag_timeout_s:float ->
  t ->
  Metrics.snapshot

val http_middleware : ?log_probes:bool -> t -> Camavel_http.Middleware.t
(** Outer HTTP middleware (wrapping [Error_boundary.wrap]): 1. Resolves
    [Trace_context.t] via [Correlation_id.of_incoming_headers]. 2. Increments
    [http_requests_in_flight] and binds [Trace_context.t] in [Eio.Fiber.key]
    across [next req] (decrementing [http_requests_in_flight] inside
    [Fun.protect] on normal return, exception, or cancellation). 3. Echoes
    [X-Request-Id: <correlation_id>] on the returned [Response.t], reads
    optional [X-Error-Ref] from the response if a [500] occurred, updates
    status-class and duration counters, invokes [hooks.on_http_request], and
    logs ["http.request.completed"] (skipping ["/healthz"] and ["/readyz"] at
    [info] level when [log_probes = false], default [false]). *)

val worker_around_handler :
  t ->
  Camavel_db.Jobs.job_record ->
  (unit -> (unit, string) result) ->
  (unit, string) result
(** Extracts ["_camavel_meta"] from [job_record.payload_json] (or mints a fresh
    trace context when absent), allocates a child 16-hex [span_id], binds the
    restored [correlation_id] and [trace_id] in [Eio.Fiber.key], emits
    [Hooks.Claimed], increments/decrements [jobs_in_flight] in [Fun.protect],
    and runs the job handler closure. *)

val worker_on_job_event : t -> Camavel_db.Worker.job_event -> unit
(** Updates [jobs_succeeded_total], [jobs_retried_total], and
    [jobs_failed_total], invokes [hooks.on_job_lifecycle], and logs structured
    worker completion or retry records carrying the job's originating
    [correlationId]. *)
