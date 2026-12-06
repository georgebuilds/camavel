(** Production HTTP error boundary, exception translator, correlation reference
    generator, and secret/SQL log scrubber. *)

(** {1 Types and operations} *)

type scrubbed_log_entry = {
  error_ref : string;
  correlation_id : string;
  trace_id : string option;
  span_id : string option;
  timestamp_rfc3339 : string;
  meth : string;
  path : string;
  status : int;
  exception_name : string;
  scrubbed_detail : string;
  scrubbed_backtrace : string option;
}

type scrubber = Telemetry.Redactor.t

val error_ref_header_name : string
(** Equal to ["X-Error-Ref"]. *)

val generate_error_ref : unit -> string
(** Mints 16 CSPRNG bytes via [Mirage_crypto_rng.generate 16] and returns
    ["err_" ^ hex32] (matching [^err_[0-9a-f]{32}$]). *)

val make_scrubber : Config.t -> scrubber
val with_extra_secrets : scrubber -> (string * Secret.t) list -> scrubber
val scrub_string : scrubber -> string -> string

val leak_guard_of_config :
  ?extra_secrets:(string * Secret.t) list ->
  Config.t ->
  Camavel_http.Security.Response_leak_guard.t
(** Builds a [Response_leak_guard.t] enabled in [Development] and [Test]
    environments (covering all [app_key] encodings, extra secrets, and database
    URI password literals) and [Response_leak_guard.disabled] in [Production].
*)

val to_log_json : scrubbed_log_entry -> Yojson.Safe.t

val wrap :
  app_env:Config.App_env.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  scrubber:scrubber ->
  ?telemetry:Telemetry.t ->
  ?on_log:(scrubbed_log_entry -> unit) ->
  Camavel_http.Middleware.handler ->
  Camavel_http.Middleware.handler
(** Catches domain/HTTP boundary exceptions while re-raising
    [Eio.Cancel.Cancelled _] untouched:
    - Re-raises [Response_leak_guard.Secret_leak_detected] in [Development] and
      [Test] modes so leak traps fail tests immediately.
    - [Camavel_http.Request.Payload_too_large] -> [413 Content Too Large] +
      [Connection: close].
    - [Gate.Forbidden err] -> [Gate.to_response req err] ([403]).
    - [Camavel_db.Error.Record_not_found _] -> [404 Not Found].
    - Any other uncaught exception [exn]: 1. Captures
      [Printexc.get_raw_backtrace ()] immediately as the first operation in the
      exception handler. 2. Mints [error_ref = generate_error_ref ()] and
      resolves [correlation_id] from [Telemetry.Correlation_id.current ()]
      (minting one if unbound). 3. Scrubs [Printexc.to_string exn] and the raw
      backtrace via [scrubber], records [Telemetry.record_unhandled_exception]
      when [telemetry] is supplied, logs via
      [Telemetry.Log.error ~component:"http.error_boundary"
       ~event:"http.unhandled_exception" ~error_ref], and invokes [on_log]. 4.
      Attaches [X-Error-Ref: <error_ref>], [X-Request-Id: <correlation_id>], and
      [Cache-Control: no-store, private], and renders: * In
      [App_env.Production]:
    - JSON / Inertia requests ([/api/*], [Accept: application/json], or
      [X-Inertia: true]): HTTP [500] JSON containing strictly
      [{"error": "internal_server_error", "errorRef": error_ref,
       "correlationId": correlation_id}].
    - Browser HTML requests: HTTP [500] escaped HTML document built with
      [Camavel_html] showing only a generic error title, [errorRef], and
      [correlationId] (omitting exception names, stack traces, SQL text, and
      configuration values). * In [App_env.Development | App_env.Test]: HTTP
      [500] diagnostic JSON or HTML including [errorRef], [correlationId], and
      scrubbed exception details (still redacting [Secret.t] and
      [Database_url.t]). *)
