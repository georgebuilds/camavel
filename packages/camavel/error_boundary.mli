(* MIT License. Production HTTP error boundary, exception translator, and secret/SQL log scrubber. *)

type scrubbed_log_entry = {
  error_id : string;
  timestamp_rfc3339 : string;
  meth : string;
  path : string;
  status : int;
  exception_name : string;
  scrubbed_detail : string;
  scrubbed_backtrace : string option;
}

type scrubber

val make_scrubber : Config.t -> scrubber
(** Compiles redaction patterns covering: 1. Raw, standard Base64, URL-safe
    Base64, and lowercase/uppercase hex forms of [Config.t.app_key]
    ([Secret.t]). 2. Additional secrets registered via [with_extra_secrets] and
    password components of [Config.t.database_url]. 3. URI userinfo credentials
    and sensitive query keys via [Camavel_db.Database_url.redact_raw]. 4. SQL
    statements ([SELECT ... FROM], [INSERT INTO ...], [UPDATE ... SET],
    [DELETE FROM ...], [WITH ... SELECT]) collapsed to ["<REDACTED_SQL>"]. 5.
    [Cookie], [Set-Cookie], [Authorization], [X-CSRF-Token], and [X-XSRF-Token]
    header values replaced with ["<REDACTED>"]. *)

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
(** Structured JSON log object ([{"schemaVersion": 1, "level": "error", ...}])
    guaranteed free of raw [Secret.t] and [Database_url.t] credentials. *)

val wrap :
  app_env:Config.App_env.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  scrubber:scrubber ->
  ?on_log:(scrubbed_log_entry -> unit) ->
  Camavel_http.handler ->
  Camavel_http.handler
(** Outer HTTP boundary:
    - Re-raises [Eio.Cancel.Cancelled] immediately without logging a 500 error.
    - Re-raises [Response_leak_guard.Secret_leak_detected] in [Development] and
      [Test] modes so leak traps fail tests immediately.
    - Translates [Camavel_http.Payload_too_large] -> [413 Content Too Large]
      with [Connection: close].
    - Translates [Gate.Forbidden err] -> [Gate.to_response req err] ([403]).
    - Translates [Camavel_db.Error.Record_not_found _] -> [404 Not Found].
    - Catches all other exceptions, generates CSPRNG correlation ID
      ["err_<32-hex>"], invokes [on_log] with a [scrubbed_log_entry], sets
      [X-Error-Id: err_<32-hex>] and [Cache-Control: no-store, private], and: *
      When [app_env = Production]: returns a static generic [500] JSON or HTML
      body containing only ["An unexpected error occurred."] and [errorId],
      omitting exception names, stack traces, SQL text, and config values. *
      When [app_env = Development | Test]: returns scrubbed diagnostic details
      with [Secret.t] and [Database_url.t] material replaced by ["<REDACTED>"].
*)
