(** Opt-in external Node.js Inertia v3 SSR sidecar client with bounded Eio
    timeout, circuit breaker, XSS-safe single-script sanitization, and graceful
    client-side fallback. *)

(** {1 Types} *)

type transport =
  | Http_loopback of { host : string; port : int; path : string }
  | Unix_socket of { socket_path : string; path : string }

type failure_reason =
  | Timeout of { timeout_ms : int }
  | Transport_error of string
  | Http_status of int
  | Response_too_large of { max_bytes : int }
  | Invalid_json of string
  | Malformed_body of string
  | Circuit_open

type circuit_state = Closed | Open | Half_open

type fallback_event = {
  reason : failure_reason;
  component : string;
  url : string;
  duration_ms : float;
  circuit_state : circuit_state;
}

type outcome =
  | Rendered of Root_view.ssr_payload
  | Skipped
  | Fallback of fallback_event

type config

(** {1 Defaults and transport validation} *)

val default_timeout_ms : int
(** Equal to [250]. *)

val default_max_response_bytes : int
(** Equal to [2_097_152] (2 MiB). *)

val parse_transport : ?allow_remote:bool -> string -> (transport, string) result
(** Parses [CAMAVEL_INERTIA_SSR_URL]. Accepts [http://127.0.0.1:<port>/render],
    [http://localhost:<port>/render], [http://[::1]:<port>/render], and
    [unix:///abs/path/inertia-ssr.sock] (defaulting HTTP path to ["/render"]).
    Rejects non-loopback hosts unless [allow_remote = true], and rejects
    [https://] (sidecars run over local loopback or Unix socket). *)

(** {1 Constructors and operations} *)

val make :
  net:_ Eio.Net.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  transport:transport ->
  ?timeout_ms:int ->
  ?max_response_bytes:int ->
  ?failure_threshold:int ->
  ?cooldown_ms:int ->
  ?exclude_prefixes:string list ->
  ?on_fallback:(fallback_event -> unit) ->
  unit ->
  config
(** Builds an SSR sidecar configuration with an embedded atomic circuit breaker
    (defaults: [timeout_ms = 250], [max_response_bytes = 2_097_152],
    [failure_threshold = 3], [cooldown_ms = 10_000]). *)

val make_with_dispatcher :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?timeout_ms:int ->
  ?max_response_bytes:int ->
  ?failure_threshold:int ->
  ?cooldown_ms:int ->
  ?exclude_prefixes:string list ->
  ?on_fallback:(fallback_event -> unit) ->
  (Yojson.Safe.t -> (int * string, string) result) ->
  config
(** Deterministic in-process test constructor for unit and golden fixture runs
    without requiring a live Node.js process. *)

val sanitize_ssr_body : app_id:string -> string -> (string, string) result
(** Strips any [@inertiajs/core] [buildSSRBody]-emitted
    [<script ... data-page="<app_id>" ...>...</script>] segment, verifies the
    remaining HTML begins with [<div] carrying [id="<app_id>"] and ends with
    [</div>], rejects any remaining [data-page=] script tags, and returns the
    cleaned root [<div>] HTML. *)

val render :
  config ->
  app_id:string ->
  component:string ->
  url:string ->
  Yojson.Safe.t ->
  outcome
(** Calls [POST /render] with [page_json] under [Eio.Time.with_timeout], updates
    the circuit breaker, validates [{ "head": string[], "body": string }] via
    [sanitize_ssr_body], and triggers [on_fallback] on any failure. *)

val health_check : config -> (unit, failure_reason) result
(** Sends [GET /health] to the configured sidecar and expects HTTP [200] with
    [{"status": "OK"}]. *)

val circuit_state : config -> circuit_state
val reason_to_string : failure_reason -> string
