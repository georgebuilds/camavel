(** First-class direct-style Eio outbound HTTP/1.1 client with per-request
    deadlines, response body byte caps, automatic [Secret.t] redaction,
    caller-supplied HTTPS transport, and deterministic [Fake] stubbing. *)

(** {1 Types} *)

type https_wrapper =
  Uri.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t
(** TLS flow wrapper matching [Cohttp_eio.Client.make ~https],
    [Camavel_driver_s3.S3_driver.make ~https],
    [Camavel_driver_smtp.Http_mail_driver.make ~https], and
    [Camavel_driver_tls.https_wrapper]. Keeping this parameter caller-supplied
    keeps [camavel_http] completely free of TLS and X.509 dependencies. *)

type multipart_part =
  | Field of { name : string; value : string }
  | File of {
      name : string;
      filename : string;
      content_type : string option;
      content : string;
    }

type response = { status : Status.t; headers : Headers.t; body : string }

type recorded_request = {
  meth : Method.t;
  url : string;
  headers : Headers.t;
  body : string;
}

type error =
  | Invalid_url of { url : string; reason : string }
  | Https_not_configured of { url : string }
  | Timeout of { url : string; timeout_s : float }
  | Response_too_large of {
      url : string;
      status : Status.t;
      max_bytes : int;
      observed_bytes : int;
    }
  | Transport_error of { url : string; reason : string }
  | Invalid_json of { url : string; status : Status.t; reason : string }

val pp_error : Format.formatter -> error -> unit
val error_to_string : error -> string

(** {1 Defaults and utilities} *)

val default_timeout_s : float
(** Default per-request deadline ([30.0] seconds). *)

val default_max_response_bytes : int
(** Default response body ceiling ([10_485_760] bytes / 10 MiB). *)

val redact : secrets:Secret.t list -> string -> string
(** Scrubs raw, percent-encoded, and Base64 (standard and URL-safe) encodings of
    every secret in [secrets] with [Secret.redacted]. *)

val encode_form : (string * string) list -> string
(** Encodes key/value fields as [application/x-www-form-urlencoded]. *)

val encode_multipart :
  ?boundary:string -> multipart_part list -> string * string
(** Returns [(content_type_header, encoded_body)] formatted with CRLF boundaries
    and RFC 7578 escaped parameters. When [?boundary] is omitted, generates a
    128-bit CSPRNG boundary. Raises [Invalid_argument] if a caller-supplied
    boundary is empty, exceeds 70 bytes, or contains invalid characters. *)

val response_json :
  ?url:string ->
  ?redact_secrets:Secret.t list ->
  response ->
  (Yojson.Safe.t, error) result
(** Parses [response.body] as JSON and scrubs [redact_secrets] from any parse
    error string. *)

val is_success : response -> bool
(** [true] when [200 <= response.status && response.status < 300]. *)

(** {1 Client construction and requests} *)

type t

val make :
  net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?https:https_wrapper ->
  ?base_url:string ->
  ?default_headers:(string * string) list ->
  ?secret_headers:(string * Secret.t) list ->
  ?bearer_token:Secret.t ->
  ?basic_auth:string * Secret.t ->
  ?redact_secrets:Secret.t list ->
  ?timeout_s:float ->
  ?max_response_bytes:int ->
  unit ->
  t
(** Creates an HTTP/1.1 client backed by [Cohttp_eio.Client]. Supply [~https]
    (for example [Camavel_driver_tls.https_wrapper ()]) to enable [https://]
    requests; omitting [~https] fails closed with [Https_not_configured] on any
    [https://] target.

    When [?base_url] is set, the client sends [?bearer_token], [?basic_auth],
    [?secret_headers] and any [Authorization], [Proxy-Authorization] or [Cookie]
    entry of [?default_headers] only to the origin (scheme, host and port) of
    [base_url]. A request for an absolute URL on another origin must pass its
    own credentials. A client without [?base_url] sends its defaults with every
    request.

    All secrets provided via [?bearer_token], [?basic_auth], [?secret_headers],
    and [?redact_secrets] are automatically scrubbed from every returned
    [error]. Raises [Invalid_argument] if [timeout_s] is not finite and
    positive, [max_response_bytes < 0], [base_url] is invalid, or headers
    contain control characters. *)

val request :
  t ->
  ?headers:(string * string) list ->
  ?secret_headers:(string * Secret.t) list ->
  ?bearer_token:Secret.t ->
  ?basic_auth:string * Secret.t ->
  ?redact_secrets:Secret.t list ->
  ?timeout_s:float ->
  ?max_response_bytes:int ->
  ?body:string ->
  Method.t ->
  string ->
  (response, error) result
(** Dispatches a single HTTP/1.1 request under a scoped [Eio.Switch.run] and
    [Eio.Time.with_timeout]. Re-raises [Eio.Cancel.Cancelled] when the caller's
    parent switch is cancelled rather than converting cancellations into
    [Timeout] or [Transport_error]. *)

val get :
  t ->
  ?headers:(string * string) list ->
  ?secret_headers:(string * Secret.t) list ->
  ?bearer_token:Secret.t ->
  ?basic_auth:string * Secret.t ->
  ?redact_secrets:Secret.t list ->
  ?timeout_s:float ->
  ?max_response_bytes:int ->
  string ->
  (response, error) result

val head :
  t ->
  ?headers:(string * string) list ->
  ?secret_headers:(string * Secret.t) list ->
  ?bearer_token:Secret.t ->
  ?basic_auth:string * Secret.t ->
  ?redact_secrets:Secret.t list ->
  ?timeout_s:float ->
  ?max_response_bytes:int ->
  string ->
  (response, error) result

val delete :
  t ->
  ?headers:(string * string) list ->
  ?secret_headers:(string * Secret.t) list ->
  ?bearer_token:Secret.t ->
  ?basic_auth:string * Secret.t ->
  ?redact_secrets:Secret.t list ->
  ?timeout_s:float ->
  ?max_response_bytes:int ->
  ?body:string ->
  string ->
  (response, error) result

val post_json :
  t ->
  ?headers:(string * string) list ->
  ?secret_headers:(string * Secret.t) list ->
  ?bearer_token:Secret.t ->
  ?basic_auth:string * Secret.t ->
  ?redact_secrets:Secret.t list ->
  ?timeout_s:float ->
  ?max_response_bytes:int ->
  string ->
  Yojson.Safe.t ->
  (response, error) result

val put_json :
  t ->
  ?headers:(string * string) list ->
  ?secret_headers:(string * Secret.t) list ->
  ?bearer_token:Secret.t ->
  ?basic_auth:string * Secret.t ->
  ?redact_secrets:Secret.t list ->
  ?timeout_s:float ->
  ?max_response_bytes:int ->
  string ->
  Yojson.Safe.t ->
  (response, error) result

val patch_json :
  t ->
  ?headers:(string * string) list ->
  ?secret_headers:(string * Secret.t) list ->
  ?bearer_token:Secret.t ->
  ?basic_auth:string * Secret.t ->
  ?redact_secrets:Secret.t list ->
  ?timeout_s:float ->
  ?max_response_bytes:int ->
  string ->
  Yojson.Safe.t ->
  (response, error) result

val post_form :
  t ->
  ?headers:(string * string) list ->
  ?secret_headers:(string * Secret.t) list ->
  ?bearer_token:Secret.t ->
  ?basic_auth:string * Secret.t ->
  ?redact_secrets:Secret.t list ->
  ?timeout_s:float ->
  ?max_response_bytes:int ->
  string ->
  (string * string) list ->
  (response, error) result

val post_multipart :
  t ->
  ?headers:(string * string) list ->
  ?secret_headers:(string * Secret.t) list ->
  ?bearer_token:Secret.t ->
  ?basic_auth:string * Secret.t ->
  ?redact_secrets:Secret.t list ->
  ?timeout_s:float ->
  ?max_response_bytes:int ->
  ?boundary:string ->
  string ->
  multipart_part list ->
  (response, error) result

(** {1 Deterministic in-memory stubbing} *)

module Fake : sig
  type handle

  type stub_outcome =
    | Respond of response
    | Fail of error
    | Raise of exn
        (** Simulates an unexpected transport exception so callers can verify
            secret redaction through the client's exception boundary. *)

  val response :
    ?status:Status.t -> ?headers:(string * string) list -> string -> response

  val json_response :
    ?status:Status.t ->
    ?headers:(string * string) list ->
    Yojson.Safe.t ->
    response

  val make :
    ?clock:float Eio.Time.clock_ty Eio.Resource.t ->
    ?base_url:string ->
    ?default_headers:(string * string) list ->
    ?secret_headers:(string * Secret.t) list ->
    ?bearer_token:Secret.t ->
    ?basic_auth:string * Secret.t ->
    ?redact_secrets:Secret.t list ->
    ?timeout_s:float ->
    ?max_response_bytes:int ->
    ?strict:bool ->
    unit ->
    handle
  (** Creates an in-memory fake transport that records every request and runs
      the same URL validation, header merging, response byte-cap checks,
      optional Eio timeout enforcement, and secret redaction as the live
      transport. When [strict = true] (the default), unmatched requests return
      [Error (Transport_error ...)] instead of performing network I/O. *)

  val client : handle -> t
  (** Returns a [Client.t] backed by [handle]. *)

  val stub :
    handle ->
    ?meth:Method.t ->
    ?url_prefix:string ->
    ?url_exact:string ->
    (recorded_request -> stub_outcome) ->
    unit

  val stub_sequence :
    handle ->
    ?meth:Method.t ->
    ?url_prefix:string ->
    ?url_exact:string ->
    stub_outcome list ->
    unit

  val stub_json :
    handle ->
    ?meth:Method.t ->
    ?url_prefix:string ->
    ?url_exact:string ->
    ?status:Status.t ->
    ?headers:(string * string) list ->
    Yojson.Safe.t ->
    unit

  val stub_error :
    handle ->
    ?meth:Method.t ->
    ?url_prefix:string ->
    ?url_exact:string ->
    error ->
    unit

  val recorded : handle -> recorded_request list
  (** Returns all recorded requests in chronological order. *)

  val clear_recorded : handle -> unit
  val reset : handle -> unit
end
