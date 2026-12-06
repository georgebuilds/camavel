(** Defense-in-depth CSRF verification combining [Sec-Fetch-Site],
    [Origin]/[Referer] checks, and constant-time session token validation. *)

(** {1 Types and operations} *)

type token

type policy =
  | Enforce
  | Exempt_stateless
      (** Reserved strictly for routes that do not read a Principal from browser
          session cookies (for example, HMAC-signed webhook endpoints).
          Session-backed [/api/*] routes remain [Enforce]. *)

type error =
  [ `Missing_token
  | `Invalid_token
  | `Origin_mismatch of string
  | `Cross_site_fetch ]

val form_field_name : string
(** Equal to ["_csrf"]. *)

val header_name : string
(** Equal to ["X-CSRF-Token"]. *)

val xsrf_header_name : string
(** Equal to ["X-XSRF-Token"]. *)

val xsrf_cookie_name : string
(** Equal to ["XSRF-TOKEN"]. *)

val token : Session.t -> token
val token_to_string : token -> string
val xsrf_cookie_header : secure:bool -> Session.t -> string

val normalize_origin : string -> string option
(** Parses ["scheme://host[:port]"], lowercases scheme and host, strips default
    ports ([:80] on [http], [:443] on [https]), and rejects paths, userinfo, or
    literal ["null"]. *)

val verify :
  allowed_origins:string list ->
  session:Session.t ->
  ?policy:policy ->
  ?form_token:string ->
  Request.t ->
  (unit, error) result
(** Permits safe methods unconditionally (and any method when
    [policy = Exempt_stateless]). On [POST], [PUT], [PATCH], [DELETE], and
    [QUERY]: 1. Rejects [Sec-Fetch-Site: cross-site] immediately with
    [`Cross_site_fetch]. 2. Validates [Origin] (rejecting ["null"]) or fallback
    [Referer] origin against normalized [allowed_origins]. If [Sec-Fetch-Site]
    is ["same-site"] and neither [Origin] nor [Referer] matches
    [allowed_origins], rejects with [`Origin_mismatch]. 3. Compares 32-byte
    SHA-256 digests of [Session.csrf_secret session] and the candidate token
    ([X-CSRF-Token], URL-decoded [X-XSRF-Token], or [form_token]) using
    [Eqaf.equal], bounding candidate length to [1..256]. *)

val error_response : Request.t -> error -> Response.t
(** Emits HTTP [419] ([Status.csrf_mismatch]) with
    [Cache-Control: no-store, private]: JSON for API/JSON/Inertia requests, and
    escaped HTML otherwise. Does not echo any expected token bytes. *)

val pp_error : Format.formatter -> error -> unit
