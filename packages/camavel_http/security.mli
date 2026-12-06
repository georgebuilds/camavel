(** Browser security response headers (CSP, conditional HSTS, framing guards)
    and outbound secret-leak scrubbing middleware. *)

(** {1 Modules and types} *)

module Headers_policy : sig
  type frame_options = Deny | Sameorigin

  type t = {
    content_security_policy : string;
    frame_options : frame_options;
    referrer_policy : string;
    nosniff : bool;
    hsts_max_age_s : int;
    hsts_include_subdomains : bool;
    force_https_assumed : bool;
  }

  val default :
    ?csp_override:string ->
    ?dev_vite_origin:string ->
    ?hsts_max_age_s:int ->
    ?force_https_assumed:bool ->
    unit ->
    t
  (** Constructs baseline security headers:
      - Production CSP (when [dev_vite_origin] is [None] and [csp_override] is
        [None]):
        ["default-src 'self'; base-uri 'self'; frame-ancestors 'none';
         form-action 'self'; object-src 'none'; script-src 'self'; style-src
         'self'; img-src 'self' data: blob:; font-src 'self'; connect-src
         'self'"].
      - Development CSP (when [dev_vite_origin = Some origin]): permits [origin]
        and its [ws://] / [wss://] counterpart in [script-src], [style-src]
        (with ['unsafe-inline'] strictly in development for Vite HMR style
        tags), and [connect-src].
      - [frame_options = Deny],
        [referrer_policy = "strict-origin-when-cross-origin"], [nosniff = true],
        [hsts_max_age_s = 31_536_000], [hsts_include_subdomains = true]. *)

  val apply : t -> Request.t -> Response.t -> Response.t
  (** Sets baseline security headers (preserving a route-specific
      [Content-Security-Policy] or [Cache-Control] if already set by the
      handler) and appends [Strict-Transport-Security] strictly when
      [hsts_max_age_s > 0] and ([Trusted_proxy.is_https req] or
      [force_https_assumed]). *)
end

module Response_leak_guard : sig
  exception Secret_leak_detected of { marker : string }

  type t

  val disabled : t

  val create : sensitive_literals:(string * string) list -> unit -> t
  (** Registers non-empty [(label, secret_bytes)] pairs (minimum 8 bytes each,
      such as raw/base64/hex [APP_KEY] representations and database password
      tokens) to scan in development and test mode. *)

  val inspect_exn : t -> Response.t -> unit
  (** Scans non-binary [Body.String] payloads and header values (excluding
      [Set-Cookie] encrypted session tokens); raises
      [Secret_leak_detected { marker = label }] if any registered secret literal
      appears verbatim. *)
end

type config = {
  trusted_proxies : Trusted_proxy.t;
  headers : Headers_policy.t;
  default_max_body_bytes : int;
  leak_guard : Response_leak_guard.t;
}

val middleware : config -> Middleware.t
(** Composes [Trusted_proxy.middleware], default [Middleware.with_body_cap],
    [Headers_policy.apply], [Set-Cookie] private cache protection, and
    [Response_leak_guard.inspect_exn]. *)
