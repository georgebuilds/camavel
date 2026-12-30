(** Public umbrella module for [camavel_driver_tls], Camavel's optional isolated
    pure-OCaml OCaml-TLS HTTPS listener and outbound client TLS overlay. *)

(** {1 Modules} *)

module Tls_config = Tls_config
module Cert_reloader = Cert_reloader
module Http_redirect = Http_redirect
module Preflight = Preflight
module Server = Server
module Client_tls = Client_tls

(** {1 Outbound HTTPS convenience helper} *)

val https_wrapper :
  ?alpn_protocols:string list ->
  unit ->
  (Camavel_http.Client.https_wrapper, Client_tls.error) result
(** Constructs a hardened TLS 1.2/1.3 [https_wrapper] backed by the operating
    system's CA trust store ([ca-certs]) and [tls-eio]. Plugs directly into
    [Camavel_http.Client.make ~https],
    [Camavel_driver_s3.S3_driver.make ~https],
    [Camavel_driver_smtp.Http_mail_driver.make ~https], and
    [Camavel_driver_oauth.Oauth_client.create ~https]. *)

(** {1 SMTP and Redis TLS} *)

val tls_upgrader :
  unit ->
  ( sw:Eio.Switch.t ->
    host:string ->
    Client_tls.flow ->
    (Client_tls.flow, string) result,
    Client_tls.error )
  result
(** Constructs a verified TLS 1.2/1.3 upgrader backed by the operating system's
    CA trust store (honoring [SSL_CERT_FILE]) without offering ALPN protocols.
    Pass it as [~tls_upgrader] to [Camavel_driver_smtp.Smtp_driver.make] for
    STARTTLS or implicit TLS, and to [Camavel_driver_redis.Redis_client.create]
    for [rediss://]. *)
