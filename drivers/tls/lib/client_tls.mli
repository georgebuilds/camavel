(** Hardened pure-OCaml OCaml-TLS outbound HTTPS client wrapper backed by
    [tls-eio] and [ca-certs] for [Camavel_http.Client], [Camavel_driver_s3],
    [Camavel_driver_smtp], and [Camavel_driver_oauth]. *)

(** {1 Types and errors} *)

type error =
  | Ca_certs_unavailable of string
  | File_unreadable of { path : string; reason : string }
  | Invalid_ca_pem of string
  | Empty_ca_bundle
  | Tls_config_error of string

val pp_error : Format.formatter -> error -> unit
val error_to_string : error -> string

type t

(** {1 Constructors} *)

val system_default :
  ?alpn_protocols:string list ->
  ?ciphers:Tls.Ciphersuite.ciphersuite list ->
  unit ->
  (t, error) result
(** Builds a TLS 1.2/1.3 client configuration using the operating system's root
    CA trust store via [Ca_certs.authenticator] (honoring [SSL_CERT_FILE],
    [NIX_SSL_CERT_FILE], and [OCAML_EXTRA_CA_CERTS]). Defaults to
    [alpn_protocols = ["http/1.1"]] and [ciphers = Tls_config.allowed_ciphers].
*)

val of_ca_pem :
  ?now:(unit -> Ptime.t option) ->
  ?alpn_protocols:string list ->
  ?ciphers:Tls.Ciphersuite.ciphersuite list ->
  string ->
  (t, error) result
(** Builds a TLS 1.2/1.3 client configuration anchored to one or more
    PEM-encoded CA certificates. Useful for private PKIs and offline integration
    tests. *)

val of_ca_file :
  ?now:(unit -> Ptime.t option) ->
  ?alpn_protocols:string list ->
  ?ciphers:Tls.Ciphersuite.ciphersuite list ->
  string ->
  (t, error) result
(** Reads a PEM CA bundle from [path] and delegates to {!of_ca_pem}. *)

val of_authenticator :
  ?alpn_protocols:string list ->
  ?ciphers:Tls.Ciphersuite.ciphersuite list ->
  X509.Authenticator.t ->
  (t, error) result
(** Builds a hardened TLS 1.2/1.3 client configuration around an explicit
    [X509.Authenticator.t]. *)

val of_tls_config : Tls.Config.client -> t
val tls_config : t -> Tls.Config.client

(** {1 Flow wrapping} *)

val wrap_flow : t -> Camavel_http.Client.https_wrapper
(** Upgrades an Eio TCP flow to an authenticated TLS 1.2/1.3 client flow using
    the hostname (SNI + DNS SAN) or IP address (IP SAN) extracted from [uri].
    Fails closed with [Invalid_argument] when [uri] has no valid host. *)

val https_wrapper : t -> Camavel_http.Client.https_wrapper
(** Alias for {!wrap_flow} matching the [?https] argument of
    [Camavel_http.Client.make], [Camavel_driver_s3.S3_driver.make],
    [Camavel_driver_smtp.Http_mail_driver.make], and
    [Camavel_driver_oauth.Oauth_client.create]. *)

(** {1 STARTTLS and non-HTTP protocols} *)

type flow = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

val upgrader :
  t -> sw:Eio.Switch.t -> host:string -> flow -> (flow, string) result
(** [upgrader t] matches the [?tls_upgrader] argument of
    [Camavel_driver_smtp.Smtp_driver.make] and
    [Camavel_driver_redis.Redis_client.create]. It performs a TLS 1.2/1.3 client
    handshake over an open connection, verifying the certificate chain and that
    the certificate covers [host] (a DNS name or an IP address). A failed
    handshake or an invalid [host] returns [Error], and cancellation is
    re-raised. Build [t] with [~alpn_protocols:[]], because the default offers
    [http/1.1]; {!Camavel_driver_tls.tls_upgrader} does this for you. *)
