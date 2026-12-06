(** Eio RFC 5321/5322 SMTP mail driver with STARTTLS, implicit TLS, and AUTH
    PLAIN authentication. *)

(** {1 Types and operations} *)

type tls_mode =
  | Starttls_required
      (** Port 587 default: connects TCP, reads 220, sends [EHLO], requires
          [250-STARTTLS], sends [STARTTLS], verifies empty pre-TLS read buffer,
          runs [Tls_transport.upgrader], and re-sends [EHLO] over TLS. *)
  | Implicit_tls
      (** Port 465 mode: runs [Tls_transport.upgrader] immediately on TCP
          connect before reading the server's 220 greeting and sending [EHLO].
      *)
  | Cleartext_local_only
      (** Local relay / test mode without TLS. Refuses [AUTH PLAIN] on
          non-loopback hosts unless [allow_insecure_cleartext_auth = true]. *)

type auth = Plain of { username : string; password : Camavel.Secret.t }

module Config : sig
  type t = {
    host : string;
    port : int;
    tls_mode : tls_mode;
    ehlo_domain : string;
    auth : auth option;
    allow_insecure_cleartext_auth : bool;
    command_timeout_s : float;
  }

  val make :
    host:string ->
    ?port:int ->
    ?tls_mode:tls_mode ->
    ?ehlo_domain:string ->
    ?auth:auth ->
    ?allow_insecure_cleartext_auth:bool ->
    ?command_timeout_s:float ->
    unit ->
    (t, Camavel.Config.Boot_error.t) result
  (** Defaults: [tls_mode = Starttls_required], [port = 587] (or [465] when
      [Implicit_tls], [25] when [Cleartext_local_only]),
      [ehlo_domain = "localhost"], [allow_insecure_cleartext_auth = false],
      [command_timeout_s = 15.0]. Rejects ['\r'], ['\n'], ['\x00'], and
      whitespace in [host], [ehlo_domain], and [username]. *)

  val decode :
    Camavel.Config.Source.t -> (t, Camavel.Config.Boot_error.t) result
  (** Decodes [SMTP_HOST], [SMTP_PORT], [SMTP_TLS_MODE]
      (["starttls" | "implicit_tls" | "cleartext_local"]), [SMTP_EHLO_DOMAIN],
      optional [SMTP_USERNAME] + [SMTP_PASSWORD],
      [SMTP_ALLOW_INSECURE_CLEARTEXT_AUTH], and [SMTP_COMMAND_TIMEOUT_S]. *)

  val pp : Format.formatter -> t -> unit
end

type t

val make :
  config:Config.t ->
  net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?tls_upgrader:Tls_transport.upgrader ->
  unit ->
  t

val encode_auth_plain :
  username:string -> password:Camavel.Secret.t -> (string, string) result
(** Encodes ["\x00" ^ username ^ "\x00" ^ Secret.expose_for_crypto password] via
    [Base64.encode_string], rejecting NUL or CRLF bytes inside [username] or
    [password]. *)

include Camavel.Mail.Driver.S with type driver := t
