(** Pure-OCaml, zero-TLS-dependency PEM and ASN.1 DER certificate preflight
    checker backing [Camavel.Config_check] and [camavel config:check]. *)

(** {1 Types and operations} *)

type preflight_error = {
  code : string;
  key : string;
  message : string;
  remediation : string option;
}

type preflight_result =
  | Ok of { not_before : Ptime.t; not_after : Ptime.t }
  | Error of preflight_error

val verify_pem_strings :
  cert_pem:string ->
  key_pem:string ->
  min_days:int ->
  now:Ptime.t ->
  preflight_result
(** Pure verification over already-loaded PEM strings: parses PEM armor, decodes
    the leaf X.509 v3 DER [TBSCertificate.validity] ([UTCTime] and
    [GeneralizedTime]) against [now] and [min_days], and checks public-key
    equality between the private key and the leaf certificate. *)

val verify :
  cert_path:string ->
  key_path:string ->
  min_days:int ->
  now:Ptime.t ->
  preflight_result
(** Reads [cert_path] and [key_path] from disk and runs {!verify_pem_strings}.
    Returns deterministic error codes: [tls_cert_missing], [tls_key_missing],
    [tls_pem_invalid], [tls_key_cert_mismatch], [tls_cert_expired],
    [tls_cert_not_yet_valid], or [tls_cert_expiring_soon]. *)
