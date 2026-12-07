(** Authoritative [X509] preflight verifier pluggable into
    [Camavel.Config_check.evaluate ~tls_verifier]. *)

(** {1 API} *)

val verify :
  cert_path:string ->
  key_path:string ->
  min_days:int ->
  now:Ptime.t ->
  Camavel.Config_check.tls_preflight_result
