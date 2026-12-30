(** Optional HTTP-to-HTTPS [308 Permanent Redirect] listener sharing the server
    shutdown promise. *)

(** {1 API} *)

val make_handler :
  ?canonical_host:string ->
  ?allowed_hosts:string list ->
  https_port:int ->
  unit ->
  Camavel_http.Middleware.handler
(** Emits [308 Permanent Redirect] with
    [Location: https://<host>[:port]<raw_target>] preserving request method and
    body. Rejects missing or untrusted [Host] headers with [400 Bad Request]
    when [canonical_host] is absent to prevent open-redirect Host header
    injection. *)

val for_server :
  Cert_reloader.t ->
  ?canonical_host:string ->
  https_port:int ->
  unit ->
  Camavel_http.Middleware.handler
(** Without a canonical host, accepts only names on currently loaded
    certificates. *)
