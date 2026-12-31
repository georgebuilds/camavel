(** Development-only [/_dev/mail] HTML and JSON mailbox inspector (returns 404
    in production). *)

(** {1 API} *)

val handler :
  config:Config.t ->
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  ?load_session:(Camavel_http.Request.t -> Camavel_http.Session.t) ->
  ?allow_remote_dev:bool ->
  unit ->
  Camavel_http.handler
(** Serves [GET /_dev/mail], [GET /_dev/mail/:id] (including
    [?tab=html|text|headers] and [?format=eml|json]), and [DELETE /_dev/mail]
    (plus [POST /_dev/mail/clear] with [_method=DELETE] and CSRF verification
    when [load_session] is supplied). Restricts access to direct loopback
    clients unless [allow_remote_dev = true]: requests that carry a proxy
    forwarding header ([Forwarded], [X-Forwarded-*] or [X-Real-IP]) are refused
    as well, because the proxy's address is not the client's. Unconditionally
    returns [404 Not Found] with [Cache-Control: no-store] and does not perform
    any filesystem operations whenever [config.app_env = Production]. *)

val router_entries :
  config:Config.t ->
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  ?load_session:(Camavel_http.Request.t -> Camavel_http.Session.t) ->
  ?allow_remote_dev:bool ->
  unit ->
  'env Camavel_http.Router.entry list
(** Returns [[]] when [config.app_env = Production], and
    [[Router.mount ~prefix:"/_dev/mail" (handler ...)]] otherwise. *)
