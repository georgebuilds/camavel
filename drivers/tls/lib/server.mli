(** Proxy-free pure-OCaml HTTPS server integrating [Tls_eio.server_of_flow] with
    [Camavel_http.Server.serve_socket] and optional HTTP 308 redirect. *)

(** {1 API} *)

val serve_socket :
  sw:Eio.Switch.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  http_config:Camavel_http.Server.Config.t ->
  reloader:Cert_reloader.t ->
  handshake_timeout_s:float ->
  socket:[ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t ->
  stop:unit Eio.Promise.t ->
  ?is_draining:(unit -> bool) ->
  ?readiness_grace_s:float ->
  ?on_ready:(unit -> unit) ->
  ?on_tls_error:(peer_addr:string -> string -> unit) ->
  Camavel_http.Middleware.handler ->
  unit

val serve :
  sw:Eio.Switch.t ->
  env:
    < net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t
    ; clock : float Eio.Time.clock_ty Eio.Resource.t
    ; .. > ->
  http_config:Camavel_http.Server.Config.t ->
  tls_config:Tls_config.config ->
  bind:Camavel_http.Server.bind ->
  ?redirect_http_port:int ->
  ?redirect_canonical_host:string ->
  ?reload_on_sighup:bool ->
  stop:unit Eio.Promise.t ->
  ?is_draining:(unit -> bool) ->
  ?readiness_grace_s:float ->
  ?on_ready:(Cert_reloader.t -> unit) ->
  ?on_tls_error:(peer_addr:string -> string -> unit) ->
  Camavel_http.Middleware.handler ->
  (unit, Tls_config.error) result
