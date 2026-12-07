(** Direct-style Cohttp-eio HTTP/1.1 server binding TCP ports, Unix sockets, or
    inherited file descriptors with graceful drain. *)

(** {1 Modules and types} *)

module Config : sig
  type t = {
    header_read_timeout_s : float;
    idle_keepalive_timeout_s : float;
    request_deadline_s : float;
    default_max_body_bytes : int;
    max_connections : int;
    readiness_grace_s : float;
        (** Pre-stop drain window (default [0.0] in tests, configured via
            [SHUTDOWN_READINESS_GRACE_SECONDS] /
            [CAMAVEL_READINESS_DRAIN_SECONDS] in production) during which
            [is_draining ()] is [true] and responses carry [Connection: close]
            before socket accept halts. *)
    shutdown_drain_s : float;
  }

  val default : t
end

type bind =
  [ `Tcp of string * int
  | `Unix_domain of string
  | `Inherited_fd of Unix.file_descr ]

val default_unix_socket_var : string
(** Equal to ["CAMAVEL_UNIX_SOCKET"]. *)

val bind_from_env :
  ?fd_env:string ->
  ?unix_env:string ->
  default_host:string ->
  default_port:int ->
  unit ->
  (bind, Fd_import.error) result

val install_signal_stop :
  sw:Eio.Switch.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  unit ->
  unit Eio.Promise.t
(** Installs [SIGTERM] and [SIGINT] handlers backed by an [Atomic.t] flag, a
    non-blocking POSIX self-pipe, and a [50 ms] [Eio.Time.with_timeout]
    [Eio_unix.await_readable] daemon so macOS [Eio_posix] wakes promptly when
    idle. *)

val stop_key : unit Eio.Promise.t Request.Attr.key

val clock_key : float Eio.Time.clock_ty Eio.Resource.t Request.Attr.key
(** Attached by {!serve_socket} to every incoming {!Request.t} so streaming SSE
    and WebSocket handlers observe graceful [SIGTERM] drain and the server's
    authoritative Eio clock without changing {!Middleware.handler}. *)

type transport_connection = {
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
  is_secure : bool;
  close : unit -> unit;
}

type connection_upgrader =
  sw:Eio.Switch.t ->
  peer_addr:Eio.Net.Sockaddr.stream ->
  [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t ->
  (transport_connection, string) result

val serve_socket :
  sw:Eio.Switch.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  config:Config.t ->
  socket:[ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t ->
  stop:unit Eio.Promise.t ->
  ?is_draining:(unit -> bool) ->
  ?readiness_grace_s:float ->
  ?on_ready:(unit -> unit) ->
  ?upgrade_connection:connection_upgrader ->
  ?on_upgrade_error:(peer_addr:string -> string -> unit) ->
  Middleware.handler ->
  unit
(** When [stop] resolves (or [is_draining ()] becomes [true]), immediately sets
    [Connection: close] on every subsequent HTTP response while keeping socket
    accept open for [min readiness_grace_s config.shutdown_drain_s] seconds
    (default [0.0]) so reverse proxies polling [/readyz] receive HTTP [503]
    before [Eio.Net.run_server] halts new accepts and drains in-flight requests
    over the remaining [config.shutdown_drain_s] budget. *)

val serve :
  sw:Eio.Switch.t ->
  env:
    < net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t
    ; clock : float Eio.Time.clock_ty Eio.Resource.t
    ; .. > ->
  config:Config.t ->
  bind:bind ->
  stop:unit Eio.Promise.t ->
  ?is_draining:(unit -> bool) ->
  ?readiness_grace_s:float ->
  ?on_ready:(unit -> unit) ->
  ?upgrade_connection:connection_upgrader ->
  ?on_upgrade_error:(peer_addr:string -> string -> unit) ->
  Middleware.handler ->
  unit
