module Config : sig
  type t = {
    header_read_timeout_s : float;
    idle_keepalive_timeout_s : float;
    request_deadline_s : float;
    default_max_body_bytes : int;
    max_connections : int;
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

val serve_socket :
  sw:Eio.Switch.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  config:Config.t ->
  socket:[ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t ->
  stop:unit Eio.Promise.t ->
  ?on_ready:(unit -> unit) ->
  Middleware.handler ->
  unit

val serve :
  sw:Eio.Switch.t ->
  env:
    < net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t
    ; clock : float Eio.Time.clock_ty Eio.Resource.t
    ; .. > ->
  config:Config.t ->
  bind:bind ->
  stop:unit Eio.Promise.t ->
  ?on_ready:(unit -> unit) ->
  Middleware.handler ->
  unit
