(** Lock-free [Atomic.t] TLS configuration holder with async-signal-safe POSIX
    [SIGHUP] hot-reload and invalid-certificate rollback. *)

(** {1 Types and operations} *)

type reload_event = {
  generation : int;
  reloaded_at : Ptime.t;
  leaf_fingerprints : (string * string) list;
  min_not_after : Ptime.t;
}

type t

val create :
  ?now:(unit -> Ptime.t) ->
  ?on_reload:(reload_event -> unit) ->
  ?on_reload_error:(Tls_config.error -> unit) ->
  Tls_config.config ->
  (t, Tls_config.error) result

val current : t -> Tls.Config.server
(** Lock-free [Atomic.get] read used on every accepted TLS connection. *)

val supports_host : t -> string -> bool
(** Matches DNS names against the active default and SNI leaf certificates. *)

val generation : t -> int
val current_fingerprints : t -> (string * string) list

val reload : t -> (reload_event, Tls_config.error) result
(** Reloads and validates all configured PEM files off the accept path.
    Atomically swaps [Atomic.t] only when validation succeeds; preserves the
    prior active [Tls.Config.server] untouched on any error. *)

val install_sighup :
  sw:Eio.Switch.t -> clock:float Eio.Time.clock_ty Eio.Resource.t -> t -> unit
(** Installs a non-blocking POSIX self-pipe handler for [Sys.sighup] with a
    [50 ms] [Eio.Time.with_timeout] + [Eio_unix.await_readable] daemon fiber
    that calls [reload t] on each signal and restores the previous signal
    disposition on switch release. *)
