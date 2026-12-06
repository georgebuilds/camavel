(** Two-phase graceful shutdown coordinator handling [SIGTERM]/[SIGINT],
    readiness draining, and LIFO cleanup hooks. *)

(** {1 Types and operations} *)

type trigger_reason = Running | Signal of int | Manual
type hook_outcome = [ `Completed of float | `Timed_out | `Failed of string ]
type t

val with_graceful_shutdown :
  sw:Eio.Switch.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?handle_signals:bool ->
  drain_timeout_s:float ->
  (t -> 'a) ->
  'a
(** Installs [Sys.sigpipe -> Signal_ignore] and async-signal-safe [SIGTERM] and
    [SIGINT] handlers backed by a non-blocking Unix self-pipe and a [50 ms]
    [Eio.Time.with_timeout] + [Eio_unix.await_readable] daemon fiber, restoring
    previous signal dispositions and closing pipe fds in [Fun.protect]. *)

val stop_promise : t -> unit Eio.Promise.t
val is_draining : t -> bool
val reason : t -> trigger_reason
val drain_timeout_s : t -> float
val trigger : t -> unit

val run_drain_hooks :
  t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  (string * (timeout_s:float -> unit)) list ->
  (string * hook_outcome) list
(** Runs ordered cleanup callbacks inside [Eio.Cancel.protect], bounding total
    elapsed cleanup by [drain_timeout_s t]. *)
