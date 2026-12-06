(** Resilient PostgreSQL [LISTEN]/[NOTIFY] wake-up listener used by durable
    queue workers with automatic reconnect backoff. *)

(** {1 Types and operations} *)

type stats = {
  connected : bool;
  listen_wakeups : int;
  reconnects : int;
  last_error : string option;
}

type config = {
  uri : Uri.t;
  channel : string;  (** Default ["camavel_jobs"] *)
  queues : string list;
      (** Empty list accepts all payloads; non-empty filters matching queue
          payloads. *)
  application_name : string;  (** Default ["camavel_worker_listener"] *)
  reconnect_base_s : float;  (** Default [0.1] *)
  reconnect_max_s : float;  (** Default [5.0] *)
  health_poll_s : float;
      (** Default [5.0]; periodic PQconsumeInput + status check. *)
}

val default_config :
  ?channel:string ->
  ?queues:string list ->
  ?application_name:string ->
  Uri.t ->
  config

val run :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  stop:unit Eio.Promise.t ->
  on_wakeup:(unit -> unit) ->
  on_ready:(unit -> unit) ->
  config:config ->
  (unit -> stats) * (unit -> unit)
(** Returns [(snapshot_stats, loop_fn)]. [loop_fn ()] opens a dedicated
    [Postgresql.connection] outside [Pool.t], executes [LISTEN <channel>], calls
    [on_ready ()] on first successful listen, invokes [on_wakeup ()] immediately
    after every connect/reconnect and whenever a matching notification arrives
    via [Eio_unix.await_readable] -> [conn#consume_input] -> [conn#notifies],
    reconnects with jittered exponential backoff on socket/backend failure, and
    closes the connection via [conn#finish] in [Fun.protect] once [stop]
    resolves. *)
