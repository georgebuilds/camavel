module Diagnostic : sig
  type severity = Error | Warning

  type location = {
    path : string;
    start_line : int;
    start_col : int;
    stop_line : int;
    stop_col : int;
  }

  type t = {
    id : int;
    severity : severity;
    loc : location option;
    message : string;
    related : string list;
  }
end

type transport_mode =
  | Proxy_unix_fd
  | Direct_fd

type rpc_backend =
  | Dune_rpc_v1
  | Direct_csexp_fallback

type config = {
  host : string;
  port : int;
  mode : transport_mode;
  worker_target : string;
  socket_dir : string;
  drain_timeout_s : float;
  ready_timeout_s : float;
  swap_park_timeout_s : float;
  vite_enabled : bool;
  vite_port : int;
  json_events : bool;
}

type swap_metrics = {
  generation : int;
  build_ms : float;
  spawn_to_ready_ms : float;
  previous_drain_ms : float option;
  rss_kb : int option;
}

type state =
  | Starting
  | Healthy of {
      generation : int;
      pid : int;
      socket_path : string option;
    }
  | Swapping of {
      previous_generation : int option;
      next_generation : int;
    }
  | Build_failed of {
      diagnostics : Diagnostic.t list;
      failed_at_s : float;
    }
  | Worker_crashed of {
      generation : int;
      exit_status : string;
      stderr_tail : string;
    }

module Overlay : sig
  (** Render an HTML5 compile-error or worker-crash page with source excerpt,
      structured ocamlc locations, and an EventSource listener on /_dev/events
      that reloads the page when the next worker becomes healthy. *)
  val render_html : state -> string

  (** Render a JSON diagnostic payload for Accept: application/json or
      X-Inertia: true requests so API and Inertia clients receive structured
      errors without HTML parsing failures. *)
  val render_json : state -> string
end

(** Run the full development supervisor inside the caller's Eio switch until
    SIGINT or SIGTERM triggers graceful teardown of Dune, Vite, and workers. *)
val run :
  sw:Eio.Switch.t ->
  env:Eio_unix.Stdenv.base ->
  config:config ->
  unit
