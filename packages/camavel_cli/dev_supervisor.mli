(** Port-holding hot-reload development supervisor coordinating Dune RPC builds,
    socket handoff, and diagnostic overlays. *)

(** {1 Modules and types} *)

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

  val to_yojson : t -> Yojson.Safe.t
end

type transport_mode = Proxy_unix_fd | Direct_fd
type rpc_backend = Dune_rpc_v1 | Direct_csexp_fallback

type config = {
  dune_root : string;
  app_root : string;
  frontend : Project_context.frontend;
  host : string;  (** Default: ["127.0.0.1"] *)
  port : int;  (** Default: [8000] *)
  mode : transport_mode;  (** Default: [Proxy_unix_fd] *)
  worker_target : string;  (** Default from [Project_context.worker_target] *)
  extra_watch_targets : string list;
      (** Additional Dune targets watched inside the same [dune build --watch]
          process (for example, [["@frontend/melange"]]). *)
  socket_dir : string;
      (** Default: ["<app_root>/storage/dev"] (<= 92-byte guard) *)
  drain_timeout_s : float;  (** Default: [5.0] *)
  ready_timeout_s : float;  (** Default: [10.0] *)
  swap_park_timeout_s : float;  (** Default: [10.0] *)
  vite_enabled : bool;  (** Default: [true]; [false] under [--no-vite] *)
  vite_port : int;  (** Default: [18350] *)
  json_events : bool;  (** Emit NDJSON lifecycle telemetry to stderr *)
}

type state =
  | Starting
  | Healthy of { generation : int; pid : int; socket_path : string option }
  | Swapping of { previous_generation : int option; next_generation : int }
  | Build_failed of { diagnostics : Diagnostic.t list; failed_at_s : float }
  | Worker_crashed of {
      generation : int;
      exit_status : string;
      stderr_tail : string;
    }

val watch_exclusions : string list
(** Canonical 14-pattern exclusion list passed via [--watch-exclusions] to
    [dune build --watch], including [^storage], [/storage], [^node_modules], and
    [/node_modules] alongside Dune's standard [_opam], [.git], and swap
    patterns. *)

val normalize_source_path : dune_root:string -> string -> string
(** Strips [<dune_root>/] and [_build/default/] prefixes so overlay paths are
    always workspace-relative. *)

module Overlay : sig
  val render_html : state -> string
  val render_json : state -> string
end

val resolve_bind_addr : string -> (Unix.inet_addr, string) result
(** Strictly parses [host] into a bind address ([localhost], IPv4, or IPv6
    literal with optional brackets). Never falls back to [0.0.0.0]. *)

val run : sw:Eio.Switch.t -> env:Eio_unix.Stdenv.base -> config:config -> unit
