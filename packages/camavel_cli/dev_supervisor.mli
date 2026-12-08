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

(** {1 Deterministic test seams}

    These helpers are implementation details of {!run}. They are exposed so the
    development-supervisor suite can exercise socket, overlay, SSE, and
    environment edge cases deterministically instead of racing a live Dune watch
    process. They are not part of the stable public API. *)
module For_tests : sig
  type sse_hub
  type eio_chan

  val read_source_excerpt :
    ?base_dir:string -> loc:Diagnostic.location -> unit -> (int * string) list
  (** Read a bounded source excerpt around a diagnostic location. *)

  val render_html_with_root : base_dir:string -> state -> string
  (** Render the diagnostic overlay with source excerpts relative to [base_dir].
  *)

  val strip_prefix : string -> string -> string
  (** Remove [prefix] from the start of a string when present. *)

  val mkdir_p : int -> string -> unit
  (** Recursively create a directory with the given permissions. *)

  val resolve_socket_dir : app_root:string -> string -> string
  (** Resolve and create the worker socket directory, falling back to a hashed
      temporary path when the Unix socket path budget is exceeded. *)

  val run_capture_first_line : string -> string option
  (** Run a shell command and return its first trimmed output line. *)

  val collect_build_stublib_dirs : string -> string list -> string list
  (** Recursively collect build directories containing [dll*.so] or [dll*.dylib]
      stubs. *)

  val resolve_stublibs_path : dune_root:string -> unit -> string
  (** Build a deduplicated [CAML_LD_LIBRARY_PATH] for the current switch and
      build tree. *)

  val resolve_ocamlrun : unit -> string option
  (** Locate [ocamlrun] in the active opam switch or on [PATH]. *)

  val sample_rss_kb : int -> int option
  (** Sample a process resident set size in KiB. *)

  val generate_hex_app_key : unit -> string
  (** Generate a 32-byte hex application key for the development session. *)

  val dotenv_has_app_key : string -> bool
  (** Whether a dotenv file contains a non-empty [APP_KEY]. *)

  val native_env_overrides : unit -> (string * string option) list
  (** Native build environment overrides detected for the current host. *)

  val format_exit_status : [ `Exited of int | `Signaled of int ] -> string
  (** Format a worker exit status for overlays and JSON events. *)

  val wants_json_response : Camavel_http.Request.t -> bool
  (** Whether a request prefers the JSON diagnostic overlay. *)

  val read_chunked_body : Eio.Buf_read.t -> string
  (** Decode an HTTP/1.1 chunked response body. *)

  val has_unsafe_header_wire_chars : string -> bool
  (** Detect CR, LF, NUL, DEL, and other control characters that must never
      reach an HTTP/1.1 request line or header. *)

  val forward_over_unix_socket :
    net:[ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
    socket_path:string ->
    meth_s:string ->
    raw_target:string ->
    req_headers:(string * string) list ->
    body_bytes:string ->
    (Camavel_http.Response.t, exn) result
  (** Forward one HTTP/1.1 request to a worker Unix socket and parse the
      response, including chunked and content-length framing. *)

  val connect_dune_where :
    sw:Eio.Switch.t ->
    net:[ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
    Dune_rpc.V1.Where.t ->
    [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t
  (** Connect to a Dune RPC endpoint discovered from [Where.t]. *)

  val convert_dune_diagnostic :
    dune_root:string -> Dune_rpc.V1.Diagnostic.t -> Diagnostic.t
  (** Normalize a Dune RPC diagnostic into the overlay representation. *)

  val dune_where_get :
    env:(string -> string option) ->
    build_dir:string ->
    unit ->
    (Dune_rpc.V1.Where.t option, exn) result
  (** Discover the active Dune RPC endpoint. *)

  val run_direct_csexp_fallback :
    sw:Eio.Switch.t ->
    net:[ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    where:Dune_rpc.V1.Where.t ->
    stop_p:unit Eio.Promise.t ->
    on_in_progress:(int -> int -> int -> unit) ->
    on_failed:(Diagnostic.t list -> unit) ->
    on_success:(unit -> unit) ->
    unit
  (** Poll a Dune RPC endpoint using the direct csexp fallback protocol. *)

  val sse_create : unit -> sse_hub
  (** Create an SSE subscriber hub. *)

  val sse_subscribe : sse_hub -> (int * string Eio.Stream.t) option
  (** Subscribe to overlay reload events. *)

  val sse_unsubscribe : sse_hub -> int -> unit
  (** Remove a subscriber by id. *)

  val sse_broadcast : sse_hub -> event:string -> data:string -> unit
  (** Broadcast one SSE frame to all live subscribers. *)

  val sse_close_all : sse_hub -> unit
  (** Close every subscriber stream and reject later subscriptions. *)

  val eio_chan_create :
    [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t -> eio_chan
  (** Wrap a stream socket as a csexp channel. *)

  val eio_chan_read : eio_chan -> unit -> Csexp.t option
  (** Read one csexp value, or [None] at end of stream. *)

  val eio_chan_write : eio_chan -> Csexp.t list -> unit -> unit
  (** Write csexp values to the channel. *)

  val eio_chan_close : eio_chan -> unit -> unit
  (** Close the underlying socket. *)
end
