(** Confined streaming static file server backed by [Eio.Path.with_subtree] with
    symlink and path-traversal defense, 64 KiB chunked streaming, [GET] and
    [HEAD] support, [ETag] / [If-None-Match] ([304 Not Modified]), configurable
    [Cache-Control] rules, and RFC 9110 single-range [206 Partial Content] /
    [416 Range Not Satisfiable] byte-range serving. *)

(** {1 Constants and MIME lookup} *)

val default_chunk_size : int
(** Default streaming buffer size: [65_536] bytes (64 KiB). *)

val default_cache_control : string
(** Default [Cache-Control] header value:
    ["public, max-age=0, must-revalidate"]. *)

val mime_type_of_path : ?extra:(string * string) list -> string -> string
(** Resolves a [Content-Type] header value from the file path's extension
    (case-insensitive), checking [extra] overrides before the built-in
    web/media/font table and falling back to ["application/octet-stream"]. *)

(** {1 ETag generation and conditional matching} *)

module Etag : sig
  type mode = Weak | Strong | Disabled

  val make_weak : size:int64 -> mtime:float -> ?ino:int64 -> unit -> string
  (** Builds a weak entity tag [W/"<size_hex>-<mtime_us_hex>[-<ino_hex>]"] from
      file metadata without reading file bytes. *)

  val make_strong_sha256 : string -> string
  (** Wraps a lowercase hex SHA-256 digest in double quotes as a strong ETag. *)

  val matches_if_none_match : header_value:string -> etag:string -> bool
  (** RFC 9110 weak comparison for [If-None-Match], supporting ["*"] and
      comma-separated entity-tag lists. *)

  val matches_if_range : header_value:string -> etag:string -> bool
  (** RFC 9110 strong comparison for [If-Range]. Returns [false] whenever either
      validator is weak ([W/...]) or the entity tags differ. *)
end

(** {1 RFC 9110 single byte ranges} *)

module Byte_range : sig
  type spec =
    | Bounded of { start : int64; end_ : int64 }
    | From of int64
    | Suffix of int64

  type resolved = { start : int64; end_ : int64; total : int64 }

  val parse_single : string -> [ `Range of spec | `Ignore | `Unsatisfiable ]
  (** Parses a single-range [Range] request header. Non-[bytes] range units and
      multi-range lists return [`Ignore] (serve [200 OK] per RFC 9110 section
      14.2); malformed [bytes=] specs or inverted bounds return [`Unsatisfiable]
      ([416 Range Not Satisfiable]). *)

  val resolve : total:int64 -> spec -> (resolved, [ `Unsatisfiable ]) result
  (** Resolves a parsed range spec against a file of [total] bytes, clamping
      bounded end offsets to [total - 1] and rejecting empty files or
      out-of-bounds offsets with [Error `Unsatisfiable]. *)

  val content_range_header : resolved -> string
  (** Formats ["bytes <start>-<end>/<total>"]. *)

  val unsatisfiable_content_range : total:int64 -> string
  (** Formats ["bytes */<total>"] for [416 Range Not Satisfiable] responses. *)
end

(** {1 Cache-Control rules} *)

module Cache_rule : sig
  type t = {
    matches : rel_path:string -> content_type:string -> bool;
    value : string;
  }

  val prefix : string -> string -> t
  (** Matches files whose normalized relative path starts with the given prefix
      (ignoring an optional leading ['/']). *)

  val extension : string -> string -> t
  (** Matches files by case-insensitive file extension (with or without a
      leading ['.']). *)

  val content_type_prefix : string -> string -> t
  (** Matches files whose resolved [Content-Type] starts with the given
      case-insensitive prefix (for example, ["audio/"] or ["image/"]). *)

  val custom : (rel_path:string -> content_type:string -> bool) -> string -> t
  (** Matches files using an arbitrary predicate on normalized relative path and
      resolved [Content-Type]. *)
end

(** {1 Configuration and server entry points} *)

module Config : sig
  type t

  val make :
    fs:[> Eio.Fs.dir_ty ] Eio.Path.t ->
    root:string ->
    ?url_prefix:string ->
    ?etag:Etag.mode ->
    ?cache_rules:Cache_rule.t list ->
    ?default_cache_control:string option ->
    ?mime_types:(string * string) list ->
    ?deny_dotfiles:bool ->
    ?deny_path:(string -> bool) ->
    ?chunk_size:int ->
    unit ->
    t
  (** Configures confined static file serving rooted at [root] under [fs].

      - [url_prefix] defaults to ["/"].
      - [etag] defaults to {!Etag.Weak}.
      - [cache_rules] are evaluated in order; first match wins.
      - [default_cache_control] defaults to [Some default_cache_control].
      - [mime_types] supplies optional [(ext, content_type)] overrides.
      - [deny_dotfiles] defaults to [true] and rejects segments beginning with
        ['.'] with [404 Not Found].
      - [deny_path] optionally rejects specific normalized relative paths (for
        example, ["build/manifest.json"]) with [404 Not Found].
      - [chunk_size] defaults to {!default_chunk_size} ([65_536] bytes).

      Raises [Invalid_argument] when [root] is empty or contains NUL, when
      [chunk_size <= 0], or when any configured header value contains CR, LF, or
      control bytes. *)
end

type t

val create : Config.t -> t

val make :
  fs:[> Eio.Fs.dir_ty ] Eio.Path.t ->
  root:string ->
  ?url_prefix:string ->
  ?etag:Etag.mode ->
  ?cache_rules:Cache_rule.t list ->
  ?default_cache_control:string option ->
  ?mime_types:(string * string) list ->
  ?deny_dotfiles:bool ->
  ?deny_path:(string -> bool) ->
  ?chunk_size:int ->
  unit ->
  t
(** Shorthand for [create (Config.make ... ())]. *)

val try_serve : t -> Request.t -> Response.t option
(** Attempts to serve a confined static file for [GET] or [HEAD] requests under
    [url_prefix]. Returns [Some resp] for served files ([200], [206], [304],
    [416]) and for rejected traversal payloads, dotfiles (when
    [deny_dotfiles = true]), symlinks, special files, or [deny_path] matches
    ([404]). Returns [None] when the request method is not [GET]/[HEAD], the
    path is outside [url_prefix], the target does not exist, or the target is a
    directory. *)

val handler : t -> Middleware.handler
(** Standalone static handler: delegates [GET]/[HEAD] to {!try_serve} with a
    [404 Not Found] fallback and returns [405 Method Not Allowed] with
    [Allow: GET, HEAD] for other methods. *)

val middleware : ?fallthrough:bool -> t -> Middleware.t
(** Middleware wrapping [next]. Requests outside [url_prefix] always pass
    through to [next]. When [fallthrough] is [true] (default), misses and
    non-[GET]/[HEAD] requests pass through to [next]. When [fallthrough] is
    [false], requests under [url_prefix] return [404 Not Found] on miss and
    [405 Method Not Allowed] ([Allow: GET, HEAD]) for unsupported methods. *)
