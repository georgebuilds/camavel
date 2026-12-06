(** Traversal-proof storage keys, atomic local disk storage, and pluggable
    object storage driver interfaces. *)

(** {1 Modules and types} *)

module Key : sig
  type t
  (** Server-owned opaque object storage key. Intentionally excluded from
      [Camavel_shared.Contract.t] so storage paths cannot leak into Inertia
      props or public JSON DTOs at compile time. *)

  val generate : ?namespace:string -> unit -> t
  (** Generates a fresh CSPRNG UUIDv4 key using [Mirage_crypto_rng.generate 16],
      optionally prefixed by a validated shard/namespace such as
      ["attachments/4f/a2/<uuidv4>"]. *)

  val of_string : string -> (t, [ `Invalid_key of string ]) result
  (** Validates a persisted key loaded from the database:
      - Rejects empty strings and strings longer than [512] bytes.
      - Rejects NUL bytes (['\x00']), backslashes (['\\']), ASCII control bytes
        ([0x00..0x1F], [0x7F]), leading ['/'], and trailing ['/'].
      - Splits on ['/'] (1..8 segments, each 1..120 bytes): rejects empty
        segments (["//"]), ["."], [".."], any segment starting with ['.']
        (preventing access to [".tmp"] or hidden files), and any byte outside
        [[A-Za-z0-9._-]]. *)

  val to_string : t -> string
  val equal : t -> t -> bool
  val compare : t -> t -> int
  val pp : Format.formatter -> t -> unit
end

type object_meta = {
  key : string;
  size_bytes : int64;
  content_type : string;
  sha256_hex : string;
  updated_at_s : float;
}

type error =
  [ `Not_found of string
  | `Invalid_key of string
  | `Quota_exceeded of int64
  | `Io_error of string ]

type t = {
  driver_name : string;
  put :
    key:string -> content_type:string -> string -> (object_meta, error) result;
  put_stream :
    key:string ->
    content_type:string ->
    ?max_bytes:int64 ->
    Eio.Flow.source_ty Eio.Resource.t ->
    (object_meta, error) result;
  get : key:string -> (string * object_meta, error) result;
  with_stream :
    'a.
    key:string ->
    (Eio.Flow.source_ty Eio.Resource.t -> object_meta -> 'a) ->
    ('a, error) result;
  exists : key:string -> (bool, error) result;
  delete : key:string -> (unit, error) result;
}

val validate_key : string -> (string, [ `Invalid_key of string ]) result

val store_staged :
  t ->
  ?namespace:string ->
  Camavel_http.Multipart.staged_file ->
  (Key.t * object_meta, error) result
(** Promotes a verified [Camavel_http.Multipart.staged_file] into permanent
    storage under a freshly generated [Key.t]:
    - When [t] is backed by [Local] on the same root directory, performs an
      atomic zero-copy [Eio.Path.rename] from [storage/app/.tmp/<uuid>.part]
      into the confined destination path and calls [staged.mark_promoted ()].
    - For non-local drivers (such as [Fake] or S3), streams [temp_path] through
      [t.put_stream], verifies [sha256_hex] and [size_bytes], and calls
      [staged.cleanup ()]. *)

val staging_dir :
  t ->
  fallback_fs:Eio.Fs.dir_ty Eio.Path.t ->
  (Eio.Fs.dir_ty Eio.Path.t, error) result
(** Returns the staging directory path [<root>/.tmp] (creating it with mode
    [0o700] when absent) for [Local], or an isolated temp directory inside
    [fallback_fs] for in-memory [Fake] services. *)

module Local : sig
  val make :
    fs:Eio.Fs.dir_ty Eio.Path.t ->
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    root:string ->
    t
  (** Ensures [<root>] (mode [0o750]) and [<root>/.tmp] (mode [0o700]) exist,
      opens operations inside [Eio.Path.with_subtree] so kernel path resolution
      cannot escape [<root>], passes [~follow:false] on file opens/stats so
      symlinks inside [<root>] are rejected, stages direct [put] and
      [put_stream] writes into [<root>/.tmp/<uuid>.part] with incremental
      [Digestif.SHA256], and promotes atomically via [Eio.Path.rename]. [delete]
      is idempotent when the target key is already absent ([Ok ()]). *)

  val sweep_stale_tmp :
    fs:Eio.Fs.dir_ty Eio.Path.t ->
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    root:string ->
    ?max_age_s:float ->
    unit ->
    (int, error) result
  (** Removes leftover [*.part] files inside [<root>/.tmp] whose [mtime] is
      older than [now -. max_age_s] (default [3600.0] seconds), returning the
      number of reclaimed files. Safe to call at application boot. *)
end

val local_disk :
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  root:string ->
  t
(** Alias for [Local.make]. *)

module Fake : sig
  type op =
    [ `Put | `Put_stream | `Promote | `Get | `With_stream | `Exists | `Delete ]

  type handle

  val make : ?clock:float Eio.Time.clock_ty Eio.Resource.t -> unit -> handle
  val service : handle -> t
  val keys : handle -> string list
  val inspect : handle -> key:string -> (string * object_meta) option
  val delete_calls : handle -> string list
  val clear : handle -> unit
  val fail_next : handle -> error -> unit
  val fail_next_on : handle -> op -> error -> unit
end

val pp_error : Format.formatter -> error -> unit

type presign_method = [ `GET | `PUT ]

type presigned_url = {
  url : string;
  http_method : presign_method;
  expires_at_s : float;
  required_headers : (string * string) list;
      (** Exact headers signed into the URL (for example [("Host", "...")] on
          GET, plus [("Content-Type", "...")] when [?content_type] is supplied
          on PUT). *)
}

type presign_error =
  [ error | `Invalid_presign_ttl of int | `Unsupported_by_driver of string ]

val pp_presign_error : Format.formatter -> presign_error -> unit

module Driver : sig
  module type S = sig
    type driver

    val driver_name : string
    val to_storage : driver -> t
  end

  val make :
    driver_name:string ->
    put:
      (key:string ->
      content_type:string ->
      string ->
      (object_meta, error) result) ->
    put_stream:
      (key:string ->
      content_type:string ->
      ?max_bytes:int64 ->
      Eio.Flow.source_ty Eio.Resource.t ->
      (object_meta, error) result) ->
    get:(key:string -> (string * object_meta, error) result) ->
    with_stream:
      ('a.
       key:string ->
       (Eio.Flow.source_ty Eio.Resource.t -> object_meta -> 'a) ->
       ('a, error) result) ->
    exists:(key:string -> (bool, error) result) ->
    delete:(key:string -> (unit, error) result) ->
    ?presign:
      (key:string ->
      http_method:presign_method ->
      expires_in_s:int ->
      ?content_type:string ->
      unit ->
      (presigned_url, presign_error) result) ->
    unit ->
    t
  (** Constructs a [Storage.t] wrapping [key] inputs with [validate_key] and,
      when [?presign] is supplied, attaches the presigner in an ephemeron table
      without adding fields to [Storage.t]. *)

  val presign :
    t ->
    key:string ->
    http_method:presign_method ->
    expires_in_s:int ->
    ?content_type:string ->
    unit ->
    (presigned_url, presign_error) result
  (** Validates [key] via [validate_key] and invokes the driver's registered
      presigner, or returns [Error (`Unsupported_by_driver t.driver_name)] when
      [t] does not support presigned URLs (such as [Storage.Local]). *)
end
