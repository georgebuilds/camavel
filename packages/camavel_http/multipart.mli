(** Bounded-memory streaming [multipart/form-data] parser backed by
    [multipart_form-eio] with early 413 payload limits. *)

(** {1 Types and operations} *)

type limits = {
  max_files : int;  (** Default: 5 files per request *)
  max_fields : int;  (** Default: 32 text fields per request *)
  max_field_bytes : int;  (** Default: 16_384 (16 KiB per text field) *)
  max_file_bytes : int64;  (** Default: 10_485_760L (10 MiB per file) *)
  max_total_bytes : int;  (** Default: 11_534_336 (11 MiB total wire body) *)
  allowed_mimes : Mime_sniff.verified_mime list;
  max_image_width : int;
      (** Default: [Mime_sniff.default_max_image_width] (8192 pixels) *)
  max_image_height : int;
      (** Default: [Mime_sniff.default_max_image_height] (8192 pixels) *)
}

val default_limits : limits

type staged_file = {
  field_name : string;
  original_filename : string;
      (** Sanitized via Content_disposition.sanitize_filename *)
  client_content_type : string option;  (** Informational only; not trusted *)
  detected_mime : Mime_sniff.verified_mime;
  mime_type : string;  (** Mime_sniff.to_mime_string detected_mime *)
  byte_size : int64;
  sha256_hex : string;  (** 64-char lowercase hex incremental SHA-256 *)
  temp_path : Eio.Fs.dir_ty Eio.Path.t;
      (** [<temp_dir>/<csprng_uuid>.part], mode 0o600 *)
  mark_promoted : unit -> unit;
      (** Suppresses switch-release unlink after atomic rename *)
  cleanup : unit -> unit;  (** Idempotent [Eio.Path.unlink ~missing_ok:true] *)
}

type parsed = { fields : (string * string) list; files : staged_file list }

type error =
  | Missing_or_invalid_content_type of string
  | Malformed_multipart of string
  | Too_many_files of { max_files : int }
  | Too_many_fields of { max_fields : int }
  | Field_too_large of { field_name : string; max_field_bytes : int }
  | File_too_large of { field_name : string; max_file_bytes : int64 }
  | Total_bytes_exceeded of { max_total_bytes : int }
  | Mime_rejected of {
      field_name : string;
      original_filename : string;
      rejection : Mime_sniff.rejection;
    }
  | Storage_io_error of string

val is_payload_too_large : error -> bool
(** Returns [true] for [Too_many_files], [Too_many_fields], [Field_too_large],
    [File_too_large], and [Total_bytes_exceeded] so controllers map all five
    deterministically to HTTP [413 Content Too Large] with [Connection: close].
*)

val pp_error : Format.formatter -> error -> unit
val error_to_code : error -> string
val error_to_message : error -> string

val parse_request :
  ?limits:limits ->
  temp_dir:Eio.Fs.dir_ty Eio.Path.t ->
  Request.t ->
  (parsed, error) result
(** Streams [req]'s [multipart/form-data] body into [temp_dir]: 1. Parses
    [Content-Type] by appending ["\r\n"] for
    [Multipart_form.Content_type.of_string] and verifying [ty = `Multipart] and
    subtype ["form-data"] with a [boundary] parameter. 2. Wraps
    [Request.body_stream ~max_bytes:limits.max_total_bytes req] and enters a
    child [Eio.Switch.run] ([parse_sw]) running
    [Multipart_form_eio.stream ~sw:parse_sw ~bounds:16 ~buffer_size:16_384]
    paired in [Eio.Fiber.both] with a promise-abort watcher so [`Fail _] or
    [Payload_too_large] cancels [Eio.Stream.take] immediately. 3. Parts with a
    [filename] parameter in [Content-Disposition] are treated as files: buffers
    up to the first [512] bytes in a fixed part scratch buffer, runs
    [Mime_sniff.sniff ~allowlist:limits.allowed_mimes] before creating or
    writing past [512] bytes, streams subsequent chunks directly to
    [<temp_dir>/<uuid>.part] (created with [`Exclusive 0o600]), updates
    [Digestif.SHA256.ctx] incrementally, and checks [max_file_bytes] before
    every write. PNG, JPEG, and WebP parts additionally retain at most
    [Mime_sniff.max_image_header_bytes] and must pass
    [Mime_sniff.image_dimensions] with [max_image_width] and [max_image_height]
    before staging succeeds. 4. Parts without [filename] are accumulated as
    UTF-8 form fields bounded by [limits.max_field_bytes] and
    [limits.max_fields]. 5. Registers an
    [Eio.Switch.on_release (Request.sw req)] hook for every staged file and
    immediately unlinks all staged [.part] files if [parse_request] returns
    [Error _] or raises [Eio.Cancel.Cancelled]. *)

val cleanup_all : parsed -> unit
