(** Isolated S3-compatible object storage driver for Amazon S3, Cloudflare R2,
    and MinIO. *)

(** {1 Types and operations} *)

type addressing_style =
  | Virtual_hosted
      (** [https://<bucket>.<endpoint_host>/<key>] (AWS S3 & R2 custom-domain
          default). *)
  | Path_style
      (** [http(s)://<endpoint_host>/<bucket>/<key>] (MinIO & R2
          account-endpoint style). *)

type https_wrapper =
  Uri.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t
(** Matches [Cohttp_eio.Client.make ~https] so production binaries supply
    [Tls_eio] while local MinIO and in-process mock tests pass [None]. *)

module Config : sig
  type t = {
    bucket : string;
    region : string;
    access_key_id : string;
    secret_access_key : Camavel.Secret.t;
    session_token : Camavel.Secret.t option;
    endpoint : Uri.t option;
        (** When [None], defaults to
            ["https://s3." ^ region ^ ".amazonaws.com"]. *)
    addressing_style : addressing_style;
    key_prefix : string option;
        (** Optional validated prefix (e.g. ["prod/uploads"]) prepended to all
            keys. *)
    max_put_bytes : int64;
        (** Default [104_857_600L] (100 MiB) ceiling when [?max_bytes] is
            omitted. *)
    request_timeout_s : float;
        (** Eio deadline, default [30.0] seconds. GET applies it separately to
            response setup and each body read, excluding consumer work. *)
  }

  val make :
    bucket:string ->
    region:string ->
    access_key_id:string ->
    secret_access_key:Camavel.Secret.t ->
    ?session_token:Camavel.Secret.t ->
    ?endpoint:Uri.t ->
    ?addressing_style:addressing_style ->
    ?key_prefix:string ->
    ?max_put_bytes:int64 ->
    ?request_timeout_s:float ->
    unit ->
    (t, Camavel.Config.Boot_error.t) result

  val cloudflare_r2 :
    account_id:string ->
    bucket:string ->
    access_key_id:string ->
    secret_access_key:Camavel.Secret.t ->
    ?addressing_style:addressing_style ->
    ?key_prefix:string ->
    unit ->
    (t, Camavel.Config.Boot_error.t) result
  (** Sets [endpoint = https://<account_id>.r2.cloudflarestorage.com],
      [region = "auto"], and default [addressing_style = Path_style]. *)

  val minio :
    endpoint:string ->
    bucket:string ->
    ?region:string ->
    access_key_id:string ->
    secret_access_key:Camavel.Secret.t ->
    ?key_prefix:string ->
    unit ->
    (t, Camavel.Config.Boot_error.t) result
  (** Defaults [region = "us-east-1"] and [addressing_style = Path_style]. *)

  val decode :
    Camavel.Config.Source.t -> (t, Camavel.Config.Boot_error.t) result
  (** Applicatively decodes [S3_BUCKET], [S3_REGION] (default ["us-east-1"]),
      [AWS_ACCESS_KEY_ID], [AWS_SECRET_ACCESS_KEY], optional
      [AWS_SESSION_TOKEN], optional [S3_ENDPOINT], [S3_ADDRESSING_STYLE]
      (["virtual_hosted" | "path_style"]), optional [S3_KEY_PREFIX],
      [S3_MAX_PUT_BYTES], and [S3_REQUEST_TIMEOUT_S]. *)

  val pp : Format.formatter -> t -> unit
end

type resolved_target = {
  uri : Uri.t;
  scheme : string;
  host_header : string;
      (** Includes [:port] whenever the port differs from 80 (http) or 443
          (https). *)
  raw_path : string;
}

val resolve_target :
  Config.t -> key:string -> (resolved_target, Camavel.Storage.error) result

type t

val make :
  config:Config.t ->
  net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?https:https_wrapper ->
  ?scratch_dir:Eio.Fs.dir_ty Eio.Path.t ->
  unit ->
  t

val put :
  t ->
  key:string ->
  content_type:string ->
  string ->
  (Camavel.Storage.object_meta, Camavel.Storage.error) result

val put_stream :
  t ->
  key:string ->
  content_type:string ->
  ?max_bytes:int64 ->
  Eio.Flow.source_ty Eio.Resource.t ->
  (Camavel.Storage.object_meta, Camavel.Storage.error) result
(** Streams [source] in 64 KiB chunks into an unlinked/switch-guarded [0o600]
    scratch file while computing [Digestif.SHA256] and enforcing [?max_bytes],
    then transmits a fixed-length [PUT] ([chunked:false], exact
    [Content-Length], [x-amz-content-sha256], and [x-amz-meta-sha256]) without
    buffering the full object in OCaml heap memory. *)

val get :
  t ->
  key:string ->
  (string * Camavel.Storage.object_meta, Camavel.Storage.error) result

val get_stream :
  t ->
  key:string ->
  (Eio.Flow.source_ty Eio.Resource.t -> Camavel.Storage.object_meta -> 'a) ->
  ('a, Camavel.Storage.error) result
(** Enters a scoped [Eio.Switch.run], sends a SigV4-signed [GET], verifies HTTP
    [200], passes the streaming response body flow and decoded [object_meta] to
    the callback, and closes the connection deterministically on return or
    cancel. *)

val head_object :
  t ->
  key:string ->
  (Camavel.Storage.object_meta option, Camavel.Storage.error) result

val delete_object : t -> key:string -> (unit, Camavel.Storage.error) result
(** Sends a SigV4-signed [DELETE]; returns [Ok ()] on [204], [200], or [404]. *)

val presign_get :
  t ->
  key:string ->
  expires_in_s:int ->
  ?response_content_disposition:string ->
  unit ->
  (Camavel.Storage.presigned_url, Camavel.Storage.presign_error) result

val presign_put :
  t ->
  key:string ->
  expires_in_s:int ->
  ?content_type:string ->
  unit ->
  (Camavel.Storage.presigned_url, Camavel.Storage.presign_error) result

include Camavel.Storage.Driver.S with type driver := t

(* Preserved compatibility helpers: *)
type credentials = {
  access_key_id : string;
  secret_access_key : string;
  region : string;
}

val sha256_hex : string -> string

val sign_sigv4_authorization :
  credentials:credentials ->
  amz_date:string ->
  date_stamp:string ->
  http_method:string ->
  canonical_uri:string ->
  payload_sha256_hex:string ->
  host:string ->
  string
