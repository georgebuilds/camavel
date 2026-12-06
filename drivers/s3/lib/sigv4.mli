(** Pure-OCaml AWS Signature Version 4 request signing, presigned URLs, and
    streaming chunk signing. *)

(** {1 Types and operations} *)

type credentials = {
  access_key_id : string;
  secret_access_key : Camavel.Secret.t;
  session_token : Camavel.Secret.t option;
  region : string;
      (** Accepts AWS regions (e.g. ["us-east-1"]) as well as Cloudflare R2
          ["auto"] and custom MinIO region tokens matching [[a-zA-Z0-9_-]+]. *)
}

val pp_credentials : Format.formatter -> credentials -> unit
(** Prints [access_key_id] and [region] while redacting [secret_access_key] and
    [session_token] via [Camavel.Secret.pp]. *)

type timestamp = {
  amz_date : string;  (** ISO-8601 basic UTC ["YYYYMMDDTHHMMSSZ"] *)
  date_stamp : string;  (** UTC date ["YYYYMMDD"] *)
}

val timestamp_of_ptime : Ptime.t -> timestamp
val timestamp_of_epoch_s : float -> (timestamp, string) result

type payload_hash =
  | Signed_sha256 of string
      (** Lowercase 64-hex SHA-256 of the HTTP request payload. *)
  | Unsigned_payload
      (** Literal ["UNSIGNED-PAYLOAD"], used for presigned GET and PUT URLs. *)
  | Streaming_aws4_hmac_sha256
      (** Literal ["STREAMING-AWS4-HMAC-SHA256-PAYLOAD"] for aws-chunked
          transfers. *)

val payload_hash_to_header_value : payload_hash -> string

val empty_sha256_hex : string
(** ["e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"] *)

val sha256_hex : string -> string
val hmac_sha256_raw : key:string -> string -> string
val hmac_sha256_hex : key:string -> string -> string

val uri_encode : encode_slash:bool -> string -> string
(** Encodes every byte outside RFC 3986 unreserved characters ([A-Za-z0-9-._~],
    plus ['/'] when [encode_slash = false]) as uppercase [%XX]. Spaces encode to
    [%20], ['+'] encodes to [%2B], and ['~'] stays ['~']. *)

val canonical_uri_of_path : string -> string
(** Ensures a leading ['/'] and applies [uri_encode ~encode_slash:false] without
    collapsing dot segments, matching Amazon S3's exact SigV4 URI specification.
*)

val canonical_query_string : (string * string) list -> string
(** Percent-encodes keys and values with [encode_slash:true], sorts pairs by
    encoded key in strict ASCII byte order (breaking ties by encoded value),
    formats [key ^ "=" ^ value], and joins with ["&"]. *)

val canonicalize_headers : (string * string) list -> string * string
(** Lowercases header names, trims outer whitespace and collapses consecutive
    internal spaces in header values to a single [' '], merges duplicate
    lowercase header names with [","], sorts by header name, and returns
    [(canonical_headers_with_trailing_lf, signed_headers_semicolon_joined)]. *)

val credential_scope :
  date_stamp:string -> region:string -> service:string -> string
(** Formats ["<date_stamp>/<region>/<service>/aws4_request"]. *)

val derive_signing_key :
  secret_access_key:Camavel.Secret.t ->
  date_stamp:string ->
  region:string ->
  service:string ->
  string
(** Derives the 32-byte raw HMAC-SHA256 signing key over
    ["AWS4" ^ Secret.expose_for_crypto secret -> date_stamp -> region -> service
     -> "aws4_request"]. *)

type signed_request = {
  canonical_request : string;
  string_to_sign : string;
  signature_hex : string;
  authorization_header : string;
  headers_to_send : (string * string) list;
}

val sign_request :
  credentials:credentials ->
  ?service:string ->
  timestamp:timestamp ->
  http_method:string ->
  raw_path:string ->
  query_params:(string * string) list ->
  headers:(string * string) list ->
  payload:payload_hash ->
  unit ->
  signed_request
(** Defaults [service = "s3"]. Automatically injects ["x-amz-date"],
    ["x-amz-content-sha256"], and (when [credentials.session_token = Some tok])
    ["x-amz-security-token"] if not already present in [headers]. *)

type presigned_output = {
  url : string;
  canonical_request : string;
  string_to_sign : string;
  signature_hex : string;
  required_headers : (string * string) list;
}

val presign_request :
  credentials:credentials ->
  ?service:string ->
  timestamp:timestamp ->
  expires_in_s:int ->
  scheme:string ->
  host_header:string ->
  http_method:string ->
  raw_path:string ->
  ?extra_query:(string * string) list ->
  ?signed_headers:(string * string) list ->
  unit ->
  (presigned_output, [ `Invalid_presign_ttl of int ]) result
(** Enforces [1 <= expires_in_s <= 604_800], signs [host] plus any extra
    [signed_headers] (such as [("Content-Type", ct)] for PUT) using
    [Unsigned_payload], and appends [X-Amz-Signature=<hex>]. *)

val sign_chunk :
  signing_key:string ->
  timestamp:timestamp ->
  scope:string ->
  previous_signature_hex:string ->
  chunk_sha256_hex:string ->
  string
(** Computes a 64-hex [AWS4-HMAC-SHA256-PAYLOAD] chunk signature chaining
    [previous_signature_hex] across streaming chunks, ending with
    [empty_sha256_hex]. *)
