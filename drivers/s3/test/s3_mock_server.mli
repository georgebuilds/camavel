(* MIT License. In-process Eio S3 SigV4 verification mock server. *)

type recorded_request = {
  http_method : string;
  raw_path : string;
  raw_query : string option;
  headers : (string * string) list;
  transfer_encoding : string option;
  content_length : int64 option;
  auth_mode : [ `Header_sigv4 | `Presigned_query ];
}

type t

val with_server :
  sw:Eio.Switch.t ->
  net:[> `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  credentials:Camavel_driver_s3.Sigv4.credentials ->
  bucket:string ->
  (t -> 'a) ->
  'a
(** Starts a [Cohttp_eio.Server] verifying every request's SigV4 header or
    presigned query signature using [Eqaf.equal], enforcing [X-Amz-Expires]
    against [clock], verifying [x-amz-content-sha256] against received body
    bytes, rejecting chunked [PUT] requests without [Content-Length] unless
    [aws-chunked], and storing objects across [PUT]/[GET]/[HEAD]/[DELETE]. *)

val endpoint_uri : t -> Uri.t
val port : t -> int
val recorded_requests : t -> recorded_request list

val fail_next_status :
  t -> status:int -> s3_code:string -> message:string -> unit
