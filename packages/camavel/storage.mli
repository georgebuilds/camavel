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
(** Rejects empty strings, leading ['/'], ['\\'], null bytes, and any ['.'] or
    ['..'] path segments. *)

val local_disk :
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  root:string ->
  t
(** Stages writes to a temporary sibling file under [root], computes an
    incremental SHA-256 digest, and renames atomically into place. *)

module Fake : sig
  type handle

  val make : ?clock:float Eio.Time.clock_ty Eio.Resource.t -> unit -> handle
  val service : handle -> t
  val keys : handle -> string list
  val inspect : handle -> key:string -> (string * object_meta) option
  val clear : handle -> unit
  val fail_next : handle -> error -> unit
end

val pp_error : Format.formatter -> error -> unit
