(** Streaming pure-OCaml RESP3 encoder and decoder compatible with Redis 7+ and
    Valkey 8+, including out-of-band push frames and RESP2 null replies. *)

(** {1 Types and operations} *)

type value =
  | Simple_string of string
  | Simple_error of { code : string; message : string }
  | Integer of int64
  | Bulk_string of string
  | Null
  | Boolean of bool
  | Double of float
  | Big_number of string
  | Bulk_error of { code : string; message : string }
  | Verbatim_string of { format : string; body : string }
  | Array of value list
  | Map of (value * value) list
  | Set of value list
  | Push of value list

type parse_error =
  | Unexpected_eof
  | Protocol_error of string
  | Depth_limit_exceeded of int
  | Bulk_limit_exceeded of int

val default_max_depth : int
(** [32] *)

val default_max_bulk_bytes : int
(** [16_777_216] (16 MiB) *)

val encode_command : string list -> string
(** Encodes a Redis/Valkey command as a canonical RESP array
    (["*N\r\n$len\r\narg\r\n..."]). *)

val encode_value : value -> string
(** Encodes any RESP3 [value] (used both by property tests and the in-process
    [Resp3_mock_server]). *)

val read_value :
  ?max_depth:int ->
  ?max_bulk_bytes:int ->
  Eio.Buf_read.t ->
  (value, parse_error) result
(** Streaming RESP3 parser accepting both RESP3 [_\r\n] nulls and RESP2
    [$-1\r\n] / [*-1\r\n] null bulk/array replies, plus out-of-band [Push]
    frames ([>N\r\n...]). *)

val equal : value -> value -> bool
val pp : Format.formatter -> value -> unit
val pp_parse_error : Format.formatter -> parse_error -> unit
