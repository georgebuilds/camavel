(** RFC 6455 WebSocket handshake validation, strict CSWSH Origin checking, and
    binary frame codec. *)

(** {1 Types and operations} *)

type opcode = Continuation | Text | Binary | Close | Ping | Pong

type close_code = int
(** Standard RFC 6455 codes: [1000] Normal, [1001] Going Away, [1002] Protocol
    Error, [1007] Invalid UTF-8, [1008] Policy Violation, [1009] Message Too
    Big, [1011] Internal Error, [1013] Try Again Later. *)

type frame = {
  fin : bool;
  opcode : opcode;
  masked : bool;
  mask_key : string option;
  payload : string;
}

type handshake_error =
  | Not_get_method
  | Missing_upgrade_headers
  | Unsupported_version of string
  | Invalid_websocket_key
  | Missing_origin
  | Forbidden_origin of { observed : string; allowed : string list }

val compute_accept_key : string -> string
(** RFC 6455 Section 4.2.2:
    [Base64(SHA1(key ^ "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"))]. *)

val validate_origin :
  trusted_proxies:Trusted_proxy.t ->
  allowed_origins:string list ->
  Request.t ->
  (string, handshake_error) result
(** Enforces exact scheme + lowercase host + port match against
    [allowed_origins] (or the effective request origin derived from
    [Trusted_proxy.resolve] + [Host]/[X-Forwarded-Host] when [allowed_origins]
    is empty), rejecting missing, ["null"], or cross-site [Origin] headers. *)

val validate_handshake :
  trusted_proxies:Trusted_proxy.t ->
  allowed_origins:string list ->
  Request.t ->
  (string, handshake_error) result
(** Returns [Ok accept_key] when all RFC 6455 and Origin checks pass. *)

val encode_frame : frame -> string

val read_frame :
  max_payload_bytes:int ->
  Eio.Buf_read.t ->
  (frame, [ `Eof | `Protocol_error of string | `Message_too_big of int ]) result

val encode_close : ?reason:string -> close_code -> string
val is_valid_utf8 : string -> bool
