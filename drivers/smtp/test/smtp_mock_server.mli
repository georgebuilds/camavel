(* MIT License. In-process Eio RFC 5321 SMTP mock server with deterministic TLS framing simulator. *)

type session_transcript = {
  ehlo_before_tls : string option;
  ehlo_after_tls : string option;
  tls_upgraded : bool;
  authenticated_user : string option;
  mail_from : string option;
  rcpt_to : string list;
  raw_wire_data : string option;
  unstuffed_mime : string option;
  quit_received : bool;
}

type fault_mode =
  | Normal
  | Omit_starttls_capability
  | Inject_pipelined_bytes_after_starttls_220 of string
  | Reject_auth_535
  | Reject_rcpt_550 of string
  | Stall_quit
  | Transient_421_on_data

type t

val simulated_tls_pair :
  unit ->
  Camavel_driver_smtp.Tls_transport.upgrader
  * (Camavel_driver_smtp.Tls_transport.flow ->
    Camavel_driver_smtp.Tls_transport.flow)
(** Deterministic framed TLS handshake simulator exchanging a client/server
    banner over the two-way Eio flow and XOR-framing subsequent records so any
    mismatch between client and server TLS upgrade timing fails immediately. *)

val with_server :
  sw:Eio.Switch.t ->
  net:[> `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
  ?implicit_tls:bool ->
  ?expected_auth:string * string ->
  ?fault:fault_mode ->
  unit ->
  (t -> 'a) ->
  'a

val port : t -> int
val client_tls_upgrader : t -> Camavel_driver_smtp.Tls_transport.upgrader
val sessions : t -> session_transcript list
