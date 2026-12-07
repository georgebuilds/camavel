(** Offline in-process ephemeral X.509 PKI generator for TLS driver tests. *)

(** {1 Types and operations} *)

type ca = { cert : X509.Certificate.t; key : X509.Private_key.t }

type issued = {
  cert : X509.Certificate.t;
  chain : X509.Certificate.t list;
  key : X509.Private_key.t;
  cert_pem : string;
  key_pem : string;
  fingerprint_hex : string;
}

val create_ca : ?now:Ptime.t -> ?common_name:string -> unit -> ca

val issue_server_cert :
  ?now:Ptime.t ->
  ?valid_from_offset_s:float ->
  ?valid_until_offset_s:float ->
  ?key_type:X509.Key_type.t ->
  ca:ca ->
  hosts:string list ->
  unit ->
  issued

val write_issued_atomic :
  dir:string -> cert_name:string -> key_name:string -> issued -> string * string
(** Writes [cert_pem] and [key_pem] to temporary files and atomically renames
    them into [dir/cert_name] and [dir/key_name]. *)
