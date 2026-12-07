(** Hardened pure-OCaml OCaml-TLS server configuration enforcing TLS 1.3 and TLS
    1.2, AEAD forward-secret ciphers, ALPN [http/1.1], SNI multi-cert maps, and
    key-to-certificate public-key matching. *)

(** {1 Types and operations} *)

type cert_files = { cert_chain_path : string; private_key_path : string }

type config = {
  default_cert : cert_files;
  sni_certs : (string * cert_files) list;
      (** Optional lowercased DNS hostname -> certificate/key pair overrides. *)
  alpn_protocols : string list;  (** Defaults strictly to [["http/1.1"]]. *)
  handshake_timeout_s : float;
      (** Defaults to [10.0] seconds to prevent slowloris TLS handshake
          exhaustion. *)
  min_validity_days : int;  (** Defaults to [14] days for preflight checks. *)
}

type error =
  | File_unreadable of { path : string; reason : string }
  | Invalid_cert_pem of { path : string; reason : string }
  | Empty_cert_chain of { path : string }
  | Invalid_key_pem of { path : string; reason : string }
  | Key_cert_mismatch of { cert_path : string; key_path : string }
  | Certificate_expired of { cert_path : string; not_after : Ptime.t }
  | Certificate_not_yet_valid of { cert_path : string; not_before : Ptime.t }
  | Invalid_sni_hostname of string
  | Tls_config_error of string

val pp_error : Format.formatter -> error -> unit
val error_to_string : error -> string

val allowed_ciphers : Tls.Ciphersuite.ciphersuite list
(** Strictly curated AEAD forward-secret suites: TLS 1.3: [AES_256_GCM_SHA384],
    [AES_128_GCM_SHA256], [CHACHA20_POLY1305_SHA256]. TLS 1.2:
    [ECDHE_ECDSA]/[ECDHE_RSA]/[DHE_RSA] with [AES_256_GCM_SHA384],
    [AES_128_GCM_SHA256], or [CHACHA20_POLY1305_SHA256]. Excludes TLS 1.0, TLS
    1.1, CBC suites, RC4, 3DES, and static RSA key exchange. *)

type loaded_bundle = {
  tls_server : Tls.Config.server;
  leaf_fingerprints : (string * string) list;
      (** [(label, sha256_hex)] for the default cert and every SNI cert. *)
  min_not_after : Ptime.t;
}

val load_bundle :
  ?now:Ptime.t ->
  ?require_unexpired:bool ->
  config ->
  (loaded_bundle, error) result
(** Reads PEM files from disk, validates non-empty X.509 certificate chains,
    verifies exact leaf public-key equality against [X509.Private_key.public],
    enforces [version = (`TLS_1_2, `TLS_1_3)], [ciphers = allowed_ciphers], and
    [alpn_protocols], and rejects expired certificates when
    [require_unexpired = true] (default [true]). *)

val of_env :
  Camavel.Config.Source.t -> (config option, Camavel.Config.Boot_error.t) result
(** Parses [TLS_CERT_PATH], [TLS_KEY_PATH], optional [TLS_SNI_MAP]
    (["host1=cert1:key1,host2=cert2:key2"]), and
    [TLS_HANDSHAKE_TIMEOUT_SECONDS]. Returns [Ok None] when neither
    [TLS_CERT_PATH] nor [TLS_KEY_PATH] is set, and fails closed with
    [tls_config_incomplete] if only one is set. *)
