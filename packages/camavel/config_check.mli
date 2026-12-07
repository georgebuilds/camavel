(** Production configuration, secret entropy, and asset preflight verifier
    backing [camavel config:check]. *)

(** {1 Types and operations} *)

type severity = Pass | Warn | Fail

type check_item = {
  id : string;
  key : string;
  status : severity;
  code : string;
  message : string;
  remediation : string option;
}
(** Structured preflight check item. Does not contain raw [Secret.t] bytes,
    prefixes, or unredacted [Database_url.t] credentials. *)

type report = {
  target_env : Config.App_env.t;
  ok : bool;
  fingerprint : string option;
  checks : check_item list;
  boot_issues : Config.Boot_error.issue list;
}

val shannon_entropy_bits_per_byte : string -> float
(** Computes empirical Shannon entropy in bits per byte ([0.0 .. 8.0]) over a
    decoded byte sequence without retaining or printing the input. *)

val check_app_key_entropy : raw_app_key:string option -> check_item
(** Decodes [raw_app_key] via [Secret.decode_app_key] (requiring [>= 32] decoded
    bytes) and verifies production cryptographic quality:
    - Rejects known documentation or starter example digests (compared strictly
      via SHA-256 + [Eqaf.equal]).
    - Rejects keys with fewer than [16] distinct byte values or Shannon entropy
      below [3.5] bits/byte (catching all-zero, repeated-character, or
      sequential ASCII placeholders).
    - Emits code ["app_key_valid"] on pass, or ["app_key_missing"],
      ["app_key_decode_failed"], or ["app_key_low_entropy"] on failure. *)

type tls_preflight_result = Tls_pem_check.preflight_result

type tls_verifier =
  cert_path:string ->
  key_path:string ->
  min_days:int ->
  now:Ptime.t ->
  tls_preflight_result

val evaluate :
  ?target_env:Config.App_env.t ->
  ?public_dir_override:string ->
  ?allow_local_https:bool ->
  ?allow_direct_http_edge:bool ->
  ?allow_chaos_probes:bool ->
  ?tls_min_days:int ->
  ?now:Ptime.t ->
  ?tls_verifier:tls_verifier ->
  source:Config.Source.t ->
  file_exists:(string -> bool) ->
  file_size:(string -> int64 option) ->
  unit ->
  report
(** Evaluates [Config.decode source] alongside operational readiness checks.
    When effective [target_env = Production], enforces: 1. [app_key_entropy]:
    [APP_KEY] passes [check_app_key_entropy]. 2. [app_url_https]: [APP_URL]
    parses as an ["https://"] URI without userinfo, query, or fragment, and its
    host is not ["localhost"], ["127.0.0.1"], ["0.0.0.0"], or ["::1"] unless
    [allow_local_https = true] (set via [CAMAVEL_ALLOW_LOCAL_HTTPS=true] for
    local Caddy TLS staging); also requires secure cookies to be enabled. 3.
    [database_url_postgres]: [DATABASE_URL] uses [Camavel_db.Dialect.Postgres]
    (failing SQLite with ["sqlite_forbidden_in_production"] unless
    [CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION=true], which emits [Warn]). 4.
    [vite_manifest_present]: [CAMAVEL_VITE_ORIGIN] is unset,
    [Camavel_inertia.Vite.resolve] locates
    [<public_dir>/build/.vite/manifest.json] (or
    [<public_dir>/build/manifest.json]), resolves ["resources/js/app.ts"], and
    verifies every referenced JS and CSS file exists with size [> 0L]. 5.
    [trusted_proxies_cidr]: [TRUSTED_PROXIES] parses cleanly via
    [Camavel_http.Trusted_proxy.parse_csv], is non-empty when binding TCP
    (unless [allow_direct_http_edge = true] via
    [CAMAVEL_DIRECT_HTTP_EDGE=true]), and does not contain wildcard or overly
    broad ranges ([0.0.0.0/0], [::/0], IPv4 prefix [< 8], or IPv6 prefix
    [< 16]). 6. [production_drivers_and_probes]: rejects
    [SESSION_DRIVER=memory], rejects [MAIL_DRIVER=capture] unless
    [CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION=true], validates opted-in HTTP
    mail or S3 credentials, and fails if [CAMAVEL_ENABLE_CHAOS_PROBES=true]
    unless [allow_chaos_probes = true]. *)

val report_to_yojson : report -> Yojson.Safe.t
(** Deterministic JSON payload embedded as [data] inside CLI envelopes
    ([schemaVersion: 1]). *)
