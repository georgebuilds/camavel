(** Applicative startup configuration decoding with fail-closed production
    guards and typed environment sources. *)

(** {1 Modules and types} *)

module App_env : sig
  type t = Development | Test | Production

  val to_string : t -> string
  val of_string : string -> (t, string) result
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

module Boot_error : sig
  type issue = { key : string; code : string; message : string }
  type t = issue list

  val to_yojson : t -> Yojson.Safe.t
  (** Emits
      [{"schemaVersion": 1, "status": "error", "error": "invalid_configuration",
       "issueCount": ..., "issues": [...]}]. *)

  val to_human_string : t -> string
  val pp : Format.formatter -> t -> unit
end

module Source : sig
  type t

  val make :
    ?dotenv:(string * string) list -> env:(string -> string option) -> unit -> t
  (** Process [env] takes precedence over [dotenv] when [env key] returns
      [Some _]. An explicit empty string [DATABASE_URL=""] in [env] shadows
      [dotenv] rather than falling through silently. *)

  val of_process : ?dotenv:(string * string) list -> unit -> t
  val of_assoc : ?dotenv:(string * string) list -> (string * string) list -> t
  val get : t -> string -> string option
  val require_nonempty : t -> key:string -> (string, Boot_error.t) result
  val optional_nonempty : t -> key:string -> string option

  module Syntax : sig
    val ( let+ ) :
      ('a, Boot_error.t) result -> ('a -> 'b) -> ('b, Boot_error.t) result

    val ( and+ ) :
      ('a, Boot_error.t) result ->
      ('b, Boot_error.t) result ->
      ('a * 'b, Boot_error.t) result
  end
end

type cache_driver = In_memory | Sql_shared

val cache_driver_to_string : cache_driver -> string
val cache_driver_of_string : string -> (cache_driver, string) result

type rate_limit_driver = Rate_limit_memory | Rate_limit_sql

val rate_limit_driver_to_string : rate_limit_driver -> string
val rate_limit_driver_of_string : string -> (rate_limit_driver, string) result

type log_format = Json | Pretty

val log_format_to_string : log_format -> string
val log_format_of_string : string -> (log_format, string) result
val log_level_to_string : Logs.level -> string
val log_level_of_string : string -> (Logs.level, string) result

type t = {
  app_env : App_env.t;
  app_name : string;
  app_url : string;
  app_key : Secret.t;
  host : string;
  port : int;
  database_url : Camavel_db.Database_url.t;
  allow_sqlite_in_production : bool;
  db_pool_max_size : int;
  secure_cookies : bool;
  session_driver : Camavel_http.Session_store.driver_kind;
  session_cookie_name : string;
  session_ttl_s : int;
  session_idle_ttl_s : int;
  session_absolute_ttl_s : int;
  session_remember_ttl_s : int;
  allowed_origins : string list;
  asset_version : string;
  dev_vite_origin : string option;
  public_dir : string;
  storage_local_root : string;
  mail_capture_dir : string;
  mail_from_address : string;
  mail_from_name : string;
  request_deadline_s : float;
  header_read_timeout_s : float;
  idle_keepalive_timeout_s : float;
  max_body_bytes : int;
  shutdown_drain_s : float;
  executor_pool_domains : int;
  trusted_proxies : Camavel_http.Trusted_proxy.t;
  hsts_max_age_s : int;
  csp_override : string option;
  cache_driver : cache_driver;
  cache_key_prefix : string;
  cache_l1_max_entries : int;
  rate_limit_driver : rate_limit_driver;
  allow_memory_rate_limit_in_production : bool;
  schedule_timezone : Schedule_cron.Timezone.t;
  log_level : Logs.level;
  log_format : log_format;
  readyz_timeout_s : float;
  shutdown_readiness_grace_s : float;
  metrics_bearer_token : Secret.t option;
  inertia_encrypt_history : bool;
  inertia_ssr_url : string option;
  inertia_ssr_timeout_ms : int;
}

val decode : Source.t -> (t, Boot_error.t) result
(** Validates all keys applicatively and enforces the production database
    honesty rule. *)

val load :
  ?fs:Eio.Fs.dir_ty Eio.Path.t ->
  ?dotenv_path:string ->
  ?env:(string -> string option) ->
  unit ->
  (t, Boot_error.t) result
(** Reads optional [dotenv_path] (default [".env"]), overlays [env] (default
    [Sys.getenv_opt]), and runs [decode]. Dotenv syntax errors are reported as
    [Boot_error.issue] items alongside variable validation issues. *)

val mail_capture_allowed_in_production :
  ?env:(string -> string option) -> unit -> bool
(** Whether [CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION] is [true] or [1] in the
    process environment, or in the dotenv file at [CAMAVEL_DOTENV_PATH], [.env],
    or [starter/.env]. *)

val fingerprint : t -> string
(** Lowercase 64-hex SHA-256 digest over canonical non-secret configuration JSON
    ([schemaVersion: 1]). Excludes [app_key] and database credentials. *)

val session_ttl_policy : t -> Camavel_http.Session_store.ttl_policy

val make_test :
  ?app_env:App_env.t ->
  ?app_url:string ->
  ?database_url:string ->
  ?app_key_raw:string ->
  ?asset_version:string ->
  ?storage_local_root:string ->
  ?mail_capture_dir:string ->
  ?mail_from_address:string ->
  ?mail_from_name:string ->
  ?request_deadline_s:float ->
  ?shutdown_drain_s:float ->
  ?session_driver:Camavel_http.Session_store.driver_kind ->
  ?trusted_proxies:Camavel_http.Trusted_proxy.t ->
  ?hsts_max_age_s:int ->
  ?csp_override:string ->
  ?cache_driver:cache_driver ->
  ?cache_key_prefix:string ->
  ?cache_l1_max_entries:int ->
  ?rate_limit_driver:rate_limit_driver ->
  ?allow_memory_rate_limit_in_production:bool ->
  ?schedule_timezone:Schedule_cron.Timezone.t ->
  ?log_level:Logs.level ->
  ?log_format:log_format ->
  ?readyz_timeout_s:float ->
  ?shutdown_readiness_grace_s:float ->
  ?metrics_bearer_token:Secret.t ->
  ?inertia_encrypt_history:bool ->
  ?inertia_ssr_url:string ->
  ?inertia_ssr_timeout_ms:int ->
  unit ->
  t

val pp : Format.formatter -> t -> unit
(** Redacts [app_key] and [database_url] via their [pp] formatters. *)
