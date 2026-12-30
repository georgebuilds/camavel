(** Explicit runtime capability record threaded through direct-style Eio
    handlers, queue workers, and scheduled tasks without global state. *)

(** {1 Types and operations} *)

type t = {
  config : Config.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  fs : Eio.Fs.dir_ty Eio.Path.t;
  net : [ `Generic ] Eio.Net.ty Eio.Resource.t;
  executor_pool : Eio.Executor_pool.t;
  db : Camavel_db.Pool.t;
  sessions : Camavel_http.Session.Store.t;
  mail : Mail.t;
  storage : Storage.t;
  local_cache : Cache.t;
  cache : Cache.t;
  rate_limiter : Camavel_http.Rate_limit.Store.t;
  asset_version : string Atomic.t;
  telemetry : Telemetry.t;
  shutdown : Shutdown.t option;
}

type mail_factory =
  net:[ `Generic ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  Config.t ->
  Mail.t option
(** Builds the application's mail transport. [None] keeps the default of
    capturing mail on local disk, which {!make} refuses in production. *)

exception Mail_transport_required of string
(** Raised by {!make} and {!with_live} when [config.app_env] is [Production],
    [?mail] is absent, and [CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION] is not
    [true]. The message lists the steps that install a driver or allow capture.
*)

val build_mail :
  ?make_mail:mail_factory ->
  net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
  clock:_ Eio.Time.clock ->
  Config.t ->
  Mail.t option
(** Applies [make_mail] to widened capabilities, for use as [?mail]. *)

val make :
  config:Config.t ->
  clock:_ Eio.Time.clock ->
  fs:_ Eio.Path.t ->
  net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
  executor_pool:Eio.Executor_pool.t ->
  db:Camavel_db.Pool.t ->
  ?sessions:Camavel_http.Session.Store.t ->
  ?mail:Mail.t ->
  ?storage:Storage.t ->
  ?local_cache:Cache.t ->
  ?cache:Cache.t ->
  ?rate_limiter:Camavel_http.Rate_limit.Store.t ->
  ?telemetry:Telemetry.t ->
  ?shutdown:Shutdown.t ->
  unit ->
  t

val with_live :
  sw:Eio.Switch.t ->
  stdenv:Eio_unix.Stdenv.base ->
  config:Config.t ->
  ?sessions:Camavel_http.Session.Store.t ->
  ?mail:Mail.t ->
  ?storage:Storage.t ->
  ?local_cache:Cache.t ->
  ?cache:Cache.t ->
  ?rate_limiter:Camavel_http.Rate_limit.Store.t ->
  ?telemetry:Telemetry.t ->
  ?shutdown:Shutdown.t ->
  (t -> 'a) ->
  'a
(** Initializes [Mirage_crypto_rng_unix.use_default ()] idempotently, creates
    the multicore [Eio.Executor_pool.t], opens [Camavel_db.Pool.with_pool], and
    wires default sessions, local mail capture (see {!Mail_transport_required}
    for production), local disk storage, process-local [local_cache], configured
    [cache] ([Cache.Sql] or [Cache.Memory]), and configured [rate_limiter]
    ([Rate_limit.Store.sql] or [Rate_limit.Store.in_memory]). *)

val current_asset_version : t -> string
val set_asset_version : t -> string -> unit
