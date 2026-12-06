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

let ensure_rng = Rng_init.ensure

let default_sessions ~(db : Camavel_db.Pool.t) (config : Config.t) =
  let policy = Config.session_ttl_policy config in
  match config.session_driver with
  | Camavel_http.Session_store.Database ->
      Camavel_http.Session_store.database ~pool:db ~policy
        ~cookie_name:config.session_cookie_name ()
  | Camavel_http.Session_store.Cookie_aead ->
      let codec =
        Camavel_http.Session.Codec.create
          ~key_material:(Secret.expose_for_crypto config.app_key)
          ~cookie_name:config.session_cookie_name
          ~ttl_s:config.session_idle_ttl_s ()
      in
      Camavel_http.Session_store.cookie_aead ~codec ~policy
        ~cookie_name:config.session_cookie_name ()
  | Camavel_http.Session_store.In_memory ->
      Camavel_http.Session_store.in_memory ~policy
        ~cookie_name:config.session_cookie_name ()

let default_local_cache ~clock (config : Config.t) =
  Cache.Memory.service
    (Cache.Memory.create ~clock ~prefix:config.cache_key_prefix
       ~max_entries:config.cache_l1_max_entries ())

let default_cache ~clock ~db ~local_cache (config : Config.t) =
  match config.cache_driver with
  | Config.In_memory -> local_cache
  | Config.Sql_shared ->
      Cache.Sql.make ~clock ~prefix:config.cache_key_prefix db

let default_rate_limiter ~clock ~db (config : Config.t) =
  match config.rate_limit_driver with
  | Config.Rate_limit_memory ->
      Camavel_http.Rate_limit.Store.in_memory ~clock ()
  | Config.Rate_limit_sql ->
      let hmac_subkey =
        Secret.derive_subkey config.app_key
          ~context:"camavel.http.rate_limit.v1" ~bytes_len:32
      in
      Camavel_http.Rate_limit.Store.sql ~clock ~hmac_subkey db

let make ~config ~clock ~fs ~net ~executor_pool ~db ?sessions ?mail ?storage
    ?local_cache ?cache ?rate_limiter ?telemetry ?shutdown () =
  let clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let fs = (fs :> Eio.Fs.dir_ty Eio.Path.t) in
  let net = (net :> [ `Generic ] Eio.Net.ty Eio.Resource.t) in
  let sessions =
    match sessions with Some s -> s | None -> default_sessions ~db config
  in
  let mail =
    match mail with
    | Some m -> m
    | None -> Mail.capture_local ~fs ~clock ~dir:config.mail_capture_dir
  in
  let storage =
    match storage with
    | Some s -> s
    | None -> Storage.local_disk ~fs ~clock ~root:config.storage_local_root
  in
  let local_cache =
    match local_cache with
    | Some c -> c
    | None -> default_local_cache ~clock config
  in
  let cache =
    match cache with
    | Some c -> c
    | None -> default_cache ~clock ~db ~local_cache config
  in
  let rate_limiter =
    match rate_limiter with
    | Some rl -> rl
    | None -> default_rate_limiter ~clock ~db config
  in
  let telemetry =
    match telemetry with
    | Some t -> t
    | None -> Telemetry.create ~clock ~config ()
  in
  let asset_version = Atomic.make config.asset_version in
  {
    config;
    clock;
    fs;
    net;
    executor_pool;
    db;
    sessions;
    mail;
    storage;
    local_cache;
    cache;
    rate_limiter;
    asset_version;
    telemetry;
    shutdown;
  }

let with_live ~sw ~stdenv ~(config : Config.t) ?sessions ?mail ?storage
    ?local_cache ?cache ?rate_limiter ?telemetry ?shutdown fn =
  ensure_rng ();
  Printexc.record_backtrace true;
  let clock = Eio.Stdenv.clock stdenv in
  let clock_res = (clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let fs = Eio.Stdenv.cwd stdenv in
  let net = Eio.Stdenv.net stdenv in
  let telemetry =
    match telemetry with
    | Some t -> t
    | None -> Telemetry.create ~clock:clock_res ~config ()
  in
  Telemetry.Log.install ~clock:clock_res
    ~redactor:(Telemetry.redactor telemetry)
    ~format:config.log_format ~level:config.log_level ();
  Telemetry.install_process_hooks telemetry;
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:config.executor_pool_domains
      (Eio.Stdenv.domain_mgr stdenv)
  in
  let pool_cfg =
    Camavel_db.Pool.default_config ~max_size:config.db_pool_max_size
      (Camavel_db.Database_url.expose_uri_for_driver config.database_url)
  in
  Camavel_db.Pool.with_pool ~sw ~clock ~stdenv ~config:pool_cfg (fun db ->
      let env =
        make ~config ~clock ~fs ~net ~executor_pool ~db ?sessions ?mail ?storage
          ?local_cache ?cache ?rate_limiter ~telemetry ?shutdown ()
      in
      fn env)

let current_asset_version env = Atomic.get env.asset_version
let set_asset_version env ver = Atomic.set env.asset_version ver
