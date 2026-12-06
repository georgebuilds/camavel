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
  cache : Cache.t;
  asset_version : string Atomic.t;
}

let rng_initialized = Atomic.make false

let ensure_rng () =
  if not (Atomic.get rng_initialized) then
    if Atomic.compare_and_set rng_initialized false true then
      Mirage_crypto_rng_unix.use_default ()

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

let make ~config ~clock ~fs ~net ~executor_pool ~db ?sessions ?mail ?storage
    ?cache () =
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
  let cache =
    match cache with Some c -> c | None -> Cache.in_memory ~clock ()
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
    cache;
    asset_version;
  }

let with_live ~sw ~stdenv ~(config : Config.t) ?sessions ?mail ?storage ?cache
    fn =
  ensure_rng ();
  let clock = Eio.Stdenv.clock stdenv in
  let fs = Eio.Stdenv.cwd stdenv in
  let net = Eio.Stdenv.net stdenv in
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
          ?cache ()
      in
      fn env)

let current_asset_version env = Atomic.get env.asset_version
let set_asset_version env ver = Atomic.set env.asset_version ver
