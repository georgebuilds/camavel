let ensure_rng = Rng_init.ensure

let resolve_env_lookup ?database_url () =
  let db_override =
    match database_url with
    | Some raw when String.length (String.trim raw) > 0 ->
        Some (String.trim raw)
    | _ -> None
  in
  let dialect_override =
    match db_override with
    | None -> None
    | Some raw -> (
        match Camavel_db.Database_url.parse raw with
        | Ok u ->
            Some
              (Camavel_db.Dialect.to_string (Camavel_db.Database_url.dialect u))
        | Error _ -> None)
  in
  fun key ->
    match (key, db_override, dialect_override) with
    | "DATABASE_URL", Some v, _ -> Some v
    | "DB_CONNECTION", _, Some d -> Some d
    | _ -> Sys.getenv_opt key

let default_dotenv_path ?dotenv_path () =
  match dotenv_path with
  | Some _ as explicit -> explicit
  | None ->
      if Sys.file_exists ".env" then Some ".env"
      else if Sys.file_exists "starter/.env" then Some "starter/.env"
      else None

let load_config_exn ?dotenv_path ?database_url () =
  let dotenv_path = default_dotenv_path ?dotenv_path () in
  let env = resolve_env_lookup ?database_url () in
  match Config.load ?dotenv_path ~env () with
  | Ok cfg -> cfg
  | Error issues -> invalid_arg (Config.Boot_error.to_human_string issues)

let with_env ?dotenv_path ?database_url fn =
  let config = load_config_exn ?dotenv_path ?database_url () in
  let app_name =
    match Sys.getenv_opt "DB_APPLICATION_NAME" with
    | Some s when String.length (String.trim s) > 0 -> String.trim s
    | _ -> "camavel_tinker"
  in
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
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
      ~application_name:app_name
      (Camavel_db.Database_url.expose_uri_for_driver config.database_url)
  in
  Camavel_db.Pool.with_pool ~sw ~clock ~stdenv ~config:pool_cfg (fun db ->
      let mail =
        if
          Config.App_env.equal config.app_env Config.App_env.Production
          && not (Config.mail_capture_allowed_in_production ())
        then
          Some
            (Mail.Driver.make ~driver_name:"unconfigured" ~send:(fun _ ->
                 Error
                   (`Transport_failed
                      "Camavel.Dev does not configure a mail transport in \
                       production; queue the message for a worker instead")))
        else None
      in
      let env = Env.make ~config ~clock ~fs ~net ~executor_pool ~db ?mail () in
      Fun.protect
        ~finally:(fun () -> Camavel_db.Pool.drain env.db ~timeout_s:3.0)
        (fun () -> fn env))

let with_tx ?dotenv_path ?database_url fn =
  with_env ?dotenv_path ?database_url (fun env ->
      match Camavel_db.Tx.transaction env.db (fun tx -> Ok (fn tx)) with
      | Ok value -> value
      | Error (`Unreachable : [ `Unreachable ]) -> assert false)
