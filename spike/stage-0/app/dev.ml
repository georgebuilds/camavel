let make_repl_config ?database_url () =
  let base = Config.from_env () in
  match database_url with
  | Some raw when String.length (String.trim raw) > 0 ->
      { base with database_url = Config.Database_url.of_string (String.trim raw) }
  | _ -> base

let with_env ?database_url f =
  let config = make_repl_config ?database_url () in
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let net = (stdenv#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t) in
  let app_name =
    match Sys.getenv_opt "DB_APPLICATION_NAME" with
    | Some s when String.length (String.trim s) > 0 -> String.trim s
    | _ -> "laravel_ml_utop"
  in
  let pool_cfg =
    Framework.Db.default_config ~application_name:app_name
      (Config.Database_url.to_uri config.database_url)
  in
  Framework.Db.Pool.with_pool ~sw ~clock ~stdenv ~config:pool_cfg (fun db ->
    let asset_version = Atomic.make config.asset_version in
    let inertia = Application.make_inertia_config ~config ~asset_version () in
    let env = Env.make ~clock ~net ~db ~config ~inertia ~asset_version () in
    Fun.protect
      ~finally:(fun () -> Framework.Db.Pool.drain db ~timeout_s:3.0)
      (fun () -> f env))

let with_tx ?database_url f =
  with_env ?database_url (fun env ->
    match Framework.Db.transaction env.db (fun tx -> Ok (f tx)) with
    | Ok value -> value
    | Error (`Unreachable : [ `Unreachable ]) -> assert false)
