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
  | Error issues ->
      invalid_arg (Camavel.Config.Boot_error.to_human_string issues)

let with_env ?dotenv_path ?database_url fn =
  let starter_cfg = load_config_exn ?dotenv_path ?database_url () in
  Camavel.Dev.with_env ?dotenv_path ?database_url (fun env ->
      fn (starter_cfg, env))

let with_tx ?dotenv_path ?database_url fn =
  Camavel.Dev.with_tx ?dotenv_path ?database_url fn
