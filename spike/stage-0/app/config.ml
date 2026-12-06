module Secret = struct
  type t = string

  let of_string s = s
  let expose_for_crypto t = t
  let pp fmt _ = Format.pp_print_string fmt "<redacted-secret>"
end

module Database_url = struct
  type t = Uri.t

  let of_string s = Uri.of_string s
  let to_uri t = t

  let pp fmt uri =
    let redacted =
      match Uri.password uri with
      | Some _ -> Uri.with_password uri (Some "REDACTED")
      | None -> uri
    in
    Format.pp_print_string fmt (Uri.to_string redacted)
end

type t = {
  host : string;
  port : int;
  database_url : Database_url.t;
  app_key : Secret.t;
  secure_cookies : bool;
  allowed_origins : string list;
  asset_version : string;
  dev_vite_origin : string option;
  public_dir : string;
}

let getenv_default name default =
  match Sys.getenv_opt name with
  | Some v when String.length (String.trim v) > 0 -> String.trim v
  | _ -> default

let parse_origins raw =
  String.split_on_char ',' raw
  |> List.map String.trim
  |> List.filter (fun s -> String.length s > 0)

let from_env () =
  let host = getenv_default "HOST" "127.0.0.1" in
  let port =
    match Sys.getenv_opt "PORT" with
    | Some s -> (match int_of_string_opt (String.trim s) with Some p -> p | None -> 8000)
    | None -> 8000
  in
  let database_url =
    Database_url.of_string
      (getenv_default "DATABASE_URL"
         "postgresql://postgres:postgres@127.0.0.1:5432/laravel_ml_dev")
  in
  let app_key =
    Secret.of_string (getenv_default "APP_KEY" "dev-only-app-key-change-in-production")
  in
  let secure_cookies =
    match Sys.getenv_opt "APP_SECURE_COOKIES" with
    | Some ("1" | "true" | "TRUE") -> true
    | _ -> false
  in
  let allowed_origins =
    match Sys.getenv_opt "ALLOWED_ORIGINS" with
    | Some raw -> parse_origins raw
    | None ->
        [
          Printf.sprintf "http://%s:%d" host port;
          Printf.sprintf "http://localhost:%d" port;
        ]
  in
  let asset_version = getenv_default "ASSET_VERSION" "v1" in
  let dev_vite_origin =
    match Sys.getenv_opt "LARAVEL_ML_VITE_ORIGIN" with
    | Some s when String.length (String.trim s) > 0 -> Some (String.trim s)
    | _ -> (
        match Sys.getenv_opt "VITE_DEV_ORIGIN" with
        | Some s when String.length (String.trim s) > 0 -> Some (String.trim s)
        | _ -> None)
  in
  let public_dir = getenv_default "PUBLIC_DIR" "public" in
  {
    host;
    port;
    database_url;
    app_key;
    secure_cookies;
    allowed_origins;
    asset_version;
    dev_vite_origin;
    public_dir;
  }

let make_test ?(database_url = "sqlite3:///tmp/laravel_ml_test.sqlite3")
    ?(asset_version = "test-v1") ?(public_dir = "public") () =
  {
    host = "127.0.0.1";
    port = 18300;
    database_url = Database_url.of_string database_url;
    app_key = Secret.of_string "test-secret-key";
    secure_cookies = false;
    allowed_origins = [];
    asset_version;
    dev_vite_origin = None;
    public_dir;
  }
