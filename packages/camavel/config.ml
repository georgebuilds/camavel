module App_env = struct
  type t = Development | Test | Production

  let to_string = function
    | Development -> "development"
    | Test -> "test"
    | Production -> "production"

  let of_string raw =
    match String.lowercase_ascii (String.trim raw) with
    | "development" | "dev" | "local" -> Ok Development
    | "test" | "testing" -> Ok Test
    | "production" | "prod" -> Ok Production
    | other ->
        Error
          (Printf.sprintf
             "APP_ENV must be development, test, or production (got %S)" other)

  let equal a b =
    match (a, b) with
    | Development, Development -> true
    | Test, Test -> true
    | Production, Production -> true
    | _ -> false

  let pp fmt t = Format.pp_print_string fmt (to_string t)
end

module Boot_error = struct
  type issue = { key : string; code : string; message : string }
  type t = issue list

  let to_yojson issues =
    `Assoc
      [
        ("schemaVersion", `Int 1);
        ("status", `String "error");
        ("error", `String "invalid_configuration");
        ("issueCount", `Int (List.length issues));
        ( "issues",
          `List
            (List.map
               (fun i ->
                 `Assoc
                   [
                     ("key", `String i.key);
                     ("code", `String i.code);
                     ("message", `String i.message);
                   ])
               issues) );
      ]

  let to_human_string issues =
    let header =
      Printf.sprintf "Configuration failed with %d issue(s):"
        (List.length issues)
    in
    let lines =
      List.map
        (fun i -> Printf.sprintf "  - %s [%s]: %s" i.key i.code i.message)
        issues
    in
    String.concat "\n" (header :: lines)

  let pp fmt issues = Format.pp_print_string fmt (to_human_string issues)
end

module Source = struct
  type t = { dotenv : (string * string) list; env : string -> string option }

  let make ?(dotenv = []) ~env () = { dotenv; env }
  let of_process ?(dotenv = []) () = { dotenv; env = Sys.getenv_opt }

  let of_assoc ?(dotenv = []) pairs =
    { dotenv; env = (fun k -> List.assoc_opt k pairs) }

  let get t key =
    match t.env key with
    | Some _ as hit -> hit
    | None -> List.assoc_opt key t.dotenv

  let optional_nonempty t ~key =
    match get t key with
    | Some v ->
        let trimmed = String.trim v in
        if trimmed = "" then None else Some trimmed
    | None -> None

  let require_nonempty t ~key =
    match get t key with
    | None ->
        Error
          [
            {
              Boot_error.key;
              code = "missing_required";
              message = Printf.sprintf "%s is required" key;
            };
          ]
    | Some v ->
        let trimmed = String.trim v in
        if trimmed = "" then
          Error
            [
              {
                Boot_error.key;
                code = "empty";
                message = Printf.sprintf "%s cannot be empty" key;
              };
            ]
        else Ok trimmed

  module Syntax = struct
    let ( let+ ) v f = match v with Ok x -> Ok (f x) | Error _ as e -> e

    let ( and+ ) a b =
      match (a, b) with
      | Ok x, Ok y -> Ok (x, y)
      | Error e1, Error e2 -> Error (e1 @ e2)
      | Error e, Ok _ | Ok _, Error e -> Error e
  end
end

type cache_driver = In_memory | Sql_shared

let cache_driver_to_string = function
  | In_memory -> "memory"
  | Sql_shared -> "database"

let cache_driver_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "database" | "sql" | "sql_shared" -> Ok Sql_shared
  | "memory" | "in_memory" -> Ok In_memory
  | other ->
      Error
        (Printf.sprintf "CACHE_DRIVER must be database or memory (got %S)" other)

type rate_limit_driver = Rate_limit_memory | Rate_limit_sql

let rate_limit_driver_to_string = function
  | Rate_limit_memory -> "memory"
  | Rate_limit_sql -> "database"

let rate_limit_driver_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "database" | "sql" -> Ok Rate_limit_sql
  | "memory" | "in_memory" -> Ok Rate_limit_memory
  | other ->
      Error
        (Printf.sprintf "RATE_LIMIT_DRIVER must be database or memory (got %S)"
           other)

type log_format = Json | Pretty

let log_format_to_string = function Json -> "json" | Pretty -> "pretty"

let log_format_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "json" -> Ok Json
  | "pretty" -> Ok Pretty
  | other ->
      Error (Printf.sprintf "LOG_FORMAT must be json or pretty (got %S)" other)

let log_level_to_string = function
  | Logs.App -> "app"
  | Logs.Error -> "error"
  | Logs.Warning -> "warning"
  | Logs.Info -> "info"
  | Logs.Debug -> "debug"

let log_level_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "debug" -> Ok Logs.Debug
  | "info" -> Ok Logs.Info
  | "warning" | "warn" -> Ok Logs.Warning
  | "error" | "err" -> Ok Logs.Error
  | other ->
      Error
        (Printf.sprintf
           "LOG_LEVEL must be debug, info, warning, or error (got %S)" other)

let slugify_cache_prefix raw =
  let lower = String.lowercase_ascii (String.trim raw) in
  let buf = Buffer.create (String.length lower) in
  let prev_dash = ref true in
  String.iter
    (fun c ->
      match c with
      | 'a' .. 'z' | '0' .. '9' | '_' ->
          Buffer.add_char buf c;
          prev_dash := false
      | _ ->
          if not !prev_dash then (
            Buffer.add_char buf '-';
            prev_dash := true))
    lower;
  let s = Buffer.contents buf in
  let rec trim_end n =
    if n > 0 && s.[n - 1] = '-' then trim_end (n - 1) else n
  in
  let trimmed = String.sub s 0 (trim_end (String.length s)) in
  if String.length trimmed = 0 then "camavel"
  else if String.length trimmed > 64 then String.sub trimmed 0 64
  else trimmed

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

let issue ~key ~code message = Error [ { Boot_error.key; code; message } ]

let parse_bool ~key ~default src =
  match Source.optional_nonempty src ~key with
  | None -> Ok default
  | Some raw -> (
      match String.lowercase_ascii raw with
      | "true" | "1" -> Ok true
      | "false" | "0" -> Ok false
      | _ ->
          issue ~key ~code:"invalid_bool"
            (Printf.sprintf "%s must be true, false, 1, or 0 (got %S)" key raw))

let parse_int_range ~key ~min ~max ~default src =
  match Source.optional_nonempty src ~key with
  | None -> Ok default
  | Some raw -> (
      match int_of_string_opt raw with
      | Some n when n >= min && n <= max -> Ok n
      | _ ->
          issue ~key ~code:"invalid_int_range"
            (Printf.sprintf "%s must be an integer between %d and %d (got %S)"
               key min max raw))

let parse_int_non_negative ~key ~default src =
  match Source.optional_nonempty src ~key with
  | None -> Ok default
  | Some raw -> (
      match int_of_string_opt raw with
      | Some n when n >= 0 -> Ok n
      | _ ->
          issue ~key ~code:"invalid_non_negative_int"
            (Printf.sprintf "%s must be a non-negative integer (got %S)" key raw)
      )

let parse_int_positive ~key ~default src =
  match Source.optional_nonempty src ~key with
  | None -> Ok default
  | Some raw -> (
      match int_of_string_opt raw with
      | Some n when n > 0 -> Ok n
      | _ ->
          issue ~key ~code:"invalid_positive_int"
            (Printf.sprintf "%s must be a positive integer (got %S)" key raw))

let parse_float_positive ~key ~default src =
  match Source.optional_nonempty src ~key with
  | None -> Ok default
  | Some raw -> (
      match float_of_string_opt raw with
      | Some f when Float.is_finite f && f > 0.0 -> Ok f
      | _ ->
          issue ~key ~code:"invalid_positive_float"
            (Printf.sprintf "%s must be a finite positive number (got %S)" key
               raw))

let parse_float_non_negative ~key ~default src =
  match Source.optional_nonempty src ~key with
  | None -> Ok default
  | Some raw -> (
      match float_of_string_opt raw with
      | Some f when Float.is_finite f && f >= 0.0 -> Ok f
      | _ ->
          issue ~key ~code:"invalid_non_negative_float"
            (Printf.sprintf "%s must be a finite non-negative number (got %S)"
               key raw))

let parse_nonempty_default ~key ~default src =
  match Source.get src key with
  | None -> Ok default
  | Some v ->
      let trimmed = String.trim v in
      if trimmed = "" then
        issue ~key ~code:"empty" (Printf.sprintf "%s cannot be empty" key)
      else Ok trimmed

let is_rfc6265_cookie_name s =
  let len = String.length s in
  if len = 0 then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      match s.[i] with
      | 'A' .. 'Z'
      | 'a' .. 'z'
      | '0' .. '9'
      | '!' | '#' | '$' | '%' | '&' | '\'' | '*' | '+' | '-' | '.' | '^' | '_'
      | '`' | '|' | '~' ->
          ()
      | _ -> ok := false
    done;
    !ok

let has_invalid_url_chars s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c <= 0x20 || c >= 0x7f then true else loop (i + 1)
  in
  loop 0

let host_for_url host =
  let h = String.lowercase_ascii host in
  if String.contains h ':' && not (String.starts_with ~prefix:"[" h) then
    "[" ^ h ^ "]"
  else h

let parse_http_url ~key ~require_origin_only raw =
  let trimmed = String.trim raw in
  if trimmed = "" || has_invalid_url_chars trimmed then
    issue ~key ~code:"invalid_url"
      (Printf.sprintf "%s must be a valid http:// or https:// URL" key)
  else
    let u = Uri.of_string trimmed in
    match (Uri.scheme u, Uri.host u) with
    | Some sch, Some host when host <> "" ->
        let sch_l = String.lowercase_ascii sch in
        if sch_l <> "http" && sch_l <> "https" then
          issue ~key ~code:"invalid_url_scheme"
            (Printf.sprintf "%s must use http:// or https:// (got %S)" key
               trimmed)
        else if Option.is_some (Uri.user u) || Option.is_some (Uri.password u)
        then
          issue ~key ~code:"url_userinfo_forbidden"
            (Printf.sprintf "%s must not contain embedded userinfo credentials"
               key)
        else if
          require_origin_only
          && ((Uri.path u <> "" && Uri.path u <> "/")
             || Uri.query u <> []
             || Option.is_some (Uri.fragment u))
        then
          issue ~key ~code:"invalid_origin"
            (Printf.sprintf "%s must be an origin (scheme://host[:port])" key)
        else
          let normalized =
            let port_part =
              match Uri.port u with
              | None -> ""
              | Some 80 when sch_l = "http" -> ""
              | Some 443 when sch_l = "https" -> ""
              | Some p -> Printf.sprintf ":%d" p
            in
            let host_l = host_for_url host in
            if require_origin_only then
              Printf.sprintf "%s://%s%s" sch_l host_l port_part
            else
              let path =
                let p = Uri.path u in
                if p = "/" then "" else p
              in
              Printf.sprintf "%s://%s%s%s" sch_l host_l port_part path
          in
          Ok normalized
    | _ ->
        issue ~key ~code:"invalid_url"
          (Printf.sprintf "%s must be a valid http:// or https:// URL (got %S)"
             key trimmed)

let origin_of_url url =
  let u = Uri.of_string url in
  match (Uri.scheme u, Uri.host u) with
  | Some sch, Some host ->
      let sch_l = String.lowercase_ascii sch in
      let host_l = host_for_url host in
      let port_part =
        match Uri.port u with
        | None -> ""
        | Some 80 when sch_l = "http" -> ""
        | Some 443 when sch_l = "https" -> ""
        | Some p -> Printf.sprintf ":%d" p
      in
      Printf.sprintf "%s://%s%s" sch_l host_l port_part
  | _ -> url

let is_local_http_url url =
  let u = Uri.of_string url in
  match (Uri.scheme u, Uri.host u) with
  | Some sch, Some host ->
      let sch_l = String.lowercase_ascii sch in
      let host_l = String.lowercase_ascii host in
      sch_l = "http"
      && (host_l = "localhost" || host_l = "127.0.0.1" || host_l = "::1")
  | _ -> false

let dedup_preserve xs =
  let rec loop seen acc = function
    | [] -> List.rev acc
    | x :: rest ->
        if List.mem x seen then loop seen acc rest
        else loop (x :: seen) (x :: acc) rest
  in
  loop [] [] xs

let parse_app_key src =
  match Source.get src "APP_KEY" with
  | None ->
      issue ~key:"APP_KEY" ~code:"missing_required"
        "APP_KEY is required (generate at least 32 random bytes, e.g. \
         base64:...)"
  | Some raw -> (
      match Secret.decode_app_key raw with
      | Ok secret -> Ok secret
      | Error `Empty ->
          issue ~key:"APP_KEY" ~code:"empty" "APP_KEY cannot be empty"
      | Error `Invalid_base64 ->
          issue ~key:"APP_KEY" ~code:"invalid_base64"
            "APP_KEY is not valid Base64"
      | Error `Invalid_hex ->
          issue ~key:"APP_KEY" ~code:"invalid_hex"
            "APP_KEY is not valid hexadecimal"
      | Error (`Too_short { decoded_bytes; min_bytes }) ->
          issue ~key:"APP_KEY" ~code:"too_short"
            (Printf.sprintf
               "APP_KEY decoded to %d bytes; at least %d bytes are required"
               decoded_bytes min_bytes))

let parse_db_connection src =
  match Source.optional_nonempty src ~key:"DB_CONNECTION" with
  | None -> Ok None
  | Some raw -> (
      match Camavel_db.Dialect.of_string raw with
      | Ok d -> Ok (Some d)
      | Error msg -> issue ~key:"DB_CONNECTION" ~code:"invalid_dialect" msg)

let parse_database_url ~app_env ~db_conn_opt ~allow_sqlite_in_production src =
  let url_res =
    match Source.get src "DATABASE_URL" with
    | None -> (
        match (app_env, db_conn_opt) with
        | App_env.Production, Some Camavel_db.Dialect.Postgres ->
            issue ~key:"DATABASE_URL" ~code:"missing_required"
              "DATABASE_URL is required when APP_ENV=production"
        | App_env.Production, _ ->
            if allow_sqlite_in_production then
              Camavel_db.Database_url.parse "sqlite3://storage/camavel.sqlite3"
              |> Result.map_error (fun e ->
                  [
                    {
                      Boot_error.key = "DATABASE_URL";
                      code = "invalid_database_url";
                      message = Camavel_db.Database_url.error_to_string e;
                    };
                  ])
            else
              issue ~key:"DATABASE_URL" ~code:"sqlite_disallowed_in_production"
                "APP_ENV=production requires DATABASE_URL pointing to \
                 PostgreSQL 16+; set CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION=true \
                 only to acknowledge single-node SQLite limitations"
        | _, Some Camavel_db.Dialect.Postgres ->
            issue ~key:"DATABASE_URL" ~code:"missing_required"
              "DATABASE_URL is required when DB_CONNECTION=postgres"
        | App_env.Test, _ ->
            Camavel_db.Database_url.parse "sqlite3::memory:"
            |> Result.map_error (fun e ->
                [
                  {
                    Boot_error.key = "DATABASE_URL";
                    code = "invalid_database_url";
                    message = Camavel_db.Database_url.error_to_string e;
                  };
                ])
        | App_env.Development, _ ->
            Camavel_db.Database_url.parse
              "sqlite3://storage/camavel_dev.sqlite3"
            |> Result.map_error (fun e ->
                [
                  {
                    Boot_error.key = "DATABASE_URL";
                    code = "invalid_database_url";
                    message = Camavel_db.Database_url.error_to_string e;
                  };
                ]))
    | Some raw -> (
        match Camavel_db.Database_url.parse raw with
        | Ok u -> Ok u
        | Error `Empty ->
            issue ~key:"DATABASE_URL" ~code:"empty"
              "DATABASE_URL cannot be empty"
        | Error err ->
            let code =
              match err with
              | `Empty -> "empty"
              | `Malformed_uri _ -> "malformed_database_url"
              | `Unsupported_scheme _ -> "unsupported_database_scheme"
              | `Missing_postgres_host _ -> "missing_postgres_host"
              | `Missing_sqlite_target _ -> "missing_sqlite_target"
            in
            issue ~key:"DATABASE_URL" ~code
              (Camavel_db.Database_url.error_to_string err))
  in
  match url_res with
  | Error _ as e -> e
  | Ok db_url -> (
      let actual_dialect = Camavel_db.Database_url.dialect db_url in
      let mismatch_issues =
        match db_conn_opt with
        | Some expected
          when not (Camavel_db.Dialect.equal expected actual_dialect) ->
            [
              {
                Boot_error.key = "DB_CONNECTION";
                code = "dialect_mismatch";
                message =
                  Printf.sprintf
                    "DB_CONNECTION=%s does not match DATABASE_URL dialect (%s)"
                    (Camavel_db.Dialect.to_string expected)
                    (Camavel_db.Dialect.to_string actual_dialect);
              };
            ]
        | _ -> []
      in
      let prod_honesty_issues =
        match (app_env, actual_dialect) with
        | App_env.Production, Camavel_db.Dialect.Sqlite
          when not allow_sqlite_in_production ->
            [
              {
                Boot_error.key = "DATABASE_URL";
                code = "sqlite_disallowed_in_production";
                message =
                  Printf.sprintf
                    "APP_ENV=production requires PostgreSQL 16+ (got %s); set \
                     CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION=true only to \
                     acknowledge single-node SQLite limitations"
                    (Camavel_db.Database_url.to_redacted_string db_url);
              };
            ]
        | _ -> []
      in
      match mismatch_issues @ prod_honesty_issues with
      | [] -> Ok db_url
      | errs -> Error errs)

let parse_allowed_origins ~app_env ~app_url ~host ~port src =
  match Source.optional_nonempty src ~key:"ALLOWED_ORIGINS" with
  | None ->
      let primary = origin_of_url app_url in
      let defaults =
        match app_env with
        | App_env.Production -> [ primary ]
        | App_env.Development | App_env.Test ->
            let host_origin =
              origin_of_url (Printf.sprintf "http://%s:%d" host port)
            in
            let localhost_origin =
              origin_of_url (Printf.sprintf "http://localhost:%d" port)
            in
            dedup_preserve [ primary; host_origin; localhost_origin ]
      in
      Ok defaults
  | Some raw ->
      let parts =
        String.split_on_char ',' raw
        |> List.map String.trim
        |> List.filter (fun s -> s <> "")
      in
      if parts = [] then
        issue ~key:"ALLOWED_ORIGINS" ~code:"empty"
          "ALLOWED_ORIGINS cannot be empty when specified"
      else
        let rec loop ok_acc err_acc = function
          | [] ->
              if err_acc = [] then Ok (dedup_preserve (List.rev ok_acc))
              else Error (List.rev err_acc)
          | item :: rest -> (
              match
                parse_http_url ~key:"ALLOWED_ORIGINS" ~require_origin_only:true
                  item
              with
              | Ok norm -> loop (norm :: ok_acc) err_acc rest
              | Error errs -> loop ok_acc (List.rev_append errs err_acc) rest)
        in
        loop [] [] parts

let strip_ipv6_brackets s =
  let len = String.length s in
  if len >= 2 && s.[0] = '[' && s.[len - 1] = ']' then String.sub s 1 (len - 2)
  else s

let parse_bind_host src =
  let key =
    match Source.get src "HOST" with Some _ -> "HOST" | None -> "APP_HOST"
  in
  match parse_nonempty_default ~key ~default:"127.0.0.1" src with
  | Error _ as e -> e
  | Ok raw -> (
      let bare = strip_ipv6_brackets raw in
      if String.equal (String.lowercase_ascii bare) "localhost" then Ok bare
      else
        match Unix.inet_addr_of_string bare with
        | _ -> Ok bare
        | exception Failure _ ->
            issue ~key ~code:"invalid_bind_host"
              (Printf.sprintf
                 "%s %S must be localhost or a valid IPv4/IPv6 address" key raw)
      )

let default_executor_domains () =
  let cores = Domain.recommended_domain_count () in
  max 1 (min 4 (cores - 1))

let decode src =
  let open Source.Syntax in
  let app_env_res =
    match Source.optional_nonempty src ~key:"APP_ENV" with
    | None -> Ok App_env.Development
    | Some raw -> (
        match App_env.of_string raw with
        | Ok env -> Ok env
        | Error msg -> issue ~key:"APP_ENV" ~code:"invalid_app_env" msg)
  in
  let eff_app_env =
    match app_env_res with Ok e -> e | Error _ -> App_env.Development
  in
  let app_name_res =
    parse_nonempty_default ~key:"APP_NAME" ~default:"Camavel" src
  in
  let host_res = parse_bind_host src in
  let port_key =
    match Source.get src "PORT" with Some _ -> "PORT" | None -> "APP_PORT"
  in
  let port_res =
    parse_int_range ~key:port_key ~min:1 ~max:65535 ~default:8000 src
  in
  let eff_host = match host_res with Ok h -> h | Error _ -> "127.0.0.1" in
  let eff_port = match port_res with Ok p -> p | Error _ -> 8000 in
  let app_url_res =
    match Source.optional_nonempty src ~key:"APP_URL" with
    | None -> Ok (Printf.sprintf "http://%s:%d" eff_host eff_port)
    | Some raw -> parse_http_url ~key:"APP_URL" ~require_origin_only:false raw
  in
  let eff_app_url =
    match app_url_res with
    | Ok u -> u
    | Error _ -> Printf.sprintf "http://%s:%d" eff_host eff_port
  in
  let app_key_res = parse_app_key src in
  let db_conn_res = parse_db_connection src in
  let eff_db_conn = match db_conn_res with Ok d -> d | Error _ -> None in
  let allow_sqlite_res =
    parse_bool ~key:"CAMAVEL_ALLOW_SQLITE_IN_PRODUCTION" ~default:false src
  in
  let eff_allow_sqlite =
    match allow_sqlite_res with Ok b -> b | Error _ -> false
  in
  let db_url_res =
    parse_database_url ~app_env:eff_app_env ~db_conn_opt:eff_db_conn
      ~allow_sqlite_in_production:eff_allow_sqlite src
  in
  let default_pool_max =
    match db_url_res with
    | Ok u when Camavel_db.Database_url.dialect u = Camavel_db.Dialect.Postgres
      ->
        10
    | _ -> 4
  in
  let db_pool_max_res =
    parse_int_range ~key:"DB_POOL_MAX_SIZE" ~min:1 ~max:256
      ~default:default_pool_max src
  in
  let default_secure = App_env.equal eff_app_env App_env.Production in
  let secure_cookies_key =
    match Source.get src "APP_SECURE_COOKIES" with
    | Some _ -> "APP_SECURE_COOKIES"
    | None -> (
        match Source.get src "SECURE_COOKIES" with
        | Some _ -> "SECURE_COOKIES"
        | None -> "APP_SECURE_COOKIES")
  in
  let secure_cookies_res =
    match parse_bool ~key:secure_cookies_key ~default:default_secure src with
    | Error _ as e -> e
    | Ok false
      when App_env.equal eff_app_env App_env.Production
           && not (is_local_http_url eff_app_url) ->
        issue ~key:secure_cookies_key ~code:"insecure_cookies_in_production"
          (Printf.sprintf
             "%s cannot be false in production unless APP_URL uses \
              http://localhost or http://127.0.0.1"
             secure_cookies_key)
    | Ok b -> Ok b
  in
  let session_cookie_name_res =
    match
      parse_nonempty_default ~key:"SESSION_COOKIE_NAME"
        ~default:"camavel_session" src
    with
    | Error _ as e -> e
    | Ok name when is_rfc6265_cookie_name name -> Ok name
    | Ok name ->
        issue ~key:"SESSION_COOKIE_NAME" ~code:"invalid_cookie_name"
          (Printf.sprintf
             "SESSION_COOKIE_NAME must be a valid RFC 6265 cookie token (got \
              %S)"
             name)
  in
  let session_driver_res =
    match Source.optional_nonempty src ~key:"SESSION_DRIVER" with
    | None -> Ok Camavel_http.Session_store.Database
    | Some raw -> (
        match Camavel_http.Session_store.driver_kind_of_string raw with
        | Ok d -> Ok d
        | Error msg ->
            issue ~key:"SESSION_DRIVER" ~code:"invalid_session_driver" msg)
  in
  let session_idle_ttl_res =
    match Source.optional_nonempty src ~key:"SESSION_IDLE_TTL_SECONDS" with
    | Some _ ->
        parse_int_positive ~key:"SESSION_IDLE_TTL_SECONDS" ~default:7200 src
    | None -> parse_int_positive ~key:"SESSION_TTL_SECONDS" ~default:7200 src
  in
  let session_absolute_ttl_res =
    parse_int_positive ~key:"SESSION_ABSOLUTE_TTL_SECONDS" ~default:86_400 src
  in
  let session_remember_ttl_res =
    parse_int_positive ~key:"SESSION_REMEMBER_TTL_SECONDS" ~default:2_592_000
      src
  in
  let allowed_origins_res =
    parse_allowed_origins ~app_env:eff_app_env ~app_url:eff_app_url
      ~host:eff_host ~port:eff_port src
  in
  let asset_version_res =
    parse_nonempty_default ~key:"ASSET_VERSION" ~default:"dev" src
  in
  let dev_vite_origin_res =
    match Source.optional_nonempty src ~key:"CAMAVEL_VITE_ORIGIN" with
    | None -> Ok None
    | Some raw -> (
        match
          parse_http_url ~key:"CAMAVEL_VITE_ORIGIN" ~require_origin_only:true
            raw
        with
        | Ok origin -> Ok (Some origin)
        | Error _ as e -> e)
  in
  let public_dir_res =
    parse_nonempty_default ~key:"PUBLIC_DIR" ~default:"public" src
  in
  let storage_local_root_res =
    parse_nonempty_default ~key:"STORAGE_LOCAL_ROOT" ~default:"storage/app" src
  in
  let mail_capture_dir_res =
    parse_nonempty_default ~key:"MAIL_CAPTURE_DIR"
      ~default:"storage/mail-capture" src
  in
  let eff_app_name =
    match app_name_res with Ok n -> n | Error _ -> "Camavel"
  in
  let mail_from_address_res =
    match Source.get src "MAIL_FROM_ADDRESS" with
    | None -> Ok "noreply@camavel.local"
    | Some raw -> (
        if Mail_header.contains_forbidden_ctl ~allow_htab:false raw then
          issue ~key:"MAIL_FROM_ADDRESS" ~code:"invalid_mail_from_address"
            "MAIL_FROM_ADDRESS cannot contain control characters or newlines"
        else
          let trimmed = String.trim raw in
          if trimmed = "" then
            issue ~key:"MAIL_FROM_ADDRESS" ~code:"empty"
              "MAIL_FROM_ADDRESS cannot be empty"
          else
            match Mail_address.make trimmed with
            | Ok addr -> Ok (Mail_address.email addr)
            | Error (`Invalid_recipient _) ->
                issue ~key:"MAIL_FROM_ADDRESS" ~code:"invalid_mail_from_address"
                  (Printf.sprintf
                     "MAIL_FROM_ADDRESS must be a valid email address (got %S)"
                     trimmed))
  in
  let mail_from_name_res =
    match Source.get src "MAIL_FROM_NAME" with
    | None ->
        if Mail_header.contains_forbidden_ctl ~allow_htab:false eff_app_name
        then
          issue ~key:"MAIL_FROM_NAME" ~code:"invalid_mail_from_name"
            "MAIL_FROM_NAME (defaulting from APP_NAME) cannot contain control \
             characters or newlines"
        else Ok eff_app_name
    | Some raw ->
        if Mail_header.contains_forbidden_ctl ~allow_htab:false raw then
          issue ~key:"MAIL_FROM_NAME" ~code:"invalid_mail_from_name"
            "MAIL_FROM_NAME cannot contain control characters or newlines"
        else
          let trimmed = String.trim raw in
          if trimmed = "" then
            issue ~key:"MAIL_FROM_NAME" ~code:"empty"
              "MAIL_FROM_NAME cannot be empty"
          else if String.length trimmed > 255 then
            issue ~key:"MAIL_FROM_NAME" ~code:"invalid_mail_from_name"
              "MAIL_FROM_NAME must be at most 255 bytes"
          else Ok trimmed
  in
  let request_deadline_res =
    parse_float_positive ~key:"REQUEST_DEADLINE_SECONDS" ~default:30.0 src
  in
  let header_read_timeout_res =
    parse_float_positive ~key:"HEADER_READ_TIMEOUT_SECONDS" ~default:5.0 src
  in
  let idle_keepalive_timeout_res =
    parse_float_positive ~key:"IDLE_KEEPALIVE_TIMEOUT_SECONDS" ~default:30.0 src
  in
  let max_body_bytes_res =
    parse_int_positive ~key:"MAX_BODY_BYTES" ~default:1048576 src
  in
  let shutdown_drain_res =
    parse_float_positive ~key:"SHUTDOWN_DRAIN_SECONDS" ~default:5.0 src
  in
  let executor_pool_domains_res =
    parse_int_range ~key:"EXECUTOR_POOL_DOMAINS" ~min:1 ~max:64
      ~default:(default_executor_domains ())
      src
  in
  let trusted_proxies_res =
    match Source.get src "TRUSTED_PROXIES" with
    | None -> Ok Camavel_http.Trusted_proxy.none
    | Some raw -> (
        match Camavel_http.Trusted_proxy.parse_csv raw with
        | Ok tp -> Ok tp
        | Error errs ->
            Error
              (List.map
                 (fun (e : Camavel_http.Trusted_proxy.parse_error) ->
                   {
                     Boot_error.key = "TRUSTED_PROXIES";
                     code = "invalid_trusted_proxy";
                     message =
                       Format.asprintf "Invalid TRUSTED_PROXIES entry %a"
                         Camavel_http.Trusted_proxy.pp_parse_error e;
                   })
                 errs))
  in
  let hsts_default =
    if App_env.equal eff_app_env App_env.Production then 31_536_000 else 0
  in
  let hsts_max_age_res =
    parse_int_non_negative ~key:"HSTS_MAX_AGE_SECONDS" ~default:hsts_default src
  in
  let csp_override_res =
    match Source.optional_nonempty src ~key:"CONTENT_SECURITY_POLICY" with
    | None -> Ok None
    | Some raw ->
        if String.contains raw '\r' || String.contains raw '\n' then
          issue ~key:"CONTENT_SECURITY_POLICY" ~code:"invalid_csp"
            "CONTENT_SECURITY_POLICY cannot contain CR or LF characters"
        else Ok (Some raw)
  in
  let default_cache_driver =
    match eff_app_env with
    | App_env.Test -> In_memory
    | App_env.Development | App_env.Production -> Sql_shared
  in
  let cache_driver_res =
    match Source.optional_nonempty src ~key:"CACHE_DRIVER" with
    | None -> Ok default_cache_driver
    | Some raw -> (
        match cache_driver_of_string raw with
        | Ok d -> Ok d
        | Error msg ->
            issue ~key:"CACHE_DRIVER" ~code:"invalid_cache_driver" msg)
  in
  let cache_key_prefix_res =
    let default_prefix = slugify_cache_prefix eff_app_name in
    match Source.get src "CACHE_KEY_PREFIX" with
    | None -> Ok default_prefix
    | Some raw ->
        let trimmed = String.trim raw in
        let has_ctl =
          let found = ref false in
          String.iter
            (fun c ->
              let code = Char.code c in
              if code <= 0x1F || code = 0x7F then found := true)
            trimmed;
          !found
        in
        if trimmed = "" then
          issue ~key:"CACHE_KEY_PREFIX" ~code:"empty"
            "CACHE_KEY_PREFIX cannot be empty"
        else if has_ctl || String.length trimmed > 64 then
          issue ~key:"CACHE_KEY_PREFIX" ~code:"invalid_cache_key_prefix"
            "CACHE_KEY_PREFIX must be 1..64 bytes free of control characters"
        else Ok trimmed
  in
  let cache_l1_max_entries_res =
    parse_int_range ~key:"CACHE_L1_MAX_ENTRIES" ~min:16 ~max:1_048_576
      ~default:4096 src
  in
  let allow_memory_rl_res =
    parse_bool ~key:"ALLOW_MEMORY_RATE_LIMIT_IN_PRODUCTION" ~default:false src
  in
  let eff_allow_memory_rl =
    match allow_memory_rl_res with Ok b -> b | Error _ -> false
  in
  let default_rate_limit_driver =
    match eff_app_env with
    | App_env.Test -> Rate_limit_memory
    | App_env.Development | App_env.Production -> Rate_limit_sql
  in
  let rate_limit_driver_res =
    match Source.optional_nonempty src ~key:"RATE_LIMIT_DRIVER" with
    | None -> Ok default_rate_limit_driver
    | Some raw -> (
        match rate_limit_driver_of_string raw with
        | Error msg ->
            issue ~key:"RATE_LIMIT_DRIVER" ~code:"invalid_rate_limit_driver" msg
        | Ok Rate_limit_memory
          when App_env.equal eff_app_env App_env.Production
               && not eff_allow_memory_rl ->
            issue ~key:"RATE_LIMIT_DRIVER"
              ~code:"memory_rate_limit_disallowed_in_production"
              "RATE_LIMIT_DRIVER=memory is not allowed in APP_ENV=production \
               unless ALLOW_MEMORY_RATE_LIMIT_IN_PRODUCTION=true is set"
        | Ok d -> Ok d)
  in
  let schedule_timezone_res =
    match Source.optional_nonempty src ~key:"SCHEDULE_TIMEZONE" with
    | None -> Ok Schedule_cron.Timezone.utc
    | Some raw -> (
        match Schedule_cron.Timezone.of_string raw with
        | Ok tz -> Ok tz
        | Error msg ->
            issue ~key:"SCHEDULE_TIMEZONE" ~code:"invalid_schedule_timezone" msg
        )
  in
  let default_log_level =
    match eff_app_env with
    | App_env.Test -> Logs.Warning
    | App_env.Development | App_env.Production -> Logs.Info
  in
  let log_level_res =
    match Source.optional_nonempty src ~key:"LOG_LEVEL" with
    | None -> Ok default_log_level
    | Some raw -> (
        match log_level_of_string raw with
        | Ok lvl -> Ok lvl
        | Error msg -> issue ~key:"LOG_LEVEL" ~code:"invalid_log_level" msg)
  in
  let log_format_res =
    match Source.optional_nonempty src ~key:"LOG_FORMAT" with
    | None -> Ok Json
    | Some raw -> (
        match log_format_of_string raw with
        | Ok fmt -> Ok fmt
        | Error msg -> issue ~key:"LOG_FORMAT" ~code:"invalid_log_format" msg)
  in
  let readyz_timeout_res =
    parse_float_positive ~key:"READYZ_TIMEOUT_SECONDS" ~default:1.0 src
  in
  let default_readiness_grace =
    let has_listen_fd =
      Option.is_some (Source.optional_nonempty src ~key:"CAMAVEL_LISTEN_FD")
    in
    if App_env.equal eff_app_env App_env.Production && not has_listen_fd then
      2.0
    else 0.0
  in
  let shutdown_readiness_grace_key =
    match Source.get src "SHUTDOWN_READINESS_GRACE_SECONDS" with
    | Some _ -> "SHUTDOWN_READINESS_GRACE_SECONDS"
    | None -> (
        match Source.get src "CAMAVEL_READINESS_DRAIN_SECONDS" with
        | Some _ -> "CAMAVEL_READINESS_DRAIN_SECONDS"
        | None -> "SHUTDOWN_READINESS_GRACE_SECONDS")
  in
  let shutdown_readiness_grace_res =
    parse_float_non_negative ~key:shutdown_readiness_grace_key
      ~default:default_readiness_grace src
  in
  let metrics_bearer_token_res =
    match Source.optional_nonempty src ~key:"METRICS_BEARER_TOKEN" with
    | None -> Ok None
    | Some raw -> (
        match Secret.of_nonempty_token raw with
        | Ok sec -> Ok (Some sec)
        | Error `Empty ->
            issue ~key:"METRICS_BEARER_TOKEN" ~code:"empty"
              "METRICS_BEARER_TOKEN cannot be empty")
  in
  let inertia_encrypt_history_res =
    parse_bool ~key:"CAMAVEL_INERTIA_ENCRYPT_HISTORY" ~default:false src
  in
  let inertia_ssr_url_res =
    match Source.optional_nonempty src ~key:"CAMAVEL_INERTIA_SSR_URL" with
    | None -> Ok None
    | Some raw -> (
        match Camavel_inertia.Ssr.parse_transport ~allow_remote:false raw with
        | Ok _ -> Ok (Some raw)
        | Error msg ->
            issue ~key:"CAMAVEL_INERTIA_SSR_URL" ~code:"invalid_inertia_ssr_url"
              msg)
  in
  let inertia_ssr_timeout_ms_res =
    parse_int_range ~key:"CAMAVEL_INERTIA_SSR_TIMEOUT_MS" ~min:10 ~max:30_000
      ~default:Camavel_inertia.Ssr.default_timeout_ms src
  in
  let+ app_env = app_env_res
  and+ app_name = app_name_res
  and+ app_url = app_url_res
  and+ app_key = app_key_res
  and+ host = host_res
  and+ port = port_res
  and+ _db_conn = db_conn_res
  and+ database_url = db_url_res
  and+ allow_sqlite_in_production = allow_sqlite_res
  and+ db_pool_max_size = db_pool_max_res
  and+ secure_cookies = secure_cookies_res
  and+ session_driver = session_driver_res
  and+ session_cookie_name = session_cookie_name_res
  and+ session_idle_ttl_s = session_idle_ttl_res
  and+ session_absolute_ttl_s = session_absolute_ttl_res
  and+ session_remember_ttl_s = session_remember_ttl_res
  and+ allowed_origins = allowed_origins_res
  and+ asset_version = asset_version_res
  and+ dev_vite_origin = dev_vite_origin_res
  and+ public_dir = public_dir_res
  and+ storage_local_root = storage_local_root_res
  and+ mail_capture_dir = mail_capture_dir_res
  and+ mail_from_address = mail_from_address_res
  and+ mail_from_name = mail_from_name_res
  and+ request_deadline_s = request_deadline_res
  and+ header_read_timeout_s = header_read_timeout_res
  and+ idle_keepalive_timeout_s = idle_keepalive_timeout_res
  and+ max_body_bytes = max_body_bytes_res
  and+ shutdown_drain_s = shutdown_drain_res
  and+ executor_pool_domains = executor_pool_domains_res
  and+ trusted_proxies = trusted_proxies_res
  and+ hsts_max_age_s = hsts_max_age_res
  and+ csp_override = csp_override_res
  and+ cache_driver = cache_driver_res
  and+ cache_key_prefix = cache_key_prefix_res
  and+ cache_l1_max_entries = cache_l1_max_entries_res
  and+ rate_limit_driver = rate_limit_driver_res
  and+ allow_memory_rate_limit_in_production = allow_memory_rl_res
  and+ schedule_timezone = schedule_timezone_res
  and+ log_level = log_level_res
  and+ log_format = log_format_res
  and+ readyz_timeout_s = readyz_timeout_res
  and+ shutdown_readiness_grace_s = shutdown_readiness_grace_res
  and+ metrics_bearer_token = metrics_bearer_token_res
  and+ inertia_encrypt_history = inertia_encrypt_history_res
  and+ inertia_ssr_url = inertia_ssr_url_res
  and+ inertia_ssr_timeout_ms = inertia_ssr_timeout_ms_res in
  {
    app_env;
    app_name;
    app_url;
    app_key;
    host;
    port;
    database_url;
    allow_sqlite_in_production;
    db_pool_max_size;
    secure_cookies;
    session_driver;
    session_cookie_name;
    session_ttl_s = session_idle_ttl_s;
    session_idle_ttl_s;
    session_absolute_ttl_s;
    session_remember_ttl_s;
    allowed_origins;
    asset_version;
    dev_vite_origin;
    public_dir;
    storage_local_root;
    mail_capture_dir;
    mail_from_address;
    mail_from_name;
    request_deadline_s;
    header_read_timeout_s;
    idle_keepalive_timeout_s;
    max_body_bytes;
    shutdown_drain_s;
    executor_pool_domains;
    trusted_proxies;
    hsts_max_age_s;
    csp_override;
    cache_driver;
    cache_key_prefix;
    cache_l1_max_entries;
    rate_limit_driver;
    allow_memory_rate_limit_in_production;
    schedule_timezone;
    log_level;
    log_format;
    readyz_timeout_s;
    shutdown_readiness_grace_s;
    metrics_bearer_token;
    inertia_encrypt_history;
    inertia_ssr_url;
    inertia_ssr_timeout_ms;
  }

let load_dotenv_posix path =
  if not (Sys.file_exists path) then Ok []
  else
    try
      let content = In_channel.with_open_bin path In_channel.input_all in
      Dotenv.parse_string content
    with Sys_error msg ->
      Error [ { Dotenv.line = 0; key_hint = None; reason = msg } ]

let dotenv_errors_to_issues errs =
  List.map
    (fun (e : Dotenv.parse_error) ->
      let key =
        match e.key_hint with
        | Some k -> k
        | None -> Printf.sprintf ".env:%d" e.line
      in
      let message = Format.asprintf "%a" Dotenv.pp_parse_error e in
      { Boot_error.key; code = "dotenv_parse_error"; message })
    errs

let load ?fs ?dotenv_path ?(env = Sys.getenv_opt) () =
  let dotenv_res =
    match fs with
    | Some dir ->
        let path = Option.value ~default:".env" dotenv_path in
        Dotenv.load_optional_file ~fs:dir ~path
    | None -> (
        match dotenv_path with
        | Some path -> load_dotenv_posix path
        | None -> load_dotenv_posix ".env")
  in
  let dotenv_pairs, dotenv_issues =
    match dotenv_res with
    | Ok pairs -> (pairs, [])
    | Error errs -> ([], dotenv_errors_to_issues errs)
  in
  let src = Source.make ~dotenv:dotenv_pairs ~env () in
  match (dotenv_issues, decode src) with
  | [], Ok cfg -> Ok cfg
  | [], Error issues -> Error issues
  | d_issues, Ok _ -> Error d_issues
  | d_issues, Error issues -> Error (d_issues @ issues)

let default_dotenv_path () =
  match Sys.getenv_opt "CAMAVEL_DOTENV_PATH" with
  | Some p when String.length (String.trim p) > 0 -> String.trim p
  | _ -> if Sys.file_exists ".env" then ".env" else "starter/.env"

let mail_capture_allowed_in_production ?(env = Sys.getenv_opt) () =
  let dotenv =
    Result.value ~default:[] (load_dotenv_posix (default_dotenv_path ()))
  in
  parse_bool ~key:"CAMAVEL_ALLOW_MAIL_CAPTURE_IN_PRODUCTION" ~default:false
    (Source.make ~dotenv ~env ())
  = Ok true

let seconds_to_ms s = Int.of_float (Float.round (s *. 1000.0))

let fingerprint cfg =
  let sorted_origins =
    List.sort_uniq String.compare cfg.allowed_origins
    |> List.map (fun s -> `String s)
  in
  let canonical =
    `Assoc
      [
        ("schemaVersion", `Int 1);
        ("appEnv", `String (App_env.to_string cfg.app_env));
        ("appName", `String cfg.app_name);
        ("appUrl", `String cfg.app_url);
        ("host", `String cfg.host);
        ("port", `Int cfg.port);
        ( "dbDialect",
          `String
            (Camavel_db.Dialect.to_string
               (Camavel_db.Database_url.dialect cfg.database_url)) );
        ( "dbTarget",
          `String
            (Camavel_db.Database_url.non_secret_fingerprint_input
               cfg.database_url) );
        ("allowSqliteInProduction", `Bool cfg.allow_sqlite_in_production);
        ("dbPoolMaxSize", `Int cfg.db_pool_max_size);
        ("secureCookies", `Bool cfg.secure_cookies);
        ( "sessionDriver",
          `String
            (Camavel_http.Session_store.driver_kind_to_string cfg.session_driver)
        );
        ("sessionCookieName", `String cfg.session_cookie_name);
        ("sessionTtlSeconds", `Int cfg.session_ttl_s);
        ("sessionIdleTtlSeconds", `Int cfg.session_idle_ttl_s);
        ("sessionAbsoluteTtlSeconds", `Int cfg.session_absolute_ttl_s);
        ("sessionRememberTtlSeconds", `Int cfg.session_remember_ttl_s);
        ("allowedOrigins", `List sorted_origins);
        ("assetVersion", `String cfg.asset_version);
        ( "devViteOrigin",
          match cfg.dev_vite_origin with Some v -> `String v | None -> `Null );
        ("publicDir", `String cfg.public_dir);
        ("storageLocalRoot", `String cfg.storage_local_root);
        ("mailCaptureDir", `String cfg.mail_capture_dir);
        ("mailFromAddress", `String cfg.mail_from_address);
        ("mailFromName", `String cfg.mail_from_name);
        ("requestDeadlineMs", `Int (seconds_to_ms cfg.request_deadline_s));
        ("headerReadTimeoutMs", `Int (seconds_to_ms cfg.header_read_timeout_s));
        ( "idleKeepaliveTimeoutMs",
          `Int (seconds_to_ms cfg.idle_keepalive_timeout_s) );
        ("maxBodyBytes", `Int cfg.max_body_bytes);
        ("shutdownDrainMs", `Int (seconds_to_ms cfg.shutdown_drain_s));
        ("executorPoolDomains", `Int cfg.executor_pool_domains);
        ( "trustedProxies",
          `List
            (List.map
               (fun s -> `String s)
               (Camavel_http.Trusted_proxy.to_canonical_strings
                  cfg.trusted_proxies)) );
        ("hstsMaxAgeSeconds", `Int cfg.hsts_max_age_s);
        ( "cspOverride",
          match cfg.csp_override with Some s -> `String s | None -> `Null );
        ("cacheDriver", `String (cache_driver_to_string cfg.cache_driver));
        ("cacheKeyPrefix", `String cfg.cache_key_prefix);
        ("cacheL1MaxEntries", `Int cfg.cache_l1_max_entries);
        ( "rateLimitDriver",
          `String (rate_limit_driver_to_string cfg.rate_limit_driver) );
        ( "allowMemoryRateLimitInProduction",
          `Bool cfg.allow_memory_rate_limit_in_production );
        ( "scheduleTimezone",
          `String (Schedule_cron.Timezone.name cfg.schedule_timezone) );
        ("logLevel", `String (log_level_to_string cfg.log_level));
        ("logFormat", `String (log_format_to_string cfg.log_format));
        ("readyzTimeoutMs", `Int (seconds_to_ms cfg.readyz_timeout_s));
        ( "shutdownReadinessGraceMs",
          `Int (seconds_to_ms cfg.shutdown_readiness_grace_s) );
        ("inertiaEncryptHistory", `Bool cfg.inertia_encrypt_history);
        ( "inertiaSsrUrl",
          match cfg.inertia_ssr_url with Some u -> `String u | None -> `Null );
        ("inertiaSsrTimeoutMs", `Int cfg.inertia_ssr_timeout_ms);
      ]
  in
  Digestif.SHA256.(digest_string (Yojson.Safe.to_string canonical) |> to_hex)

let session_ttl_policy (cfg : t) : Camavel_http.Session_store.ttl_policy =
  {
    Camavel_http.Session_store.idle_ttl_s = cfg.session_idle_ttl_s;
    absolute_ttl_s = cfg.session_absolute_ttl_s;
    remember_idle_ttl_s = cfg.session_remember_ttl_s;
    remember_absolute_ttl_s = cfg.session_remember_ttl_s;
  }

let make_test ?(app_env = App_env.Test) ?(app_url = "http://127.0.0.1:8000")
    ?(database_url = "sqlite3::memory:")
    ?(app_key_raw = "0123456789abcdef0123456789abcdef")
    ?(asset_version = "test") ?(storage_local_root = "storage/app")
    ?(mail_capture_dir = "storage/mail-capture")
    ?(mail_from_address = "noreply@camavel.local") ?(mail_from_name = "Camavel")
    ?(request_deadline_s = 30.0) ?(shutdown_drain_s = 5.0)
    ?(session_driver = Camavel_http.Session_store.Database)
    ?(trusted_proxies = Camavel_http.Trusted_proxy.none) ?hsts_max_age_s
    ?csp_override ?(cache_driver = In_memory) ?(cache_key_prefix = "camavel")
    ?(cache_l1_max_entries = 4096) ?(rate_limit_driver = Rate_limit_memory)
    ?(allow_memory_rate_limit_in_production = false)
    ?(schedule_timezone = Schedule_cron.Timezone.utc) ?log_level
    ?(log_format = Json) ?(readyz_timeout_s = 1.0)
    ?(shutdown_readiness_grace_s = 0.0) ?metrics_bearer_token
    ?(inertia_encrypt_history = false) ?inertia_ssr_url
    ?(inertia_ssr_timeout_ms = Camavel_inertia.Ssr.default_timeout_ms) () =
  let log_level =
    match log_level with
    | Some l -> l
    | None -> (
        match app_env with
        | App_env.Test -> Logs.Warning
        | App_env.Development | App_env.Production -> Logs.Info)
  in
  let hsts_max_age_s =
    match hsts_max_age_s with
    | Some n -> max 0 n
    | None -> if App_env.equal app_env App_env.Production then 31_536_000 else 0
  in
  let app_key =
    match Secret.decode_app_key app_key_raw with
    | Ok k -> k
    | Error err ->
        invalid_arg
          ("Camavel.Config.make_test: invalid app_key_raw: "
          ^ Secret.decode_error_to_string err)
  in
  let database_url =
    match Camavel_db.Database_url.parse database_url with
    | Ok u -> u
    | Error err ->
        invalid_arg
          ("Camavel.Config.make_test: invalid database_url: "
          ^ Camavel_db.Database_url.error_to_string err)
  in
  {
    app_env;
    app_name = "Camavel";
    app_url;
    app_key;
    host = "127.0.0.1";
    port = 8000;
    database_url;
    allow_sqlite_in_production = false;
    db_pool_max_size = 4;
    secure_cookies = App_env.equal app_env App_env.Production;
    session_driver;
    session_cookie_name = "camavel_session";
    session_ttl_s = 7200;
    session_idle_ttl_s = 7200;
    session_absolute_ttl_s = 86_400;
    session_remember_ttl_s = 2_592_000;
    allowed_origins = [ "http://127.0.0.1:8000"; "http://localhost:8000" ];
    asset_version;
    dev_vite_origin = None;
    public_dir = "public";
    storage_local_root;
    mail_capture_dir;
    mail_from_address;
    mail_from_name;
    request_deadline_s;
    header_read_timeout_s = 5.0;
    idle_keepalive_timeout_s = 30.0;
    max_body_bytes = 1048576;
    shutdown_drain_s;
    executor_pool_domains = 1;
    trusted_proxies;
    hsts_max_age_s;
    csp_override;
    cache_driver;
    cache_key_prefix;
    cache_l1_max_entries;
    rate_limit_driver;
    allow_memory_rate_limit_in_production;
    schedule_timezone;
    log_level;
    log_format;
    readyz_timeout_s;
    shutdown_readiness_grace_s;
    metrics_bearer_token;
    inertia_encrypt_history;
    inertia_ssr_url;
    inertia_ssr_timeout_ms;
  }

let pp fmt cfg =
  Format.fprintf fmt
    "@[<v>{ app_env = %a;@ app_name = %S;@ app_url = %S;@ app_key = %a;@ host \
     = %S;@ port = %d;@ database_url = %a;@ allow_sqlite_in_production = %b;@ \
     db_pool_max_size = %d;@ secure_cookies = %b;@ session_cookie_name = %S;@ \
     session_ttl_s = %d;@ asset_version = %S;@ storage_local_root = %S;@ \
     mail_capture_dir = %S;@ mail_from_address = %S;@ mail_from_name = %S;@ \
     request_deadline_s = %.3f;@ shutdown_drain_s = %.3f;@ \
     executor_pool_domains = %d }@]"
    App_env.pp cfg.app_env cfg.app_name cfg.app_url Secret.pp cfg.app_key
    cfg.host cfg.port Camavel_db.Database_url.pp cfg.database_url
    cfg.allow_sqlite_in_production cfg.db_pool_max_size cfg.secure_cookies
    cfg.session_cookie_name cfg.session_ttl_s cfg.asset_version
    cfg.storage_local_root cfg.mail_capture_dir cfg.mail_from_address
    cfg.mail_from_name cfg.request_deadline_s cfg.shutdown_drain_s
    cfg.executor_pool_domains
