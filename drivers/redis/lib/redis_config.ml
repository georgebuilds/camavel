(* MIT License. Redis/Valkey configuration parsing with Secret.t redaction. *)

type flow = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

type tls_upgrader =
  sw:Eio.Switch.t -> host:string -> flow -> (flow, string) result

type t = {
  host : string;
  port : int;
  use_tls : bool;
  username : string option;
  password : Camavel.Secret.t option;
  database : int;
  key_prefix : string;
  pool_size : int;
  connect_timeout_s : float;
  command_timeout_s : float;
}

let parse_database path =
  let trimmed = String.trim path in
  if trimmed = "" || trimmed = "/" then Ok 0
  else
    let stripped =
      if String.starts_with ~prefix:"/" trimmed then
        String.sub trimmed 1 (String.length trimmed - 1)
      else trimmed
    in
    match int_of_string_opt stripped with
    | Some db when db >= 0 && db <= 15 -> Ok db
    | _ ->
        Error
          (Printf.sprintf
             "Redis database index must be an integer between 0 and 15 (got %S)"
             stripped)

let parse_auth uri =
  match (Uri.user uri, Uri.password uri) with
  | None, None -> Ok (None, None)
  | Some u, None ->
      if String.length u = 0 then Ok (None, None)
      else
        (* redis://:pass@host parses as user="" password=Some pass, whereas
           redis://user@host has only username *)
        Ok (Some u, None)
  | user_opt, Some pass -> (
      let username =
        match user_opt with
        | Some u when String.length u > 0 -> Some u
        | _ -> None
      in
      if String.length pass = 0 then Ok (username, None)
      else
        match Camavel.Secret.of_nonempty_token pass with
        | Ok secret -> Ok (username, Some secret)
        | Error `Empty -> Ok (username, None))

let of_uri ?(key_prefix = "camavel") ?(pool_size = 8) ?(connect_timeout_s = 5.0)
    ?(command_timeout_s = 5.0) uri =
  let scheme_res =
    match Uri.scheme uri with
    | Some s -> (
        match String.lowercase_ascii s with
        | "redis" -> Ok false
        | "rediss" -> Ok true
        | other ->
            Error
              (Printf.sprintf
                 "Unsupported Redis URI scheme %S (expected redis:// or \
                  rediss://)"
                 other))
    | None -> Error "Redis URI must specify redis:// or rediss:// scheme"
  in
  let host_res =
    match Uri.host uri with
    | Some h when String.length (String.trim h) > 0 -> Ok (String.trim h)
    | _ -> Error "Redis URI must specify a non-empty host"
  in
  let port_res =
    match Uri.port uri with
    | None -> Ok 6379
    | Some p when p >= 1 && p <= 65535 -> Ok p
    | Some p -> Error (Printf.sprintf "Invalid Redis port %d" p)
  in
  if pool_size < 1 || pool_size > 256 then
    Error
      (Printf.sprintf "Redis pool_size must be between 1 and 256 (got %d)"
         pool_size)
  else if (not (Float.is_finite connect_timeout_s)) || connect_timeout_s <= 0.0
  then Error "Redis connect_timeout_s must be finite and > 0.0"
  else if (not (Float.is_finite command_timeout_s)) || command_timeout_s <= 0.0
  then Error "Redis command_timeout_s must be finite and > 0.0"
  else
    match (scheme_res, host_res, port_res, parse_database (Uri.path uri)) with
    | Error e, _, _, _ | _, Error e, _, _ | _, _, Error e, _ | _, _, _, Error e
      ->
        Error e
    | Ok use_tls, Ok host, Ok port, Ok database -> (
        match parse_auth uri with
        | Error e -> Error e
        | Ok (username, password) ->
            Ok
              {
                host;
                port;
                use_tls;
                username;
                password;
                database;
                key_prefix;
                pool_size;
                connect_timeout_s;
                command_timeout_s;
              })

let issue ~key ~code ~message : Camavel.Config.Boot_error.t =
  [ { Camavel.Config.Boot_error.key; code; message } ]

let parse_int_opt_env src ~key ~default ~min_v ~max_v =
  match Camavel.Config.Source.optional_nonempty src ~key with
  | None -> Ok default
  | Some raw -> (
      match int_of_string_opt (String.trim raw) with
      | Some n when n >= min_v && n <= max_v -> Ok n
      | _ ->
          Error
            (issue ~key ~code:"invalid_integer"
               ~message:
                 (Printf.sprintf "%s must be an integer between %d and %d" key
                    min_v max_v)))

let decode src =
  let open Camavel.Config.Source.Syntax in
  let uri_res =
    match Camavel.Config.Source.require_nonempty src ~key:"REDIS_URL" with
    | Error _ as err -> err
    | Ok raw -> Ok (Uri.of_string (String.trim raw))
  in
  let key_prefix =
    Option.value ~default:"camavel"
      (Camavel.Config.Source.optional_nonempty src ~key:"REDIS_KEY_PREFIX")
  in
  let pool_size_res =
    parse_int_opt_env src ~key:"REDIS_POOL_SIZE" ~default:8 ~min_v:1 ~max_v:256
  in
  let conn_ms_res =
    parse_int_opt_env src ~key:"REDIS_CONNECT_TIMEOUT_MS" ~default:5000
      ~min_v:10 ~max_v:300_000
  in
  let cmd_ms_res =
    parse_int_opt_env src ~key:"REDIS_COMMAND_TIMEOUT_MS" ~default:5000
      ~min_v:10 ~max_v:300_000
  in
  let combined =
    let+ uri = uri_res
    and+ pool_size = pool_size_res
    and+ conn_ms = conn_ms_res
    and+ cmd_ms = cmd_ms_res in
    (uri, pool_size, conn_ms, cmd_ms)
  in
  match combined with
  | Error _ as err -> err
  | Ok (uri, pool_size, conn_ms, cmd_ms) -> (
      match
        of_uri ~key_prefix ~pool_size
          ~connect_timeout_s:(float_of_int conn_ms /. 1000.0)
          ~command_timeout_s:(float_of_int cmd_ms /. 1000.0)
          uri
      with
      | Ok cfg -> Ok cfg
      | Error msg ->
          Error (issue ~key:"REDIS_URL" ~code:"invalid_uri" ~message:msg))

let pp fmt t =
  let scheme = if t.use_tls then "rediss" else "redis" in
  let auth_part =
    match (t.username, t.password) with
    | None, None -> ""
    | Some u, None -> u ^ "@"
    | None, Some _ -> ":" ^ Camavel.Secret.redacted ^ "@"
    | Some u, Some _ -> u ^ ":" ^ Camavel.Secret.redacted ^ "@"
  in
  Format.fprintf fmt
    "{ uri = %s://%s%s:%d/%d; key_prefix = %S; pool_size = %d; \
     connect_timeout_s = %.3f; command_timeout_s = %.3f }"
    scheme auth_part t.host t.port t.database t.key_prefix t.pool_size
    t.connect_timeout_s t.command_timeout_s
