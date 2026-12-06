(* MIT License. Container-native HTTP health probe subcommand. *)

type probe_kind = Liveness | Readiness

let command_name = "healthcheck"

let probe_kind_to_string = function
  | Liveness -> "liveness"
  | Readiness -> "readiness"

let probe_kind_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "liveness" | "healthz" -> Ok Liveness
  | "readiness" | "readyz" -> Ok Readiness
  | other ->
      Error
        (Printf.sprintf
           "Unknown --probe value %S (expected liveness or readiness)." other)

let strip_ipv6_brackets s =
  let len = String.length s in
  if len >= 2 && s.[0] = '[' && s.[len - 1] = ']' then String.sub s 1 (len - 2)
  else s

let parse_http_url raw =
  let trimmed = String.trim raw in
  if String.length trimmed = 0 then Error "Probe URL cannot be empty."
  else
    let u = Uri.of_string trimmed in
    match (Uri.scheme u, Uri.host u) with
    | Some sch, Some host when String.length (String.trim host) > 0 ->
        let sch_l = String.lowercase_ascii sch in
        if not (String.equal sch_l "http") then
          Error
            (Printf.sprintf
               "camavel healthcheck supports http:// probe URLs only (got %S)."
               trimmed)
        else
          let port = Option.value (Uri.port u) ~default:80 in
          if port < 1 || port > 65535 then
            Error (Printf.sprintf "Invalid probe port %d in %S." port trimmed)
          else
            let raw_target = Uri.path_and_query u in
            let target =
              if String.length raw_target = 0 then "/" else raw_target
            in
            let host_header =
              if port = 80 then host else Printf.sprintf "%s:%d" host port
            in
            Ok (host, port, target, host_header)
    | _ ->
        Error
          (Printf.sprintf
             "Malformed probe URL %S (expected http://host[:port]/path)."
             trimmed)

let resolve_tcp_addr ~net ~host ~port =
  let bare = strip_ipv6_brackets (String.trim host) in
  if String.equal (String.lowercase_ascii bare) "localhost" then
    Ok (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  else
    match Unix.inet_addr_of_string bare with
    | addr -> Ok (`Tcp (Eio_unix.Net.Ipaddr.of_unix addr, port))
    | exception Failure _ -> (
        let addrs =
          Eio.Net.getaddrinfo_stream net ~service:(string_of_int port) bare
        in
        match
          List.find_opt (function `Tcp _ -> true | `Unix _ -> false) addrs
        with
        | Some (`Tcp _ as tcp) -> Ok tcp
        | _ -> Error (Printf.sprintf "Could not resolve probe host %S." host))

let trim_cr s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

let parse_status_code status_line =
  let parts =
    String.split_on_char ' ' (String.trim status_line)
    |> List.filter (fun s -> String.length s > 0)
  in
  match parts with
  | proto :: code_str :: _
    when String.starts_with ~prefix:"HTTP/" (String.uppercase_ascii proto) ->
      int_of_string_opt code_str
  | _ -> None

let read_http_response flow =
  let br =
    Eio.Buf_read.of_flow ~initial_size:4096 ~max_size:(256 * 1024) flow
  in
  let status_line = trim_cr (Eio.Buf_read.line br) in
  match parse_status_code status_line with
  | None -> Error (Printf.sprintf "Malformed HTTP status line: %S" status_line)
  | Some status_code ->
      let content_length = ref None in
      let rec read_headers () =
        let line = trim_cr (Eio.Buf_read.line br) in
        if String.length line = 0 then ()
        else (
          (match String.index_opt line ':' with
          | Some idx ->
              let k =
                String.lowercase_ascii (String.trim (String.sub line 0 idx))
              in
              let v =
                String.trim
                  (String.sub line (idx + 1) (String.length line - idx - 1))
              in
              if String.equal k "content-length" then
                content_length := int_of_string_opt v
          | None -> ());
          read_headers ())
      in
      read_headers ();
      let body =
        match !content_length with
        | Some n when n >= 0 ->
            let bounded = min n 65536 in
            if bounded = 0 then "" else Eio.Buf_read.take bounded br
        | _ -> (
            try
              let s = Eio.Buf_read.take_all br in
              if String.length s > 65536 then String.sub s 0 65536 else s
            with End_of_file -> "")
      in
      Ok (status_code, body)

let parse_json_or_string raw =
  let trimmed = String.trim raw in
  if String.length trimmed = 0 then `Null
  else
    try Yojson.Safe.from_string trimmed
    with Yojson.Json_error _ -> `String trimmed

let run_probe ~net ~clock ~url ~timeout_s =
  if (not (Float.is_finite timeout_s)) || timeout_s <= 0.0 then
    let msg = "--timeout-ms must be a positive finite duration." in
    let err =
      { Cli_json.code = "usage_error"; message = msg; details = None }
    in
    ( Exit_code.Usage_error,
      Cli_json.error_envelope ~command:command_name ~errors:[ err ] (),
      [ msg ] )
  else
    match parse_http_url url with
    | Error msg ->
        let err =
          { Cli_json.code = "invalid_url"; message = msg; details = None }
        in
        ( Exit_code.Usage_error,
          Cli_json.error_envelope ~command:command_name ~errors:[ err ] (),
          [ msg ] )
    | Ok (host, port, target, host_header) -> (
        let t0 = Unix.gettimeofday () in
        let probe_res =
          try
            match
              Eio.Time.with_timeout clock timeout_s (fun () ->
                  match resolve_tcp_addr ~net ~host ~port with
                  | Error msg -> Ok (Error msg)
                  | Ok addr ->
                      Eio.Switch.run @@ fun sw ->
                      let flow = Eio.Net.connect ~sw net addr in
                      let req =
                        Printf.sprintf
                          "GET %s HTTP/1.1\r\n\
                           Host: %s\r\n\
                           User-Agent: camavel-healthcheck/1\r\n\
                           Connection: close\r\n\
                           \r\n"
                          target host_header
                      in
                      Eio.Flow.copy_string req flow;
                      Ok (read_http_response flow))
            with
            | Error `Timeout ->
                Error
                  (Printf.sprintf "Probe timed out after %.0f ms (%s)."
                     (timeout_s *. 1000.0) url)
            | Ok (Error msg) -> Error msg
            | Ok (Ok (status_code, body)) -> Ok (status_code, body)
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn ->
              Error
                (Printf.sprintf "Probe I/O failure for %s: %s" url
                   (Printexc.to_string exn))
        in
        let latency_ms =
          Float.max 0.0 ((Unix.gettimeofday () -. t0) *. 1000.0)
        in
        match probe_res with
        | Error msg ->
            let data =
              `Assoc
                [
                  ("url", `String url);
                  ("statusCode", `Null);
                  ("healthy", `Bool false);
                  ( "latencyMs",
                    `Float (Float.round (latency_ms *. 100.0) /. 100.0) );
                  ("body", `Null);
                ]
            in
            let err =
              {
                Cli_json.code = "probe_io_error";
                message = msg;
                details = None;
              }
            in
            ( Exit_code.Runtime_io_error,
              Cli_json.error_envelope ~command:command_name ~data
                ~errors:[ err ] (),
              [ msg ] )
        | Ok (status_code, body) ->
            let healthy = status_code = 200 in
            let data =
              `Assoc
                [
                  ("url", `String url);
                  ("statusCode", `Int status_code);
                  ("healthy", `Bool healthy);
                  ( "latencyMs",
                    `Float (Float.round (latency_ms *. 100.0) /. 100.0) );
                  ("body", parse_json_or_string body);
                ]
            in
            if healthy then
              let line =
                Printf.sprintf "healthcheck ok: HTTP %d from %s (%.1f ms)"
                  status_code url latency_ms
              in
              ( Exit_code.Ok,
                Cli_json.ok_envelope ~command:command_name ~data,
                [ line ] )
            else
              let msg =
                Printf.sprintf
                  "healthcheck unhealthy: HTTP %d from %s (%.1f ms)" status_code
                  url latency_ms
              in
              let err =
                {
                  Cli_json.code = "unhealthy_status";
                  message = msg;
                  details = Some (`Assoc [ ("statusCode", `Int status_code) ]);
                }
              in
              ( Exit_code.Validation_failed,
                Cli_json.error_envelope ~command:command_name ~data
                  ~errors:[ err ] (),
                [ msg ] ))

let default_probe_port () =
  let raw =
    match Sys.getenv_opt "PORT" with
    | Some v when String.length (String.trim v) > 0 -> Some (String.trim v)
    | _ -> (
        match Sys.getenv_opt "APP_PORT" with
        | Some v when String.length (String.trim v) > 0 -> Some (String.trim v)
        | _ -> None)
  in
  match Option.bind raw int_of_string_opt with
  | Some p when p >= 1 && p <= 65535 -> p
  | _ -> 8000

let subcommand : Subcommand_registry.entry =
  let synopsis =
    "Probe local /healthz or /readyz endpoints over HTTP/1.1 without external \
     tools."
  in
  let json_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "json" ]
          ~doc:"Emit deterministic schemaVersion 1 JSON output on stdout.")
  in
  let probe_arg =
    Cmdliner.Arg.(
      value & opt string "liveness"
      & info [ "probe" ] ~docv:"KIND"
          ~doc:"Probe kind: liveness (/healthz) or readiness (/readyz).")
  in
  let url_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "url" ] ~docv:"URL"
          ~doc:
            "Explicit http:// probe URL (defaults to \
             http://127.0.0.1:<PORT>/healthz or /readyz).")
  in
  let timeout_ms_arg =
    Cmdliner.Arg.(
      value & opt int 1500
      & info [ "timeout-ms" ] ~docv:"MS"
          ~doc:"Bounded HTTP probe timeout in milliseconds (default 1500).")
  in
  let action _json probe_raw url_opt timeout_ms =
    match probe_kind_of_string probe_raw with
    | Error msg ->
        let err =
          { Cli_json.code = "invalid_probe"; message = msg; details = None }
        in
        ( Exit_code.Usage_error,
          Cli_json.error_envelope ~command:command_name ~errors:[ err ] (),
          [ msg ] )
    | Ok kind ->
        if timeout_ms < 1 then
          let msg = "--timeout-ms must be an integer >= 1." in
          let err =
            { Cli_json.code = "usage_error"; message = msg; details = None }
          in
          ( Exit_code.Usage_error,
            Cli_json.error_envelope ~command:command_name ~errors:[ err ] (),
            [ msg ] )
        else
          let url =
            match url_opt with
            | Some u when String.length (String.trim u) > 0 -> String.trim u
            | _ ->
                let port = default_probe_port () in
                let path =
                  match kind with
                  | Liveness -> "/healthz"
                  | Readiness -> "/readyz"
                in
                Printf.sprintf "http://127.0.0.1:%d%s" port path
          in
          let timeout_s = float_of_int timeout_ms /. 1000.0 in
          let code, env, lines =
            Eio_main.run @@ fun stdenv ->
            let net =
              (stdenv#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t)
            in
            let clock =
              (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t)
            in
            run_probe ~net ~clock ~url ~timeout_s
          in
          let env_with_probe =
            match env.Cli_json.data with
            | `Assoc fields ->
                {
                  env with
                  data =
                    `Assoc
                      (("probe", `String (probe_kind_to_string kind)) :: fields);
                }
            | _ -> env
          in
          (code, env_with_probe, lines)
  in
  let info = Cmdliner.Cmd.info command_name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ probe_arg $ url_arg $ timeout_ms_arg)
  in
  { Subcommand_registry.name = command_name; synopsis; implemented = true; cmd }
