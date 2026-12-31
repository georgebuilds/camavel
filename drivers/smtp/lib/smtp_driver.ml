(* MIT License. Eio RFC 5321/5322 SMTP mail driver with STARTTLS, implicit TLS, and AUTH PLAIN. *)

type tls_mode = Starttls_required | Implicit_tls | Cleartext_local_only
type auth = Plain of { username : string; password : Camavel.Secret.t }

let issue ~key ~code message =
  Error [ { Camavel.Config.Boot_error.key; code; message } ]

let has_ctl_or_ws s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c <= 0x20 || c >= 0x7f then true else loop (i + 1)
  in
  loop 0

let has_nul_or_crlf s =
  String.exists (fun c -> c = '\x00' || c = '\r' || c = '\n') s

let default_port_for = function
  | Starttls_required -> 587
  | Implicit_tls -> 465
  | Cleartext_local_only -> 25

module Config = struct
  type t = {
    host : string;
    port : int;
    tls_mode : tls_mode;
    ehlo_domain : string;
    auth : auth option;
    allow_insecure_cleartext_auth : bool;
    command_timeout_s : float;
  }

  let make ~host ?port ?(tls_mode = Starttls_required)
      ?(ehlo_domain = "localhost") ?auth
      ?(allow_insecure_cleartext_auth = false) ?(command_timeout_s = 15.0) () =
    let open Camavel.Config.Source.Syntax in
    let host_res =
      let h = String.trim host in
      if h = "" || has_ctl_or_ws h then
        issue ~key:"SMTP_HOST" ~code:"invalid_smtp_host"
          "SMTP_HOST must be non-empty and free of whitespace or control \
           characters"
      else Ok h
    in
    let eff_port = Option.value port ~default:(default_port_for tls_mode) in
    let port_res =
      if eff_port < 1 || eff_port > 65535 then
        issue ~key:"SMTP_PORT" ~code:"invalid_port"
          (Printf.sprintf "SMTP_PORT must be between 1 and 65535 (got %d)"
             eff_port)
      else Ok eff_port
    in
    let ehlo_res =
      let d = String.trim ehlo_domain in
      if d = "" || has_ctl_or_ws d then
        issue ~key:"SMTP_EHLO_DOMAIN" ~code:"invalid_ehlo_domain"
          "SMTP_EHLO_DOMAIN must be non-empty and free of whitespace or \
           control characters"
      else Ok d
    in
    let auth_res =
      match auth with
      | None -> Ok None
      | Some (Plain { username; password }) ->
          if username = "" || has_ctl_or_ws username then
            issue ~key:"SMTP_USERNAME" ~code:"invalid_smtp_username"
              "SMTP_USERNAME must be non-empty and free of whitespace or \
               control characters"
          else if has_nul_or_crlf (Camavel.Secret.expose_for_crypto password)
          then
            issue ~key:"SMTP_PASSWORD" ~code:"invalid_smtp_password"
              "SMTP_PASSWORD must not contain NUL, CR, or LF bytes"
          else Ok (Some (Plain { username; password }))
    in
    let timeout_res =
      if (not (Float.is_finite command_timeout_s)) || command_timeout_s <= 0.0
      then
        issue ~key:"SMTP_COMMAND_TIMEOUT_S" ~code:"invalid_positive_float"
          "SMTP_COMMAND_TIMEOUT_S must be a finite positive number"
      else Ok command_timeout_s
    in
    let+ host = host_res
    and+ port = port_res
    and+ ehlo_domain = ehlo_res
    and+ auth = auth_res
    and+ command_timeout_s = timeout_res in
    {
      host;
      port;
      tls_mode;
      ehlo_domain;
      auth;
      allow_insecure_cleartext_auth;
      command_timeout_s;
    }

  let decode src =
    let open Camavel.Config.Source.Syntax in
    let require_nonempty = Camavel.Config.Source.require_nonempty in
    let optional_nonempty = Camavel.Config.Source.optional_nonempty in
    let host_res = require_nonempty src ~key:"SMTP_HOST" in
    let tls_mode_res =
      match optional_nonempty src ~key:"SMTP_TLS_MODE" with
      | None -> Ok Starttls_required
      | Some raw -> (
          match String.lowercase_ascii raw with
          | "starttls" -> Ok Starttls_required
          | "implicit_tls" | "smtps" -> Ok Implicit_tls
          | "cleartext_local" -> Ok Cleartext_local_only
          | other ->
              issue ~key:"SMTP_TLS_MODE" ~code:"invalid_tls_mode"
                (Printf.sprintf
                   "SMTP_TLS_MODE must be starttls, implicit_tls, or \
                    cleartext_local (got %S)"
                   other))
    in
    let port_res =
      match optional_nonempty src ~key:"SMTP_PORT" with
      | None -> Ok None
      | Some raw -> (
          match int_of_string_opt raw with
          | Some p when p >= 1 && p <= 65535 -> Ok (Some p)
          | _ ->
              issue ~key:"SMTP_PORT" ~code:"invalid_port"
                (Printf.sprintf
                   "SMTP_PORT must be an integer between 1 and 65535 (got %S)"
                   raw))
    in
    let ehlo_domain =
      Option.value
        (optional_nonempty src ~key:"SMTP_EHLO_DOMAIN")
        ~default:"localhost"
    in
    let auth_res =
      match
        ( optional_nonempty src ~key:"SMTP_USERNAME",
          optional_nonempty src ~key:"SMTP_PASSWORD" )
      with
      | None, None -> Ok None
      | Some _, None ->
          issue ~key:"SMTP_PASSWORD" ~code:"missing_required"
            "SMTP_PASSWORD is required when SMTP_USERNAME is set"
      | None, Some _ ->
          issue ~key:"SMTP_USERNAME" ~code:"missing_required"
            "SMTP_USERNAME is required when SMTP_PASSWORD is set"
      | Some username, Some raw_pw -> (
          match Camavel.Secret.of_nonempty_token raw_pw with
          | Ok password -> Ok (Some (Plain { username; password }))
          | Error `Empty ->
              issue ~key:"SMTP_PASSWORD" ~code:"empty"
                "SMTP_PASSWORD cannot be empty")
    in
    let allow_insecure_res =
      match optional_nonempty src ~key:"SMTP_ALLOW_INSECURE_CLEARTEXT_AUTH" with
      | None -> Ok false
      | Some raw -> (
          match String.lowercase_ascii raw with
          | "true" | "1" -> Ok true
          | "false" | "0" -> Ok false
          | _ ->
              issue ~key:"SMTP_ALLOW_INSECURE_CLEARTEXT_AUTH"
                ~code:"invalid_bool"
                (Printf.sprintf
                   "SMTP_ALLOW_INSECURE_CLEARTEXT_AUTH must be true, false, 1, \
                    or 0 (got %S)"
                   raw))
    in
    let timeout_res =
      match optional_nonempty src ~key:"SMTP_COMMAND_TIMEOUT_S" with
      | None -> Ok 15.0
      | Some raw -> (
          match float_of_string_opt raw with
          | Some f when Float.is_finite f && f > 0.0 -> Ok f
          | _ ->
              issue ~key:"SMTP_COMMAND_TIMEOUT_S" ~code:"invalid_positive_float"
                (Printf.sprintf
                   "SMTP_COMMAND_TIMEOUT_S must be a finite positive number \
                    (got %S)"
                   raw))
    in
    let decoded =
      let+ host = host_res
      and+ tls_mode = tls_mode_res
      and+ port = port_res
      and+ auth = auth_res
      and+ allow_insecure_cleartext_auth = allow_insecure_res
      and+ command_timeout_s = timeout_res in
      ( host,
        tls_mode,
        port,
        auth,
        allow_insecure_cleartext_auth,
        command_timeout_s )
    in
    match decoded with
    | Error _ as e -> e
    | Ok
        ( host,
          tls_mode,
          port,
          auth,
          allow_insecure_cleartext_auth,
          command_timeout_s ) ->
        make ~host ?port ~tls_mode ~ehlo_domain ?auth
          ~allow_insecure_cleartext_auth ~command_timeout_s ()

  let pp_tls_mode fmt = function
    | Starttls_required -> Format.pp_print_string fmt "starttls"
    | Implicit_tls -> Format.pp_print_string fmt "implicit_tls"
    | Cleartext_local_only -> Format.pp_print_string fmt "cleartext_local"

  let pp_auth fmt = function
    | None -> Format.pp_print_string fmt "None"
    | Some (Plain { username; password }) ->
        Format.fprintf fmt "Some (Plain { username = %S; password = %a })"
          username Camavel.Secret.pp password

  let pp fmt cfg =
    Format.fprintf fmt
      "{ host = %S; port = %d; tls_mode = %a; ehlo_domain = %S; auth = %a; \
       allow_insecure_cleartext_auth = %b; command_timeout_s = %.2f }"
      cfg.host cfg.port pp_tls_mode cfg.tls_mode cfg.ehlo_domain pp_auth
      cfg.auth cfg.allow_insecure_cleartext_auth cfg.command_timeout_s
end

type t = {
  config : Config.t;
  net : [ `Generic ] Eio.Net.ty Eio.Resource.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  tls_upgrader : Tls_transport.upgrader option;
}

let make ~config ~net ~clock ?tls_upgrader () =
  { config; net :> [ `Generic ] Eio.Net.ty Eio.Resource.t; clock; tls_upgrader }

let encode_auth_plain ~username ~password =
  let pw = Camavel.Secret.expose_for_crypto password in
  if username = "" || has_nul_or_crlf username then
    Error "SMTP AUTH PLAIN username contains invalid NUL or CRLF bytes"
  else if pw = "" || has_nul_or_crlf pw then
    Error "SMTP AUTH PLAIN password contains invalid NUL or CRLF bytes"
  else Ok (Base64.encode_string ("\x00" ^ username ^ "\x00" ^ pw))

let strip_trailing_cr s =
  let n = String.length s in
  if n > 0 && s.[n - 1] = '\r' then String.sub s 0 (n - 1) else s

let read_reply buf_read =
  let rec loop expected_code acc =
    match Eio.Buf_read.line buf_read with
    | raw_line -> (
        let line = strip_trailing_cr raw_line in
        if String.length line < 3 then
          Error (`Transport_failed "Malformed short SMTP reply line")
        else
          match int_of_string_opt (String.sub line 0 3) with
          | None ->
              Error (`Transport_failed "Malformed non-numeric SMTP status code")
          | Some code ->
              let sep = if String.length line >= 4 then line.[3] else ' ' in
              let text =
                if String.length line > 4 then
                  String.sub line 4 (String.length line - 4)
                else ""
              in
              let next_expected =
                match expected_code with None -> Some code | Some c -> Some c
              in
              if sep = '-' then loop next_expected (text :: acc)
              else if sep = ' ' then
                let final_code = Option.value next_expected ~default:code in
                Ok (final_code, List.rev (text :: acc))
              else Error (`Transport_failed "Malformed SMTP reply separator"))
    | exception End_of_file ->
        Error (`Transport_failed "SMTP server closed connection unexpectedly")
  in
  loop None []

let send_line (flow : Tls_transport.flow) line =
  Eio.Flow.copy_string (line ^ "\r\n") flow

let ehlo_has_starttls lines =
  List.exists
    (fun line ->
      let upper = String.uppercase_ascii (String.trim line) in
      String.equal upper "STARTTLS"
      || String.starts_with ~prefix:"STARTTLS " upper)
    lines

let sanitize_detail ~auth detail =
  match auth with
  | None -> detail
  | Some (Plain { password; _ }) ->
      let pw = Camavel.Secret.expose_for_crypto password in
      if pw = "" then detail
      else
        let plen = String.length pw in
        let dlen = String.length detail in
        let buf = Buffer.create dlen in
        let rec loop i =
          if i >= dlen then ()
          else if i + plen <= dlen && String.sub detail i plen = pw then (
            Buffer.add_string buf "<REDACTED>";
            loop (i + plen))
          else (
            Buffer.add_char buf detail.[i];
            loop (i + 1))
        in
        loop 0;
        Buffer.contents buf

let driver_name = "smtp"

(* A relay can publish an address family that this host cannot reach, so later
   addresses are tried when a connection fails. An address that does not answer
   may only use its share of [timeout_s], and at most 5 seconds. *)
let rec connect_first ~sw ~clock ~timeout_s net = function
  | [] -> invalid_arg "connect_first: no address"
  | [ addr ] -> (Eio.Net.connect ~sw net addr :> Tls_transport.flow)
  | addr :: rest as addrs -> (
      let limit =
        Float.min 5.0 (timeout_s /. float_of_int (List.length addrs + 1))
      in
      match
        Eio.Time.with_timeout_exn clock limit (fun () ->
            Eio.Net.connect ~sw net addr)
      with
      | flow -> (flow :> Tls_transport.flow)
      | exception (Eio.Io _ | Eio.Time.Timeout) ->
          connect_first ~sw ~clock ~timeout_s:(timeout_s -. limit) net rest)

let send t (msg : Camavel.Mail.message) =
  let now_s = Eio.Time.now t.clock in
  let now_pt = Option.value (Ptime.of_float_s now_s) ~default:Ptime.epoch in
  match Mime_builder.build ~now:now_pt msg with
  | Error _ as err -> err
  | Ok rendered -> (
      let cfg = t.config in
      (* Cleartext credential guard BEFORE opening TCP socket *)
      if
        cfg.tls_mode = Cleartext_local_only
        && Option.is_some cfg.auth
        && (not cfg.allow_insecure_cleartext_auth)
        && not (Tls_transport.is_loopback_host cfg.host)
      then
        Error
          (`Transport_failed
             "Refusing cleartext AUTH PLAIN to non-loopback host")
      else
        let need_tls =
          match cfg.tls_mode with
          | Starttls_required | Implicit_tls -> true
          | Cleartext_local_only -> false
        in
        if need_tls && Option.is_none t.tls_upgrader then
          Error
            (`Transport_failed
               "SMTP TLS mode requires an explicit ~tls_upgrader")
        else
          Eio.Switch.run @@ fun sw ->
          let run_session () =
            let service = string_of_int cfg.port in
            match Eio.Net.getaddrinfo_stream ~service t.net cfg.host with
            | [] ->
                Error
                  (`Transport_failed
                     (Printf.sprintf "SMTP DNS resolution failed for %S"
                        cfg.host))
            | addrs -> (
                let raw_flow =
                  connect_first ~sw ~clock:t.clock
                    ~timeout_s:cfg.command_timeout_s t.net addrs
                in
                let establish_channel () =
                  match cfg.tls_mode with
                  | Implicit_tls -> (
                      let upgrader = Option.get t.tls_upgrader in
                      match upgrader ~sw ~host:cfg.host raw_flow with
                      | Error e ->
                          Error
                            (`Transport_failed
                               ("SMTP implicit TLS upgrade failed: " ^ e))
                      | Ok tls_flow -> (
                          let br =
                            Eio.Buf_read.of_flow ~max_size:65_536 tls_flow
                          in
                          match read_reply br with
                          | Error _ as e -> e
                          | Ok (220, _) -> (
                              send_line tls_flow ("EHLO " ^ cfg.ehlo_domain);
                              match read_reply br with
                              | Error _ as e -> e
                              | Ok (250, _) -> Ok (tls_flow, br)
                              | Ok (code, _) ->
                                  Error
                                    (`Transport_failed
                                       (Printf.sprintf "SMTP EHLO rejected (%d)"
                                          code)))
                          | Ok (code, _) ->
                              Error
                                (`Transport_failed
                                   (Printf.sprintf "SMTP greeting rejected (%d)"
                                      code))))
                  | Starttls_required -> (
                      let pre_br =
                        Eio.Buf_read.of_flow ~max_size:65_536 raw_flow
                      in
                      match read_reply pre_br with
                      | Error _ as e -> e
                      | Ok (220, _) -> (
                          send_line raw_flow ("EHLO " ^ cfg.ehlo_domain);
                          match read_reply pre_br with
                          | Error _ as e -> e
                          | Ok (250, ehlo_lines) ->
                              if not (ehlo_has_starttls ehlo_lines) then
                                Error
                                  (`Transport_failed
                                     "STARTTLS missing from server EHLO \
                                      capabilities")
                              else (
                                send_line raw_flow "STARTTLS";
                                match read_reply pre_br with
                                | Error _ as e -> e
                                | Ok (220, _) -> (
                                    if
                                      (* CVE-2011-0411 guard: pre-TLS buffer must be empty *)
                                      Eio.Buf_read.buffered_bytes pre_br > 0
                                    then
                                      Error
                                        (`Transport_failed
                                           "STARTTLS pipelined buffer \
                                            injection detected (CVE-2011-0411)")
                                    else
                                      let upgrader =
                                        Option.get t.tls_upgrader
                                      in
                                      match
                                        upgrader ~sw ~host:cfg.host raw_flow
                                      with
                                      | Error e ->
                                          Error
                                            (`Transport_failed
                                               ("STARTTLS handshake failed: "
                                              ^ e))
                                      | Ok tls_flow -> (
                                          (* Fresh post-TLS Buf_read and mandatory fresh EHLO *)
                                          let post_br =
                                            Eio.Buf_read.of_flow
                                              ~max_size:65_536 tls_flow
                                          in
                                          send_line tls_flow
                                            ("EHLO " ^ cfg.ehlo_domain);
                                          match read_reply post_br with
                                          | Error _ as e -> e
                                          | Ok (250, _) -> Ok (tls_flow, post_br)
                                          | Ok (code, _) ->
                                              Error
                                                (`Transport_failed
                                                   (Printf.sprintf
                                                      "Post-STARTTLS EHLO \
                                                       rejected (%d)"
                                                      code))))
                                | Ok (code, _) ->
                                    Error
                                      (`Transport_failed
                                         (Printf.sprintf
                                            "STARTTLS rejected (%d)" code)))
                          | Ok (code, _) ->
                              Error
                                (`Transport_failed
                                   (Printf.sprintf "SMTP EHLO rejected (%d)"
                                      code)))
                      | Ok (code, _) ->
                          Error
                            (`Transport_failed
                               (Printf.sprintf "SMTP greeting rejected (%d)"
                                  code)))
                  | Cleartext_local_only -> (
                      let br = Eio.Buf_read.of_flow ~max_size:65_536 raw_flow in
                      match read_reply br with
                      | Error _ as e -> e
                      | Ok (220, _) -> (
                          send_line raw_flow ("EHLO " ^ cfg.ehlo_domain);
                          match read_reply br with
                          | Error _ as e -> e
                          | Ok (250, _) -> Ok (raw_flow, br)
                          | Ok (code, _) ->
                              Error
                                (`Transport_failed
                                   (Printf.sprintf "SMTP EHLO rejected (%d)"
                                      code)))
                      | Ok (code, _) ->
                          Error
                            (`Transport_failed
                               (Printf.sprintf "SMTP greeting rejected (%d)"
                                  code)))
                in
                match establish_channel () with
                | Error _ as e -> e
                | Ok (flow, br) -> (
                    let do_auth () =
                      match cfg.auth with
                      | None -> Ok ()
                      | Some (Plain { username; password }) -> (
                          match encode_auth_plain ~username ~password with
                          | Error msg -> Error (`Transport_failed msg)
                          | Ok b64 -> (
                              send_line flow ("AUTH PLAIN " ^ b64);
                              match read_reply br with
                              | Error _ as e -> e
                              | Ok (235, _) -> Ok ()
                              | Ok (code, lines) ->
                                  let clean =
                                    sanitize_detail ~auth:cfg.auth
                                      (String.concat " " lines)
                                  in
                                  Error
                                    (`Transport_failed
                                       (Printf.sprintf
                                          "SMTP AUTH PLAIN failed (%d %s)" code
                                          clean))))
                    in
                    match do_auth () with
                    | Error _ as e -> e
                    | Ok () -> (
                        send_line flow
                          (Printf.sprintf "MAIL FROM:<%s>"
                             rendered.envelope_from);
                        match read_reply br with
                        | Error _ as e -> e
                        | Ok (250, _) -> (
                            let rec send_rcpts = function
                              | [] -> Ok ()
                              | rcpt :: rest -> (
                                  send_line flow
                                    (Printf.sprintf "RCPT TO:<%s>" rcpt);
                                  match read_reply br with
                                  | Error _ as e -> e
                                  | Ok ((250 | 251), _) -> send_rcpts rest
                                  | Ok (code, lines)
                                    when code >= 550 && code <= 559 ->
                                      let clean =
                                        sanitize_detail ~auth:cfg.auth
                                          (String.concat " " lines)
                                      in
                                      Error
                                        (`Invalid_recipient
                                           (Printf.sprintf "%s rejected (%d %s)"
                                              rcpt code clean))
                                  | Ok (code, lines) ->
                                      let clean =
                                        sanitize_detail ~auth:cfg.auth
                                          (String.concat " " lines)
                                      in
                                      Error
                                        (`Transport_failed
                                           (Printf.sprintf
                                              "SMTP RCPT TO failed (%d %s)" code
                                              clean)))
                            in
                            match send_rcpts rendered.envelope_recipients with
                            | Error _ as e -> e
                            | Ok () -> (
                                send_line flow "DATA";
                                match read_reply br with
                                | Error _ as e -> e
                                | Ok (354, _) -> (
                                    Eio.Flow.copy_string
                                      rendered.dot_stuffed_data_payload flow;
                                    match read_reply br with
                                    | Error _ as e -> e
                                    | Ok (250, _) ->
                                        Ok
                                          ( flow,
                                            br,
                                            {
                                              Camavel.Mail.message_id =
                                                rendered.message_id;
                                              driver = driver_name;
                                              sent_at_s = now_s;
                                            } )
                                    | Ok (code, lines) ->
                                        let clean =
                                          sanitize_detail ~auth:cfg.auth
                                            (String.concat " " lines)
                                        in
                                        Error
                                          (`Transport_failed
                                             (Printf.sprintf
                                                "SMTP DATA failed (%d %s)" code
                                                clean)))
                                | Ok (code, lines) ->
                                    let clean =
                                      sanitize_detail ~auth:cfg.auth
                                        (String.concat " " lines)
                                    in
                                    Error
                                      (`Transport_failed
                                         (Printf.sprintf
                                            "SMTP DATA rejected (%d %s)" code
                                            clean))))
                        | Ok (code, lines) ->
                            let clean =
                              sanitize_detail ~auth:cfg.auth
                                (String.concat " " lines)
                            in
                            Error
                              (`Transport_failed
                                 (Printf.sprintf
                                    "SMTP MAIL FROM rejected (%d %s)" code clean))
                        )))
          in
          try
            match
              Eio.Time.with_timeout t.clock cfg.command_timeout_s (fun () ->
                  Ok (run_session ()))
            with
            | Ok (Error _ as err) -> err
            | Ok (Ok (flow, br, receipt)) ->
                (* DATA acceptance is final even if the server never closes. *)
                (try
                   ignore
                     (Eio.Time.with_timeout t.clock
                        (min 1.0 cfg.command_timeout_s) (fun () ->
                          send_line flow "QUIT";
                          ignore (read_reply br);
                          Ok ()))
                 with
                | Eio.Cancel.Cancelled _ as exn -> raise exn
                | _ -> ());
                Ok receipt
            | Error `Timeout ->
                Error
                  (`Transport_failed
                     (Printf.sprintf "SMTP session timed out after %.1fs"
                        cfg.command_timeout_s))
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | exn ->
              let clean =
                sanitize_detail ~auth:cfg.auth (Printexc.to_string exn)
              in
              Error (`Transport_failed ("SMTP transport error: " ^ clean)))

let to_mail drv =
  Camavel.Mail.Driver.make ~driver_name ~send:(fun msg -> send drv msg)
