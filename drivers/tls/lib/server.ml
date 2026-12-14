(* MIT License. Pure-OCaml OCaml-TLS HTTPS server wrapping Camavel_http.Server. *)

let serve_socket ~sw ~clock ~http_config ~reloader ~handshake_timeout_s ~socket
    ~stop ?is_draining ?readiness_grace_s ?on_ready ?on_tls_error handler =
  let timeout_s =
    if Float.is_finite handshake_timeout_s && handshake_timeout_s > 0.0 then
      handshake_timeout_s
    else 10.0
  in
  let upgrade_connection : Camavel_http.Server.connection_upgrader =
   fun ~sw:_ ~peer_addr:_ client_sock ->
    let tls_cfg = Cert_reloader.current reloader in
    match
      Eio.Time.with_timeout clock timeout_s (fun () ->
          try
            let tls_flow = Tls_eio.server_of_flow tls_cfg client_sock in
            Ok
              (Ok
                 {
                   Camavel_http.Server.flow =
                     (tls_flow :> Eio.Flow.two_way_ty Eio.Resource.t);
                   is_secure = true;
                   close =
                     (fun () -> try Eio.Flow.close tls_flow with _ -> ());
                 })
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | Tls_eio.Tls_alert alert ->
              Ok
                (Error
                   (Printf.sprintf "TLS alert: %s"
                      (Tls.Packet.alert_type_to_string alert)))
          | Tls_eio.Tls_failure failure ->
              Ok
                (Error
                   (Printf.sprintf "TLS failure: %s"
                      (Tls.Engine.string_of_failure failure)))
          | End_of_file -> Ok (Error "TLS peer closed during handshake")
          | exn -> Ok (Error (Printexc.to_string exn)))
    with
    | Ok res -> res
    | Error `Timeout -> Error "TLS handshake timed out"
  in
  Camavel_http.Server.serve_socket ~sw ~clock ~config:http_config ~socket ~stop
    ?is_draining ?readiness_grace_s ?on_ready ~upgrade_connection
    ?on_upgrade_error:on_tls_error handler

let bind_host_and_port = function
  | `Tcp (host, port) -> (host, port)
  | `Unix_domain _ | `Inherited_fd _ -> ("0.0.0.0", 443)

let serve ~sw ~env ~http_config ~tls_config ~bind ?redirect_http_port
    ?redirect_canonical_host ?(reload_on_sighup = true) ~stop ?is_draining
    ?readiness_grace_s ?on_ready ?on_tls_error handler =
  match Cert_reloader.create tls_config with
  | Error _ as err -> err
  | Ok reloader ->
      Eio.Switch.run @@ fun srv_sw ->
      if reload_on_sighup then
        Cert_reloader.install_sighup ~sw:srv_sw ~clock:env#clock reloader;
      let net = (env#net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t) in
      let clock = (env#clock : float Eio.Time.clock_ty Eio.Resource.t) in
      let host, https_port = bind_host_and_port bind in
      let allowed_hosts =
        match tls_config.sni_certs with
        | [] -> None
        | xs -> Some (List.map fst xs)
      in
      (match redirect_http_port with
      | None -> ()
      | Some http_port ->
          let redirect_handler =
            Http_redirect.make_handler ?canonical_host:redirect_canonical_host
              ?allowed_hosts ~https_port ()
          in
          Eio.Fiber.fork ~sw:srv_sw (fun () ->
              Camavel_http.Server.serve ~sw:srv_sw ~env ~config:http_config
                ~bind:(`Tcp (host, http_port))
                ~stop ?is_draining ?readiness_grace_s redirect_handler));
      let listen_sock :
          [ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t =
        match bind with
        | `Inherited_fd fd ->
            (Eio_unix.Net.import_socket_listening ~sw:srv_sw ~close_unix:false
               fd
              :> [ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t)
        | `Unix_domain path ->
            (try Unix.unlink path with Unix.Unix_error _ -> ());
            Eio.Net.listen net ~sw:srv_sw ~backlog:128 ~reuse_addr:true
              (`Unix path)
        | `Tcp (h, port) ->
            let ip =
              let raw_host = String.trim h in
              let host =
                let len = String.length raw_host in
                if len >= 2 && raw_host.[0] = '[' && raw_host.[len - 1] = ']'
                then String.sub raw_host 1 (len - 2)
                else raw_host
              in
              let low = String.lowercase_ascii host in
              if low = "localhost" || low = "127.0.0.1" then
                Eio.Net.Ipaddr.V4.loopback
              else if low = "0.0.0.0" then Eio.Net.Ipaddr.V4.any
              else if low = "::1" then Eio.Net.Ipaddr.V6.loopback
              else if low = "::" then Eio.Net.Ipaddr.V6.any
              else Eio_unix.Net.Ipaddr.of_unix (Unix.inet_addr_of_string host)
            in
            Eio.Net.listen net ~sw:srv_sw ~backlog:128 ~reuse_addr:true
              (`Tcp (ip, port))
      in
      serve_socket ~sw ~clock ~http_config ~reloader
        ~handshake_timeout_s:tls_config.handshake_timeout_s ~socket:listen_sock
        ~stop ?is_draining ?readiness_grace_s
        ?on_ready:(Option.map (fun cb () -> cb reloader) on_ready)
        ?on_tls_error handler;
      Ok ()
