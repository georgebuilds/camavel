(* MIT License. Offline ephemeral PKI test suite for camavel_driver_tls:
   - TLS 1.3 and TLS 1.2 handshakes + ALPN http/1.1
   - SNI multi-cert routing
   - TLS 1.0/1.1 & weak non-AEAD cipher downgrade rejection
   - Atomic SIGHUP certificate hot-reload with 0 dropped concurrent connections
     and invalid-cert rollback preservation
   - Optional HTTP 308 Permanent Redirect + Host header validation
   - Automatic Request.is_secure = true -> HSTS + Secure cookies with
     TRUSTED_PROXIES=""
   - Camavel_driver_tls.Preflight.verify integration with Camavel.Config_check *)

module Tls_cfg = Camavel_driver_tls.Tls_config
module Reloader = Camavel_driver_tls.Cert_reloader
module Redirect = Camavel_driver_tls.Http_redirect
module Preflight = Camavel_driver_tls.Preflight
module Tls_srv = Camavel_driver_tls.Server
module Client_tls = Camavel_driver_tls.Client_tls
module Http = Camavel_http

let mk_temp_dir prefix =
  let base =
    Printf.sprintf "%s_%d_%06x" prefix (Unix.getpid ())
      (Random.bits () land 0xFFFFFF)
  in
  let dir = Filename.concat (Filename.get_temp_dir_name ()) base in
  Unix.mkdir dir 0o755;
  dir

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter
        (fun entry -> rm_rf (Filename.concat path entry))
        (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path

let hex_of_raw s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c)))
    s;
  Buffer.contents buf

let contains_sub ~sub s =
  let sl = String.length sub in
  let hl = String.length s in
  if sl = 0 then true
  else if sl > hl then false
  else
    let rec loop i =
      if i + sl > hl then false
      else if String.sub s i sl = sub then true
      else loop (i + 1)
    in
    loop 0

let port_of_listening_socket sock =
  match Eio.Net.listening_addr sock with
  | `Tcp (_, port) -> port
  | `Unix _ -> failwith "Expected TCP listening socket"

let make_client_cfg ~(ca : Ephemeral_pki.ca) ?version ?ciphers
    ?(alpn_protocols = [ "http/1.1" ]) () =
  let authenticator =
    X509.Authenticator.chain_of_trust
      ~time:(fun () -> Some (Ptime_clock.now ()))
      [ ca.Ephemeral_pki.cert ]
  in
  match
    Tls.Config.client ~authenticator ?version ?ciphers ~alpn_protocols ()
  with
  | Ok cfg -> cfg
  | Error (`Msg m) -> failwith ("Tls.Config.client failed: " ^ m)

let read_http_response buf_read =
  let status_line = Eio.Buf_read.line buf_read in
  let rec read_headers acc =
    let line = Eio.Buf_read.line buf_read in
    let trimmed =
      if String.ends_with ~suffix:"\r" line then
        String.sub line 0 (String.length line - 1)
      else line
    in
    if trimmed = "" then List.rev acc
    else
      match String.index_opt trimmed ':' with
      | None -> read_headers acc
      | Some idx ->
          let k =
            String.lowercase_ascii (String.trim (String.sub trimmed 0 idx))
          in
          let v =
            String.trim
              (String.sub trimmed (idx + 1) (String.length trimmed - idx - 1))
          in
          read_headers ((k, v) :: acc)
  in
  let headers = read_headers [] in
  let body =
    match List.assoc_opt "content-length" headers with
    | Some cl_s -> (
        match int_of_string_opt cl_s with
        | Some n when n > 0 -> Eio.Buf_read.take n buf_read
        | _ -> "")
    | None -> ""
  in
  let clean_status =
    if String.ends_with ~suffix:"\r" status_line then
      String.sub status_line 0 (String.length status_line - 1)
    else status_line
  in
  (clean_status, headers, body)

let https_get ~sw ~net ~port ~client_cfg ~host ~path =
  let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
  let raw_flow = Eio.Net.connect ~sw net addr in
  let host_dn = Domain_name.host_exn (Domain_name.of_string_exn host) in
  let tls_flow = Tls_eio.client_of_flow client_cfg ~host:host_dn raw_flow in
  let epoch =
    match Tls_eio.epoch tls_flow with
    | Ok e -> e
    | Error () -> failwith "Missing TLS epoch"
  in
  let peer_fp =
    match epoch.Tls.Core.peer_certificate with
    | Some c -> hex_of_raw (X509.Certificate.fingerprint `SHA256 c)
    | None -> failwith "Missing peer certificate"
  in
  let req =
    Printf.sprintf "GET %s HTTP/1.1\r\nHost: %s\r\nConnection: close\r\n\r\n"
      path host
  in
  Eio.Flow.copy_string req tls_flow;
  let br = Eio.Buf_read.of_flow ~max_size:65536 tls_flow in
  let status, headers, body = read_http_response br in
  (try Eio.Flow.close tls_flow with _ -> ());
  (epoch, peer_fp, status, headers, body)

let http_request ~sw ~net ~port ~raw_req =
  let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
  let flow = Eio.Net.connect ~sw net addr in
  Eio.Flow.copy_string raw_req flow;
  let br = Eio.Buf_read.of_flow ~max_size:65536 flow in
  let res = read_http_response br in
  (try Eio.Flow.close flow with _ -> ());
  res

let test_tls13_tls12_alpn_sni_and_downgrade () =
  let dir = mk_temp_dir "camavel_tls_proto" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let ca = Ephemeral_pki.create_ca () in
      let cert_default =
        Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "default.example.test" ] ()
      in
      let cert_alpha =
        Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "alpha.example.test" ] ()
      in
      let cert_beta =
        Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "beta.example.test" ] ()
      in
      let def_c, def_k =
        Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"default.crt"
          ~key_name:"default.key" cert_default
      in
      let alpha_c, alpha_k =
        Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"alpha.crt"
          ~key_name:"alpha.key" cert_alpha
      in
      let beta_c, beta_k =
        Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"beta.crt"
          ~key_name:"beta.key" cert_beta
      in
      let tls_cfg : Tls_cfg.config =
        {
          default_cert = { cert_chain_path = def_c; private_key_path = def_k };
          sni_certs =
            [
              ( "alpha.example.test",
                { cert_chain_path = alpha_c; private_key_path = alpha_k } );
              ( "beta.example.test",
                { cert_chain_path = beta_c; private_key_path = beta_k } );
            ];
          alpn_protocols = [ "http/1.1" ];
          handshake_timeout_s = 5.0;
          min_validity_days = 14;
        }
      in
      let reloader = Result.get_ok (Reloader.create tls_cfg) in
      List.iter
        (fun (host, expected) ->
          Alcotest.(check bool)
            host expected
            (Reloader.supports_host reloader host))
        [
          ("default.example.test", true);
          ("alpha.example.test", true);
          ("outside.example.test", false);
        ];
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let net = (env#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t) in
      let clock = Eio.Stdenv.clock env in
      let listen_sock =
        Eio.Net.listen net ~sw ~backlog:32 ~reuse_addr:true
          (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
      in
      let port = port_of_listening_socket listen_sock in
      let stop, wake_stop = Eio.Promise.create () in
      let ready, wake_ready = Eio.Promise.create () in
      let handler req =
        let sec = if Http.Request.is_secure req then "secure" else "plain" in
        Http.Response.text Http.Status.ok (sec ^ ":" ^ Http.Request.path req)
      in
      Eio.Fiber.both
        (fun () ->
          Tls_srv.serve_socket ~sw ~clock
            ~http_config:Http.Server.Config.default ~reloader
            ~handshake_timeout_s:5.0 ~socket:listen_sock ~stop
            ~on_ready:(fun () -> Eio.Promise.resolve wake_ready ())
            handler)
        (fun () ->
          Eio.Promise.await ready;
          (* 1. TLS 1.3 handshake + ALPN http/1.1 *)
          let c13 =
            make_client_cfg ~ca ~version:(`TLS_1_3, `TLS_1_3)
              ~alpn_protocols:[ "h2"; "http/1.1" ] ()
          in
          let ep13, fp13, st13, _, body13 =
            https_get ~sw ~net ~port ~client_cfg:c13
              ~host:"default.example.test" ~path:"/v13"
          in
          Alcotest.(check bool)
            "TLS 1.3 negotiated" true
            (ep13.Tls.Core.protocol_version = `TLS_1_3);
          Alcotest.(check (option string))
            "ALPN http/1.1 negotiated on TLS 1.3" (Some "http/1.1")
            ep13.Tls.Core.alpn_protocol;
          Alcotest.(check string)
            "default cert fingerprint" cert_default.fingerprint_hex fp13;
          Alcotest.(check bool)
            "HTTP 200 on TLS 1.3" true
            (contains_sub ~sub:"200" st13);
          Alcotest.(check string)
            "body confirms is_secure=true" "secure:/v13" body13;

          (* 2. TLS 1.2 handshake + ALPN http/1.1 *)
          let c12 =
            make_client_cfg ~ca ~version:(`TLS_1_2, `TLS_1_2)
              ~alpn_protocols:[ "http/1.1" ] ()
          in
          let ep12, _, st12, _, body12 =
            https_get ~sw ~net ~port ~client_cfg:c12
              ~host:"default.example.test" ~path:"/v12"
          in
          Alcotest.(check bool)
            "TLS 1.2 negotiated" true
            (ep12.Tls.Core.protocol_version = `TLS_1_2);
          Alcotest.(check (option string))
            "ALPN http/1.1 negotiated on TLS 1.2" (Some "http/1.1")
            ep12.Tls.Core.alpn_protocol;
          Alcotest.(check bool)
            "HTTP 200 on TLS 1.2" true
            (contains_sub ~sub:"200" st12);
          Alcotest.(check string) "body on TLS 1.2" "secure:/v12" body12;

          (* 3. SNI multi-cert routing selects distinct cert per hostname *)
          let _, fp_alpha, _, _, _ =
            https_get ~sw ~net ~port ~client_cfg:c13 ~host:"alpha.example.test"
              ~path:"/a"
          in
          let _, fp_beta, _, _, _ =
            https_get ~sw ~net ~port ~client_cfg:c13 ~host:"beta.example.test"
              ~path:"/b"
          in
          Alcotest.(check string)
            "SNI alpha cert selected" cert_alpha.fingerprint_hex fp_alpha;
          Alcotest.(check string)
            "SNI beta cert selected" cert_beta.fingerprint_hex fp_beta;
          Alcotest.(check bool)
            "alpha != beta fingerprints" true
            (not (String.equal fp_alpha fp_beta));

          (* 4. TLS 1.0 / 1.1 downgrade rejected *)
          let c_old =
            make_client_cfg ~ca ~version:(`TLS_1_0, `TLS_1_1)
              ~ciphers:Tls.Config.Ciphers.supported ()
          in
          let old_rejected =
            try
              ignore
                (https_get ~sw ~net ~port ~client_cfg:c_old
                   ~host:"default.example.test" ~path:"/");
              false
            with _ -> true
          in
          Alcotest.(check bool) "TLS 1.0/1.1 rejected" true old_rejected;

          (* 5. Weak non-AEAD CBC / static-RSA ciphers rejected *)
          let c_weak =
            make_client_cfg ~ca ~version:(`TLS_1_2, `TLS_1_2)
              ~ciphers:
                [
                  `RSA_WITH_AES_128_CBC_SHA;
                  `RSA_WITH_AES_256_CBC_SHA256;
                  `ECDHE_ECDSA_WITH_AES_128_CBC_SHA256;
                ]
              ()
          in
          let weak_rejected =
            try
              ignore
                (https_get ~sw ~net ~port ~client_cfg:c_weak
                   ~host:"default.example.test" ~path:"/");
              false
            with _ -> true
          in
          Alcotest.(check bool)
            "weak CBC/static-RSA ciphers rejected" true weak_rejected;

          Eio.Promise.resolve wake_stop ()))

let test_sighup_hot_reload_and_rollback () =
  let dir = mk_temp_dir "camavel_tls_sighup" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let ca = Ephemeral_pki.create_ca () in
      let gen1 =
        Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "reload.example.test" ] ()
      in
      let gen2 =
        Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "reload.example.test" ] ()
      in
      let mismatched =
        Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "reload.example.test" ] ()
      in
      Alcotest.(check bool)
        "gen1 != gen2 fingerprint" true
        (not (String.equal gen1.fingerprint_hex gen2.fingerprint_hex));
      let cert_path, key_path =
        Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"live.crt"
          ~key_name:"live.key" gen1
      in
      let tls_cfg : Tls_cfg.config =
        {
          default_cert =
            { cert_chain_path = cert_path; private_key_path = key_path };
          sni_certs = [];
          alpn_protocols = [ "http/1.1" ];
          handshake_timeout_s = 5.0;
          min_validity_days = 14;
        }
      in
      let reload_ok_count = Atomic.make 0 in
      let reload_err_count = Atomic.make 0 in
      let reloader =
        Result.get_ok
          (Reloader.create
             ~on_reload:(fun _ ->
               ignore (Atomic.fetch_and_add reload_ok_count 1))
             ~on_reload_error:(fun _ ->
               ignore (Atomic.fetch_and_add reload_err_count 1))
             tls_cfg)
      in
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let net = (env#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t) in
      let clock = Eio.Stdenv.clock env in
      Reloader.install_sighup ~sw ~clock reloader;
      let listen_sock =
        Eio.Net.listen net ~sw ~backlog:64 ~reuse_addr:true
          (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
      in
      let port = port_of_listening_socket listen_sock in
      let stop, wake_stop = Eio.Promise.create () in
      let ready, wake_ready = Eio.Promise.create () in
      let handler _req = Http.Response.text Http.Status.ok "ok" in
      Eio.Fiber.both
        (fun () ->
          Tls_srv.serve_socket ~sw ~clock
            ~http_config:Http.Server.Config.default ~reloader
            ~handshake_timeout_s:5.0 ~socket:listen_sock ~stop
            ~on_ready:(fun () -> Eio.Promise.resolve wake_ready ())
            handler)
        (fun () ->
          Eio.Promise.await ready;
          let client_cfg = make_client_cfg ~ca () in
          let host_dn =
            Domain_name.(host_exn (of_string_exn "reload.example.test"))
          in
          (* Open persistent keep-alive TLS connection on Gen 1 *)
          let raw_ka =
            Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
          in
          let tls_ka = Tls_eio.client_of_flow client_cfg ~host:host_dn raw_ka in
          let ka_fp =
            match Tls_eio.epoch tls_ka with
            | Ok { Tls.Core.peer_certificate = Some c; _ } ->
                hex_of_raw (X509.Certificate.fingerprint `SHA256 c)
            | _ -> failwith "Missing Gen 1 peer cert"
          in
          Alcotest.(check string)
            "initial connection uses gen1" gen1.fingerprint_hex ka_fp;
          let ka_br = Eio.Buf_read.of_flow ~max_size:65536 tls_ka in
          Eio.Flow.copy_string
            "GET /ka1 HTTP/1.1\r\n\
             Host: reload.example.test\r\n\
             Connection: keep-alive\r\n\
             \r\n"
            tls_ka;
          let st1, _, b1 = read_http_response ka_br in
          Alcotest.(check bool) "ka1 200" true (contains_sub ~sub:"200" st1);
          Alcotest.(check string) "ka1 ok" "ok" b1;

          (* Atomically replace disk files with Gen 2 and send SIGHUP while
             concurrent requests are running! *)
          let dropped = Atomic.make 0 in
          ignore
            (Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"live.crt"
               ~key_name:"live.key" gen2);
          Eio.Fiber.both
            (fun () ->
              for i = 1 to 12 do
                try
                  let _, _, st, _, body =
                    https_get ~sw ~net ~port ~client_cfg
                      ~host:"reload.example.test"
                      ~path:(Printf.sprintf "/c/%d" i)
                  in
                  if (not (contains_sub ~sub:"200" st)) || body <> "ok" then
                    ignore (Atomic.fetch_and_add dropped 1)
                with _ -> ignore (Atomic.fetch_and_add dropped 1)
              done)
            (fun () ->
              Unix.kill (Unix.getpid ()) Sys.sighup;
              let rec wait_gen2 attempts =
                if Reloader.generation reloader >= 2 then ()
                else if attempts <= 0 then
                  Alcotest.fail "Timed out waiting for SIGHUP reload to gen 2"
                else (
                  Eio.Time.sleep clock 0.02;
                  wait_gen2 (attempts - 1))
              in
              wait_gen2 100);
          Alcotest.(check int)
            "droppedRequests == 0 during SIGHUP reload" 0 (Atomic.get dropped);

          (* Existing Gen 1 keep-alive connection continues serving cleanly *)
          Eio.Flow.copy_string
            "GET /ka2 HTTP/1.1\r\n\
             Host: reload.example.test\r\n\
             Connection: close\r\n\
             \r\n"
            tls_ka;
          let st2, _, b2 = read_http_response ka_br in
          Alcotest.(check bool)
            "ka2 200 after SIGHUP" true
            (contains_sub ~sub:"200" st2);
          Alcotest.(check string) "ka2 ok" "ok" b2;
          (try Eio.Flow.close tls_ka with _ -> ());

          (* New connection receives Gen 2 certificate fingerprint *)
          let _, fp_new, st_new, _, _ =
            https_get ~sw ~net ~port ~client_cfg ~host:"reload.example.test"
              ~path:"/after"
          in
          Alcotest.(check bool)
            "new conn 200" true
            (contains_sub ~sub:"200" st_new);
          Alcotest.(check string)
            "new connection rotated to gen2" gen2.fingerprint_hex fp_new;

          (* Write mismatched private key and send SIGHUP -> error, Gen 2 preserved *)
          let bad_key_tmp = key_path ^ ".badtmp" in
          Out_channel.with_open_bin bad_key_tmp (fun oc ->
              Out_channel.output_string oc mismatched.key_pem);
          Unix.rename bad_key_tmp key_path;
          Unix.kill (Unix.getpid ()) Sys.sighup;
          let rec wait_err attempts =
            if Atomic.get reload_err_count >= 1 then ()
            else if attempts <= 0 then
              Alcotest.fail "Timed out waiting for SIGHUP error callback"
            else (
              Eio.Time.sleep clock 0.02;
              wait_err (attempts - 1))
          in
          wait_err 100;
          Alcotest.(check int)
            "generation stayed at 2 after bad SIGHUP" 2
            (Reloader.generation reloader);
          let _, fp_preserved, st_preserved, _, _ =
            https_get ~sw ~net ~port ~client_cfg ~host:"reload.example.test"
              ~path:"/preserved"
          in
          Alcotest.(check bool)
            "server still healthy after bad SIGHUP" true
            (contains_sub ~sub:"200" st_preserved);
          Alcotest.(check string)
            "gen2 preserved active without downtime" gen2.fingerprint_hex
            fp_preserved;

          Eio.Promise.resolve wake_stop ()))

let test_http_redirect_hsts_cookies_and_preflight () =
  let dir = mk_temp_dir "camavel_tls_redir" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let ca = Ephemeral_pki.create_ca () in
      let valid =
        Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "app.example.test" ] ()
      in
      let expired =
        Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "app.example.test" ]
          ~valid_from_offset_s:(-100.0 *. 86400.0)
          ~valid_until_offset_s:(-1.0 *. 86400.0) ()
      in
      let soon =
        Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "app.example.test" ]
          ~valid_from_offset_s:(-3600.0) ~valid_until_offset_s:(5.0 *. 86400.0)
          ()
      in
      let other =
        Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "app.example.test" ] ()
      in
      let cert_p, key_p =
        Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"app.crt"
          ~key_name:"app.key" valid
      in
      let exp_c, exp_k =
        Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"exp.crt"
          ~key_name:"exp.key" expired
      in
      let soon_c, soon_k =
        Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"soon.crt"
          ~key_name:"soon.key" soon
      in
      let _, other_k =
        Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"other.crt"
          ~key_name:"other.key" other
      in

      (* 1. Preflight.verify checks *)
      let now = Ptime_clock.now () in
      (match
         Preflight.verify ~cert_path:cert_p ~key_path:key_p ~min_days:14 ~now
       with
      | Camavel.Tls_pem_check.Ok _ -> ()
      | Camavel.Tls_pem_check.Error e ->
          Alcotest.fail ("Unexpected error: " ^ e.code));
      (match
         Preflight.verify ~cert_path:cert_p ~key_path:other_k ~min_days:14 ~now
       with
      | Camavel.Tls_pem_check.Error { code = "tls_key_cert_mismatch"; _ } -> ()
      | _ -> Alcotest.fail "Expected tls_key_cert_mismatch");
      (match
         Preflight.verify ~cert_path:exp_c ~key_path:exp_k ~min_days:14 ~now
       with
      | Camavel.Tls_pem_check.Error { code = "tls_cert_expired"; _ } -> ()
      | _ -> Alcotest.fail "Expected tls_cert_expired");
      (match
         Preflight.verify ~cert_path:soon_c ~key_path:soon_k ~min_days:14 ~now
       with
      | Camavel.Tls_pem_check.Error { code = "tls_cert_expiring_soon"; _ } -> ()
      | _ -> Alcotest.fail "Expected tls_cert_expiring_soon");

      (* 2. Live HTTPS with Security + Session_store (TRUSTED_PROXIES="", force_https_assumed=false,
            secure_cookies=false) + HTTP 308 redirect server *)
      let tls_cfg : Tls_cfg.config =
        {
          default_cert = { cert_chain_path = cert_p; private_key_path = key_p };
          sni_certs = [];
          alpn_protocols = [ "http/1.1" ];
          handshake_timeout_s = 5.0;
          min_validity_days = 14;
        }
      in
      let reloader = Result.get_ok (Reloader.create tls_cfg) in
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let net = (env#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t) in
      let clock = Eio.Stdenv.clock env in
      let https_sock =
        Eio.Net.listen net ~sw ~backlog:32 ~reuse_addr:true
          (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
      in
      let https_port = port_of_listening_socket https_sock in
      let http_sock =
        Eio.Net.listen net ~sw ~backlog:32 ~reuse_addr:true
          (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
      in
      let http_port = port_of_listening_socket http_sock in
      let stop, wake_stop = Eio.Promise.create () in
      let r1, wr1 = Eio.Promise.create () in
      let r2, wr2 = Eio.Promise.create () in
      let store = Http.Session.Store.in_memory () in
      let sec_cfg =
        {
          Http.Security.trusted_proxies = Http.Trusted_proxy.none;
          headers =
            Http.Security.Headers_policy.default ~force_https_assumed:false ();
          default_max_body_bytes = 1_048_576;
          leak_guard = Http.Security.Response_leak_guard.disabled;
        }
      in
      let app_handler =
        Http.Security.middleware sec_cfg
          (Http.Session_store.Middleware.wrap ~store ~clock
             ~secure_cookies:false (fun req ->
               let sess = Http.Session_store.Middleware.require_session req in
               Http.Session.put sess ~key:"user" "alice";
               Http.Response.text Http.Status.ok "https_ok"))
      in
      let redirect_handler =
        Redirect.make_handler ~allowed_hosts:[ "app.example.test" ] ~https_port
          ()
      in
      Eio.Fiber.all
        [
          (fun () ->
            Tls_srv.serve_socket ~sw ~clock
              ~http_config:Http.Server.Config.default ~reloader
              ~handshake_timeout_s:5.0 ~socket:https_sock ~stop
              ~on_ready:(fun () -> Eio.Promise.resolve wr1 ())
              app_handler);
          (fun () ->
            Http.Server.serve_socket ~sw ~clock
              ~config:Http.Server.Config.default ~socket:http_sock ~stop
              ~on_ready:(fun () -> Eio.Promise.resolve wr2 ())
              redirect_handler);
          (fun () ->
            Eio.Promise.await r1;
            Eio.Promise.await r2;
            (* 2a. Valid Host -> 308 Permanent Redirect to https://app.example.test:<port>/orders?id=7 *)
            let st308, hdr308, _ =
              http_request ~sw ~net ~port:http_port
                ~raw_req:
                  "POST /orders?id=7 HTTP/1.1\r\n\
                   Host: app.example.test\r\n\
                   Connection: close\r\n\
                   \r\n"
            in
            Alcotest.(check bool)
              "308 status" true
              (contains_sub ~sub:"308" st308);
            Alcotest.(check (option string))
              "308 Location header"
              (Some
                 (Printf.sprintf "https://app.example.test:%d/orders?id=7"
                    https_port))
              (List.assoc_opt "location" hdr308);

            (* 2b. Spoofed untrusted Host -> 400 Bad Request *)
            let st400, _, _ =
              http_request ~sw ~net ~port:http_port
                ~raw_req:
                  "GET /orders HTTP/1.1\r\n\
                   Host: evil.attacker.test\r\n\
                   Connection: close\r\n\
                   \r\n"
            in
            Alcotest.(check bool)
              "spoofed Host rejected with 400" true
              (contains_sub ~sub:"400" st400);

            (* 2c. Direct HTTPS emits HSTS + Secure cookies with TRUSTED_PROXIES="" *)
            let client_cfg = make_client_cfg ~ca () in
            let _, _, st_ok, hdrs_ok, body_ok =
              https_get ~sw ~net ~port:https_port ~client_cfg
                ~host:"app.example.test" ~path:"/dashboard"
            in
            Alcotest.(check bool)
              "HTTPS 200" true
              (contains_sub ~sub:"200" st_ok);
            Alcotest.(check string) "body" "https_ok" body_ok;
            Alcotest.(check (option string))
              "HSTS emitted automatically over direct TLS"
              (Some "max-age=31536000; includeSubDomains")
              (List.assoc_opt "strict-transport-security" hdrs_ok);
            let cookies =
              List.filter_map
                (fun (k, v) -> if k = "set-cookie" then Some v else None)
                hdrs_ok
            in
            Alcotest.(check bool)
              "Set-Cookie headers present" true (cookies <> []);
            List.iter
              (fun c ->
                Alcotest.(check bool)
                  ("Secure cookie emitted: " ^ c)
                  true
                  (contains_sub ~sub:"; Secure" c))
              cookies;
            Eio.Promise.resolve wake_stop ());
        ])

let test_outbound_client_tls () =
  (* 1. System default https_wrapper initializes cleanly via ca-certs and matches
     the exact Camavel_http.Client.https_wrapper signature used by S3/SMTP/OAuth. *)
  let (_sys_https : Http.Client.https_wrapper) =
    match Camavel_driver_tls.https_wrapper () with
    | Ok w -> w
    | Error err ->
        Alcotest.fail
          ("Camavel_driver_tls.https_wrapper failed: "
          ^ Client_tls.error_to_string err)
  in
  (* Error paths for invalid/empty/missing CA inputs *)
  (match Client_tls.of_ca_pem "not valid pem" with
  | Error (Client_tls.Invalid_ca_pem _) | Error Client_tls.Empty_ca_bundle -> ()
  | Error err ->
      Alcotest.fail
        ("Unexpected invalid PEM error: " ^ Client_tls.error_to_string err)
  | Ok _ -> Alcotest.fail "Expected error for invalid CA PEM");
  (match Client_tls.of_ca_file "/nonexistent/camavel/ca-bundle.pem" with
  | Error (Client_tls.File_unreadable _) -> ()
  | Error err ->
      Alcotest.fail
        ("Unexpected missing file error: " ^ Client_tls.error_to_string err)
  | Ok _ -> Alcotest.fail "Expected File_unreadable for missing CA file");

  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let dir = mk_temp_dir "camavel_client_tls" in
  Fun.protect ~finally:(fun () -> rm_rf dir) @@ fun () ->
  let ca = Ephemeral_pki.create_ca ~common_name:"Client TLS Test CA" () in
  let other_ca = Ephemeral_pki.create_ca ~common_name:"Untrusted Other CA" () in
  let ca_pem = X509.Certificate.encode_pem ca.cert in
  let other_ca_pem = X509.Certificate.encode_pem other_ca.cert in
  let ca_file = Filename.concat dir "ca.pem" in
  Out_channel.with_open_bin ca_file (fun oc ->
      Out_channel.output_string oc ca_pem);

  let server_issued =
    Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "localhost" ] ()
  in
  let cert_path, key_path =
    Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"server.pem"
      ~key_name:"server.key" server_issued
  in
  let tls_config =
    {
      Tls_cfg.default_cert =
        { cert_chain_path = cert_path; private_key_path = key_path };
      sni_certs = [];
      alpn_protocols = [ "http/1.1" ];
      handshake_timeout_s = 5.0;
      min_validity_days = 14;
    }
  in
  let handler (req : Http.Request.t) =
    match (Http.Request.meth req, Http.Request.path req) with
    | Http.Method.GET, "/ping" ->
        let auth =
          Option.value (Http.Request.header req "Authorization") ~default:""
        in
        Http.Response.text Http.Status.ok
          (Printf.sprintf "secure=%b auth=%s" (Http.Request.is_secure req) auth)
    | Http.Method.POST, "/form" ->
        let body =
          Result.get_ok (Http.Request.read_body req ~max_bytes:65_536)
        in
        Http.Response.text Http.Status.ok ("echo:" ^ body)
    | _ -> Http.Response.text Http.Status.not_found "not found"
  in
  let loopback port = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
  (* Resolves every name to the loopback address, because a build environment may
     not resolve localhost. Certificates are still checked against the name. *)
  let resolving_net ~sw port =
    let mock = Eio_mock.Net.make "resolver" in
    let more_than_enough = 16 in
    Eio_mock.Net.on_getaddrinfo mock
      (List.init more_than_enough (fun _ -> `Return [ loopback port ]));
    Eio_mock.Net.on_connect mock
      (List.init more_than_enough (fun _ ->
           `Run (fun () -> Eio.Net.connect ~sw net (loopback port))));
    mock
  in
  let start_tls_server ~sw ~tls_cfg fn =
    let sock =
      Eio.Net.listen net ~sw ~reuse_addr:true ~backlog:16 (loopback 0)
    in
    let port = port_of_listening_socket sock in
    let stop, wake_stop = Eio.Promise.create () in
    let done_p, wake_done = Eio.Promise.create () in
    let reloader = Result.get_ok (Reloader.create tls_cfg) in
    Eio.Fiber.fork ~sw (fun () ->
        Fun.protect
          ~finally:(fun () -> Eio.Promise.resolve wake_done ())
          (fun () ->
            Tls_srv.serve_socket ~sw ~clock
              ~http_config:Http.Server.Config.default ~reloader
              ~handshake_timeout_s:5.0 ~socket:sock ~stop handler));
    Fun.protect
      ~finally:(fun () ->
        Eio.Promise.resolve wake_stop ();
        Eio.Promise.await done_p)
      (fun () -> fn port)
  in
  Eio.Switch.run @@ fun sw ->
  start_tls_server ~sw ~tls_cfg:tls_config (fun port ->
      let net = resolving_net ~sw port in
      (* 2. Trusted CA via of_ca_pem + Camavel_http.Client GET + POST form *)
      let client_tls = Result.get_ok (Client_tls.of_ca_pem ca_pem) in
      let https = Client_tls.https_wrapper client_tls in
      let token =
        Result.get_ok
          (Camavel.Secret.of_nonempty_token "sk_live_tls_client_secret_42")
      in
      let client =
        Http.Client.make ~net ~clock ~https
          ~base_url:(Printf.sprintf "https://localhost:%d" port)
          ~bearer_token:token ()
      in
      let resp =
        match Http.Client.get client "/ping" with
        | Ok r -> r
        | Error err ->
            Alcotest.fail
              ("HTTPS GET failed: " ^ Http.Client.error_to_string err)
      in
      Alcotest.(check int) "HTTPS GET 200" 200 resp.status;
      Alcotest.(check string)
        "HTTPS GET body" "secure=true auth=Bearer sk_live_tls_client_secret_42"
        resp.body;

      (* 3. Trusted CA via of_ca_file + POST form *)
      let file_tls = Result.get_ok (Client_tls.of_ca_file ca_file) in
      let file_client =
        Http.Client.make ~net ~clock
          ~https:(Client_tls.https_wrapper file_tls)
          ~base_url:(Printf.sprintf "https://localhost:%d" port)
          ()
      in
      let form_resp =
        Result.get_ok
          (Http.Client.post_form file_client "/form" [ ("k", "v1") ])
      in
      Alcotest.(check int) "HTTPS POST form 200" 200 form_resp.status;
      Alcotest.(check string) "HTTPS POST form echo" "echo:k=v1" form_resp.body;

      (* 4. Untrusted CA fails closed and scrubs secrets *)
      let untrusted_tls = Result.get_ok (Client_tls.of_ca_pem other_ca_pem) in
      let untrusted_client =
        Http.Client.make ~net ~clock
          ~https:(Client_tls.https_wrapper untrusted_tls)
          ~bearer_token:token ()
      in
      match
        Http.Client.get untrusted_client
          (Printf.sprintf
             "https://localhost:%d/ping?token=sk_live_tls_client_secret_42" port)
      with
      | Ok _ -> Alcotest.fail "Expected untrusted CA TLS failure"
      | Error (Http.Client.Transport_error _ as err) ->
          let msg = Http.Client.error_to_string err in
          Alcotest.(check bool)
            "secret not leaked on TLS failure" false
            (contains_sub ~sub:"sk_live_tls_client_secret_42" msg)
      | Error other ->
          Alcotest.fail
            ("Expected Transport_error for untrusted CA, got: "
            ^ Http.Client.error_to_string other));

  (* 5. Hostname mismatch fails closed even when CA is trusted *)
  let wrong_host_issued =
    Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "wrong.example.test" ] ()
  in
  let wcert, wkey =
    Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"wrong.pem"
      ~key_name:"wrong.key" wrong_host_issued
  in
  let wrong_tls_cfg =
    {
      tls_config with
      default_cert = { cert_chain_path = wcert; private_key_path = wkey };
    }
  in
  start_tls_server ~sw ~tls_cfg:wrong_tls_cfg (fun port ->
      let net = resolving_net ~sw port in
      let client_tls = Result.get_ok (Client_tls.of_ca_pem ca_pem) in
      let client =
        Http.Client.make ~net ~clock
          ~https:(Client_tls.https_wrapper client_tls)
          ()
      in
      match
        Http.Client.get client (Printf.sprintf "https://localhost:%d/ping" port)
      with
      | Ok _ -> Alcotest.fail "Expected hostname mismatch TLS failure"
      | Error (Http.Client.Transport_error _) -> ()
      | Error other ->
          Alcotest.fail
            ("Expected Transport_error for hostname mismatch, got: "
            ^ Http.Client.error_to_string other))

let test_upgrader_verifies_chain_and_host () =
  (match Camavel_driver_tls.tls_upgrader () with
  | Ok (_ : sw:Eio.Switch.t -> host:string -> _ -> _) -> ()
  | Error err -> Alcotest.fail (Client_tls.error_to_string err));
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let ca = Ephemeral_pki.create_ca ~common_name:"Upgrader CA" () in
  let other_ca = Ephemeral_pki.create_ca ~common_name:"Other CA" () in
  let issued =
    Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "relay.example.test" ] ()
  in
  let server_cfg =
    Result.get_ok
      (Tls.Config.server ~certificates:(`Single (issued.chain, issued.key)) ())
  in
  let upgrader_for (ca : Ephemeral_pki.ca) =
    Client_tls.upgrader
      (Result.get_ok
         (Client_tls.of_ca_pem ~alpn_protocols:[]
            (X509.Certificate.encode_pem ca.cert)))
  in
  (* The peer greets in cleartext first, as an SMTP relay does before STARTTLS. *)
  let attempt ~ca ~host =
    Eio.Switch.run @@ fun sw ->
    let sock =
      Eio.Net.listen net ~sw ~reuse_addr:true ~backlog:1
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    in
    let port = port_of_listening_socket sock in
    Eio.Fiber.fork ~sw (fun () ->
        let flow, _ = Eio.Net.accept ~sw sock in
        Eio.Flow.copy_string "220 ready\r\n" flow;
        match Tls_eio.server_of_flow server_cfg flow with
        | tls -> (
            try
              let line =
                Eio.Buf_read.line (Eio.Buf_read.of_flow ~max_size:1024 tls)
              in
              Eio.Flow.copy_string ("echo " ^ line ^ "\n") tls
            with _ -> ())
        | exception _ -> Eio.Flow.close flow);
    let raw =
      Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
    in
    Eio.Flow.read_exact raw (Cstruct.create 11);
    match
      (upgrader_for ca) ~sw ~host
        (raw :> [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t)
    with
    | Error _ as err ->
        Eio.Flow.close raw;
        err
    | Ok tls ->
        Eio.Flow.copy_string "hello\n" tls;
        Ok (Eio.Buf_read.line (Eio.Buf_read.of_flow ~max_size:1024 tls))
  in
  Alcotest.(check (result string string))
    "verified upgrade" (Ok "echo hello")
    (attempt ~ca ~host:"relay.example.test");
  let refused label result =
    Alcotest.(check bool) label true (Result.is_error result)
  in
  refused "wrong host" (attempt ~ca ~host:"mail.example.test");
  refused "untrusted CA" (attempt ~ca:other_ca ~host:"relay.example.test");
  refused "invalid host" (attempt ~ca ~host:"")

let test_cert_reloader_cas_and_cancellation () =
  let dir = mk_temp_dir "camavel_tls_cas" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let ca = Ephemeral_pki.create_ca () in
      let srv = Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "srv.test" ] () in
      let cert_path, key_path =
        Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"srv.crt"
          ~key_name:"srv.key" srv
      in
      let cfg : Tls_cfg.config =
        {
          default_cert =
            { cert_chain_path = cert_path; private_key_path = key_path };
          sni_certs = [];
          alpn_protocols = [ "http/1.1" ];
          handshake_timeout_s = 5.0;
          min_validity_days = 14;
        }
      in
      let reloader = Result.get_ok (Reloader.create cfg) in
      Eio_main.run @@ fun _env ->
      Eio.Fiber.all
        (List.init 4 (fun _ () -> ignore (Reloader.reload reloader)));
      Alcotest.(check int)
        "concurrent reloads increment generation atomically" 5
        (Reloader.generation reloader);
      let cancel_reloader =
        Result.get_ok
          (Reloader.create
             ~on_reload:(fun _ -> raise (Eio.Cancel.Cancelled Exit))
             cfg)
      in
      let propagated =
        try
          ignore (Reloader.reload cancel_reloader);
          false
        with Eio.Cancel.Cancelled Exit -> true
      in
      Alcotest.(check bool)
        "on_reload preserves Eio.Cancel.Cancelled" true propagated)

let test_ipv6_redirect_and_bind () =
  let redirect =
    Redirect.make_handler
      ~allowed_hosts:[ "[2001:db8::1]"; "[::1]" ]
      ~https_port:8443 ()
  in
  let req_with_host host =
    Http.Request.make ~meth:Http.Method.GET ~target:"/status?ok=1"
      ~headers:[ ("Host", host) ]
      ()
  in
  let ok_resp = redirect (req_with_host "[2001:DB8::1]:8080") in
  Alcotest.(check int)
    "uppercase IPv6 Host matches lowercased allowed_hosts" 308
    (Http.Response.status ok_resp);
  Alcotest.(check (option string))
    "IPv6 Location is lowercased"
    (Some "https://[2001:db8::1]:8443/status?ok=1")
    (Http.Response.header ok_resp "Location");
  List.iter
    (fun bad_host ->
      let resp = redirect (req_with_host bad_host) in
      Alcotest.(check int)
        ("invalid IPv6 port rejected: " ^ bad_host)
        400
        (Http.Response.status resp))
    [ "[::1]:-1"; "[::1]:0"; "[::1]:65536"; "[::1]:+80"; "[::1]:0x50" ];

  (* Tls_srv.serve accepts bracketed IPv6 literal without inet_addr_of_string crash *)
  let dir = mk_temp_dir "camavel_tls_ipv6_bind" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let ca = Ephemeral_pki.create_ca ~common_name:"IPv6 Bind CA" () in
      let srv = Ephemeral_pki.issue_server_cert ~ca ~hosts:[ "localhost" ] () in
      let cert_path, key_path =
        Ephemeral_pki.write_issued_atomic ~dir ~cert_name:"srv.crt"
          ~key_name:"srv.key" srv
      in
      let tls_config : Tls_cfg.config =
        {
          default_cert =
            { cert_chain_path = cert_path; private_key_path = key_path };
          sni_certs = [];
          alpn_protocols = [ "http/1.1" ];
          handshake_timeout_s = 5.0;
          min_validity_days = 14;
        }
      in
      Eio_main.run @@ fun env ->
      let stop, wake_stop = Eio.Promise.create () in
      Eio.Switch.run @@ fun sw ->
      try
        let res =
          Tls_srv.serve ~sw
            ~env:
              (env
                :> < net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t
                   ; clock : float Eio.Time.clock_ty Eio.Resource.t >)
            ~http_config:Http.Server.Config.default ~tls_config
            ~bind:(`Tcp ("[::1]", 0))
            ~stop
            ~on_ready:(fun _ -> Eio.Promise.resolve wake_stop ())
            (fun _ -> Http.Response.text Http.Status.ok "ok")
        in
        Alcotest.(check bool) "bracketed IPv6 serve Ok" true (Result.is_ok res)
      with
      | Failure msg when contains_sub ~sub:"inet_addr_of_string" msg ->
          Alcotest.fail ("bracketed IPv6 crashed inet_addr_of_string: " ^ msg)
      | Eio.Io _ ->
          (* IPv6 loopback may be disabled in IPv4-only environments *)
          ())

let () =
  Random.self_init ();
  Alcotest.run "camavel_driver_tls"
    [
      ( "protocol_and_sni",
        [
          Loopback_case.test_case
            "TLS 1.3, TLS 1.2, ALPN http/1.1, SNI routing, and downgrade \
             rejection"
            `Quick test_tls13_tls12_alpn_sni_and_downgrade;
        ] );
      ( "sighup_reload",
        [
          Loopback_case.test_case
            "atomic SIGHUP cert reload (0 dropped) and invalid-cert rollback"
            `Quick test_sighup_hot_reload_and_rollback;
          Alcotest.test_case
            "concurrent reload CAS generation and Cancelled propagation" `Quick
            test_cert_reloader_cas_and_cancellation;
        ] );
      ( "redirect_hsts_preflight",
        [
          Loopback_case.test_case
            "HTTP 308 redirect, Host rejection, HSTS, Secure cookies, and \
             Preflight.verify"
            `Quick test_http_redirect_hsts_cookies_and_preflight;
          Loopback_case.test_case
            "IPv6 Host lowercasing, strict port validation, and bracketed bind"
            `Quick test_ipv6_redirect_and_bind;
        ] );
      ( "outbound_client_tls",
        [
          Loopback_case.test_case
            "outbound https_wrapper with Camavel_http.Client, ca-certs, \
             ephemeral CA, untrusted CA, and hostname mismatch"
            `Quick test_outbound_client_tls;
          Loopback_case.test_case
            "SMTP and Redis upgrader verifies the chain and the host name"
            `Quick test_upgrader_verifies_chain_and_host;
        ] );
    ]
