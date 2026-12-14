(* MIT License. Hardened pure-OCaml OCaml-TLS outbound HTTPS wrapper for the
   standalone camavel-facture operator CLI (enabled via optional depopts). *)

type https_wrapper =
  Uri.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

type transport = Configured of https_wrapper | Unavailable

let is_tls_available = true
let rng_initialized = Atomic.make false

let ensure_rng () =
  if Atomic.compare_and_set rng_initialized false true then
    Mirage_crypto_rng_unix.use_default ()

let allowed_ciphers : Tls.Ciphersuite.ciphersuite list =
  [
    (* TLS 1.3 AEAD suites *)
    `AES_256_GCM_SHA384;
    `AES_128_GCM_SHA256;
    `CHACHA20_POLY1305_SHA256;
    (* TLS 1.2 forward-secret AEAD suites *)
    `ECDHE_ECDSA_WITH_AES_256_GCM_SHA384;
    `ECDHE_ECDSA_WITH_AES_128_GCM_SHA256;
    `ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256;
    `ECDHE_RSA_WITH_AES_256_GCM_SHA384;
    `ECDHE_RSA_WITH_AES_128_GCM_SHA256;
    `ECDHE_RSA_WITH_CHACHA20_POLY1305_SHA256;
    `DHE_RSA_WITH_AES_256_GCM_SHA384;
    `DHE_RSA_WITH_AES_128_GCM_SHA256;
    `DHE_RSA_WITH_CHACHA20_POLY1305_SHA256;
  ]

let strip_ipv6_brackets s =
  let len = String.length s in
  if len >= 2 && s.[0] = '[' && s.[len - 1] = ']' then String.sub s 1 (len - 2)
  else s

let wrap_flow tls_config (uri : Uri.t)
    (raw_flow : [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t)
    : [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t =
  ensure_rng ();
  match Uri.host uri with
  | None -> invalid_arg "camavel-facture: HTTPS URI is missing a host"
  | Some raw_host ->
      let trimmed = strip_ipv6_brackets (String.trim raw_host) in
      if String.length trimmed = 0 then
        invalid_arg "camavel-facture: HTTPS URI host is empty";
      let tls_flow =
        match Ipaddr.of_string trimmed with
        | Ok ip -> Tls_eio.client_of_flow tls_config ~ip raw_flow
        | Error _ -> (
            match Domain_name.of_string trimmed with
            | Error _ ->
                invalid_arg
                  (Printf.sprintf "camavel-facture: invalid HTTPS host %S"
                     trimmed)
            | Ok dn -> (
                match Domain_name.host dn with
                | Ok host -> Tls_eio.client_of_flow tls_config ~host raw_flow
                | Error _ ->
                    invalid_arg
                      (Printf.sprintf "camavel-facture: invalid HTTPS host %S"
                         trimmed)))
      in
      (tls_flow
        :> [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t)

let build_https_wrapper () =
  ensure_rng ();
  match Ca_certs.authenticator () with
  | Error (`Msg reason) ->
      Error ("Unable to load system CA certificates: " ^ reason)
  | Ok authenticator -> (
      match
        Tls.Config.client ~authenticator ~version:(`TLS_1_2, `TLS_1_3)
          ~ciphers:allowed_ciphers ~alpn_protocols:[ "http/1.1" ] ()
      with
      | Error (`Msg reason) ->
          Error ("TLS client configuration error: " ^ reason)
      | Ok tls_config -> Ok (Configured (wrap_flow tls_config)))
