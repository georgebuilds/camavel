(* MIT License. Hardened pure-OCaml OCaml-TLS outbound HTTPS client wrapper. *)

type error =
  | Ca_certs_unavailable of string
  | File_unreadable of { path : string; reason : string }
  | Invalid_ca_pem of string
  | Empty_ca_bundle
  | Tls_config_error of string

let pp_error fmt = function
  | Ca_certs_unavailable reason ->
      Format.fprintf fmt "Unable to load system CA certificates: %s" reason
  | File_unreadable { path; reason } ->
      Format.fprintf fmt "Unable to read CA PEM file %S: %s" path reason
  | Invalid_ca_pem reason ->
      Format.fprintf fmt "Invalid CA PEM bundle: %s" reason
  | Empty_ca_bundle ->
      Format.pp_print_string fmt "CA PEM bundle contains zero certificates"
  | Tls_config_error reason ->
      Format.fprintf fmt "TLS client configuration error: %s" reason

let error_to_string err = Format.asprintf "%a" pp_error err

type t = { tls_config : Tls.Config.client }

let rng_initialized = Atomic.make false

let ensure_rng () =
  if Atomic.compare_and_set rng_initialized false true then
    Mirage_crypto_rng_unix.use_default ()

let of_authenticator ?(alpn_protocols = [ "http/1.1" ])
    ?(ciphers = Tls_config.allowed_ciphers) authenticator =
  ensure_rng ();
  match
    Tls.Config.client ~authenticator ~version:(`TLS_1_2, `TLS_1_3) ~ciphers
      ~alpn_protocols ()
  with
  | Ok tls_config -> Ok { tls_config }
  | Error (`Msg reason) -> Error (Tls_config_error reason)

let system_default ?alpn_protocols ?ciphers () =
  ensure_rng ();
  match Ca_certs.authenticator () with
  | Error (`Msg reason) -> Error (Ca_certs_unavailable reason)
  | Ok authenticator -> of_authenticator ?alpn_protocols ?ciphers authenticator

let of_ca_pem ?(now = fun () -> Some (Ptime_clock.now ())) ?alpn_protocols
    ?ciphers pem =
  ensure_rng ();
  match X509.Certificate.decode_pem_multiple pem with
  | Error (`Msg reason) -> Error (Invalid_ca_pem reason)
  | Ok [] -> Error Empty_ca_bundle
  | Ok cas ->
      let authenticator = X509.Authenticator.chain_of_trust ~time:now cas in
      of_authenticator ?alpn_protocols ?ciphers authenticator

let of_ca_file ?now ?alpn_protocols ?ciphers path =
  match
    try Ok (In_channel.with_open_bin path In_channel.input_all)
    with Sys_error reason -> Error (File_unreadable { path; reason })
  with
  | Error _ as err -> err
  | Ok pem -> of_ca_pem ?now ?alpn_protocols ?ciphers pem

let of_tls_config tls_config =
  ensure_rng ();
  { tls_config }

let tls_config t = t.tls_config

let strip_ipv6_brackets s =
  let len = String.length s in
  if len >= 2 && s.[0] = '[' && s.[len - 1] = ']' then String.sub s 1 (len - 2)
  else s

let wrap_flow t (uri : Uri.t)
    (raw_flow : [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t)
    : [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t =
  ensure_rng ();
  match Uri.host uri with
  | None ->
      invalid_arg "Camavel_driver_tls.Client_tls: HTTPS URI is missing a host"
  | Some raw_host ->
      let trimmed = strip_ipv6_brackets (String.trim raw_host) in
      if String.length trimmed = 0 then
        invalid_arg "Camavel_driver_tls.Client_tls: HTTPS URI host is empty";
      let tls_flow =
        match Ipaddr.of_string trimmed with
        | Ok ip -> Tls_eio.client_of_flow t.tls_config ~ip raw_flow
        | Error _ -> (
            match Domain_name.of_string trimmed with
            | Error _ ->
                invalid_arg
                  (Printf.sprintf
                     "Camavel_driver_tls.Client_tls: invalid HTTPS host %S"
                     trimmed)
            | Ok dn -> (
                match Domain_name.host dn with
                | Ok host -> Tls_eio.client_of_flow t.tls_config ~host raw_flow
                | Error _ ->
                    invalid_arg
                      (Printf.sprintf
                         "Camavel_driver_tls.Client_tls: invalid HTTPS host %S"
                         trimmed)))
      in
      (tls_flow
        :> [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t)

let https_wrapper t = wrap_flow t
