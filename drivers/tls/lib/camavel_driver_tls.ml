(* MIT License. Public umbrella module for camavel_driver_tls. *)

module Tls_config = Tls_config
module Cert_reloader = Cert_reloader
module Http_redirect = Http_redirect
module Preflight = Preflight
module Server = Server
module Client_tls = Client_tls

let https_wrapper ?alpn_protocols () =
  Result.map Client_tls.https_wrapper
    (Client_tls.system_default ?alpn_protocols ())

let tls_upgrader () =
  Result.map Client_tls.upgrader
    (Client_tls.system_default ~alpn_protocols:[] ())
