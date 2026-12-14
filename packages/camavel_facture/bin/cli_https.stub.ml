(* MIT License. Fallback HTTPS stub when optional TLS depopts (tls-eio and
   ca-certs) are not installed in the switch. *)

type https_wrapper =
  Uri.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

type transport = Configured of https_wrapper | Unavailable

let is_tls_available = false
let build_https_wrapper () = Ok Unavailable
