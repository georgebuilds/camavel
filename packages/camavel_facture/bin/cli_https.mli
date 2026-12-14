(** Optional pure-OCaml HTTPS transport for the standalone [camavel-facture]
    CLI, selected at build time via Dune [(select ...)] when [tls-eio] and
    [ca-certs] are installed in the switch. *)

type https_wrapper =
  Uri.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

type transport = Configured of https_wrapper | Unavailable

val is_tls_available : bool
val build_https_wrapper : unit -> (transport, string) result
