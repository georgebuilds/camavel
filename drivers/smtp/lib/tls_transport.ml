(* MIT License. Pluggable Eio two-way TLS transport types and loopback host check. *)

type flow = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t
type upgrader = sw:Eio.Switch.t -> host:string -> flow -> (flow, string) result

let is_loopback_host raw =
  match String.lowercase_ascii (String.trim raw) with
  | "127.0.0.1" | "::1" | "[::1]" | "localhost" -> true
  | _ -> false
