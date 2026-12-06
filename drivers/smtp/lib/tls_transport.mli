(** Pluggable Eio two-way TLS transport interfaces and loopback host checks for
    SMTP delivery. *)

(** {1 Types and operations} *)

type flow = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t
type upgrader = sw:Eio.Switch.t -> host:string -> flow -> (flow, string) result

val is_loopback_host : string -> bool
(** Returns [true] only for ["127.0.0.1"], ["::1"], ["[::1]"], and case-folded
    ["localhost"]. Used to block accidental cleartext [AUTH PLAIN] over
    networks. *)
