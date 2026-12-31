(** Deterministic in-process Eio RESP3 mock server for offline testing of
    [camavel_driver_redis] without an external Redis or Valkey daemon. *)

type t

val start :
  sw:Eio.Switch.t ->
  net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?password:string ->
  ?ignore_ping:bool ->
  unit ->
  t

val port : t -> int
val uri : ?db:int -> ?password:string -> t -> Uri.t
val all_keys : t -> string list
val all_string_values : t -> string list
val clear_scripts : t -> unit
val drop_clients : t -> unit
val drop_subscribers : t -> unit
val close : t -> unit
