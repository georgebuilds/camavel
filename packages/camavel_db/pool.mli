type config = {
  uri : Uri.t;
  max_size : int;
  connect_timeout_s : float;
  checkout_timeout_s : float;
}

val default_config : ?max_size:int -> Uri.t -> config

type t

val with_pool :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  stdenv:Eio_unix.Stdenv.base ->
  config:config ->
  (t -> 'a) ->
  'a

val make_mock : dialect:Dialect.t -> ?max_size:int -> unit -> t
val dialect : t -> Dialect.t
val max_size : t -> int
val is_draining : t -> bool
val drain : t -> timeout_s:float -> unit
val close : t -> unit
