(** Redis and Valkey connection URI parsing, applicative configuration decoding,
    and redacted credential formatting. *)

(** {1 Types and operations} *)

type flow = [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

type tls_upgrader =
  sw:Eio.Switch.t -> host:string -> flow -> (flow, string) result

type t = {
  host : string;
  port : int;
  use_tls : bool;
  username : string option;
  password : Camavel.Secret.t option;
  database : int;
  key_prefix : string;
  pool_size : int;
  connect_timeout_s : float;
  command_timeout_s : float;
}

val of_uri :
  ?key_prefix:string ->
  ?pool_size:int ->
  ?connect_timeout_s:float ->
  ?command_timeout_s:float ->
  Uri.t ->
  (t, string) result
(** Parses [redis://[user:pass@]host[:port][/db]] and [rediss://...], wrapping
    [password] in [Camavel.Secret.t] and enforcing [0 <= db <= 15] and
    [1 <= pool_size <= 256]. *)

val decode : Camavel.Config.Source.t -> (t, Camavel.Config.Boot_error.t) result
(** Applicatively decodes [REDIS_URL], [REDIS_KEY_PREFIX], [REDIS_POOL_SIZE],
    [REDIS_CONNECT_TIMEOUT_MS], and [REDIS_COMMAND_TIMEOUT_MS]. *)

val pp : Format.formatter -> t -> unit
(** Always prints [<REDACTED>] for [password]. *)
