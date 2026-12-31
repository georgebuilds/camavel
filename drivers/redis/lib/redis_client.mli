(** Pure-OCaml Eio RESP3 pooled Redis/Valkey client and dedicated reconnecting
    pub/sub push-frame subscriber. *)

(** {1 Types and operations} *)

type error =
  | Connect_failed of string
  | Tls_required of string
  | Auth_failed of string
  | Timeout of string
  | Protocol of Resp3.parse_error
  | Server_error of { code : string; message : string }
  | Pool_closed

val pp_error : Format.formatter -> error -> unit
(** Does not include raw [Secret.t] password bytes in formatted diagnostics. *)

val error_to_string : error -> string

type t

val create :
  sw:Eio.Switch.t ->
  net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?tls_upgrader:Redis_config.tls_upgrader ->
  Redis_config.t ->
  (t, error) result
(** Fails closed with [Error (Tls_required _)] when [config.use_tls = true] and
    [tls_upgrader = None]. Each pooled connection executes [HELLO 3] (with
    [AUTH <user|default> <pass>] when configured) and [SELECT <db>] on open. *)

val close : t -> unit
val config : t -> Redis_config.t
val command : t -> string list -> (Resp3.value, error) result
val ping : t -> (string, error) result

val get : t -> string -> (string option, error) result
(** Retries once on a new connection when a pooled connection was already
    closed. *)

val set :
  t ->
  ?px_ms:int64 ->
  ?nx:bool ->
  ?xx:bool ->
  string ->
  string ->
  (bool, error) result

val del : t -> string list -> (int64, error) result
val unlink : t -> string list -> (int64, error) result
val pexpire : t -> string -> px_ms:int64 -> (bool, error) result

val evalsha_or_eval :
  t ->
  script:string ->
  keys:string list ->
  args:string list ->
  (Resp3.value, error) result
(** Computes lowercase 40-hex SHA-1 of [script] via [Digestif.SHA1], attempts
    [EVALSHA], and falls back transparently to [EVAL] on [NOSCRIPT]. *)

val publish : t -> channel:string -> payload:string -> (int64, error) result

module Subscriber : sig
  type t

  val start :
    sw:Eio.Switch.t ->
    net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    ?tls_upgrader:Redis_config.tls_upgrader ->
    config:Redis_config.t ->
    on_message:(channel:string -> payload:string -> unit) ->
    ?on_reconnect:(attempt:int -> unit) ->
    unit ->
    (t, error) result
  (** Runs a dedicated non-pooled RESP3 connection receiving [Push] frames
      (["message", channel, payload]) while serializing [SUBSCRIBE] and
      [UNSUBSCRIBE] commands across a write mutex and re-subscribing active
      channels with jittered exponential backoff after transient disconnects. *)

  val subscribe : t -> string -> (unit, error) result
  val unsubscribe : t -> string -> (unit, error) result
  val close : t -> unit
end
