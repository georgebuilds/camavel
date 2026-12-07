(** Atomic Redis/Valkey Lua [EVALSHA] sliding-window rate-limit store
    implementing [Camavel_http.Rate_limit.Driver.S]. *)

(** {1 Types and operations} *)

type t

val driver_name : string

val create :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?hmac_subkey:string ->
  ?prefix:string ->
  Redis_client.t ->
  t

val to_store : t -> Camavel_http.Rate_limit.Store.t
(** Executes the atomic sliding-window sorted-set Lua script via
    {!Redis_client.evalsha_or_eval} in a single RTT. *)

val sliding_window_lua_script : string
