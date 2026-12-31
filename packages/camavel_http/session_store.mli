(** Pluggable session storage backends supporting AEAD cookies,
    SQLite/PostgreSQL database tables, and in-memory test stores. *)

(** {1 Types and operations} *)

type driver_kind = Cookie_aead | Database | In_memory

val driver_kind_to_string : driver_kind -> string

val driver_kind_of_string : string -> (driver_kind, string) result
(** Accepts ["database"], ["cookie"], and ["memory"]. *)

type ttl_policy = {
  idle_ttl_s : int;  (** Default [7_200] (2 hours). *)
  absolute_ttl_s : int;  (** Default [86_400] (24 hours). *)
  remember_idle_ttl_s : int;  (** Default [2_592_000] (30 days). *)
  remember_absolute_ttl_s : int;  (** Default [2_592_000] (30 days). *)
}

val default_ttl_policy : ttl_policy

val cookie_aead :
  codec:Session.Codec.codec ->
  ?policy:ttl_policy ->
  cookie_name:string ->
  unit ->
  Session.Store.t

val in_memory :
  ?policy:ttl_policy -> ?cookie_name:string -> unit -> Session.Store.t

val database :
  pool:Camavel_db.Pool.t ->
  ?policy:ttl_policy ->
  ?cookie_name:string ->
  unit ->
  Session.Store.t
(** Persists sessions in the [sessions] table:
    - Browser cookie holds a 64-char lowercase hex token (32 bytes from
      [Mirage_crypto_rng]).
    - Database column [sessions.id] stores only
      [Session.sha256_token raw_cookie] (64 hex chars).
    - On [load_or_create]: looks up [sessions] LEFT JOIN [users] by
      [sha256_token], checks [now < expires_at],
      [now - last_active_at <= effective_idle_ttl], and
      [now - created_at <= effective_absolute_ttl]; if expired or if [user_id]
      references a deleted user, deletes the stale row and returns a fresh
      anonymous [Session.t]. When [user_id] is present and valid, refreshes
      [Principal.t] ([email], [email_verified_at]) from the joined [users] row.
    - On [persist]: inside [Camavel_db.Tx.transaction], deletes every digest
      returned by [Session.drain_retired_token_hashes] and, unless
      [Session.is_invalidated session] is [true] with empty flash and errors,
      upserts the active row with updated [last_active_at] and
      [expires_at = min (created_at + abs_ttl) (now + idle_ttl)]. *)

val revoke_user_sessions :
  ?except_token_hash:string ->
  Camavel_db.Pool.t ->
  user_id:Camavel_shared.Id.User_id.t ->
  int
(** Deletes all [sessions] rows for [user_id] (optionally preserving one newly
    rotated [except_token_hash]), returning the count of deleted rows. *)

val revoke_user_sessions_tx :
  ?except_token_hash:string ->
  Camavel_db.Tx.t ->
  user_id:Camavel_shared.Id.User_id.t ->
  int

val prune_expired : Camavel_db.Pool.t -> now:Ptime.t -> int
(** Executes [DELETE FROM sessions WHERE expires_at <= ?] using
    [idx_sessions_expires_at] and returns the number of removed rows. *)

val ensure_registered : unit -> unit
(** Forces static SQL query registration in [Camavel_db.Query_registry]. *)

module Driver : sig
  module type S = sig
    type driver

    val backend_name : string
    val to_store : driver -> Session.Store.t
  end

  val fresh_at : now_s:float -> Session.t
  val should_omit_persist : Session.t -> bool
  val effective_remaining_ttl_s : ttl_policy -> now_s:float -> Session.t -> int
  val encode_payload_json : Session.t -> Yojson.Safe.t

  val rehydrate :
    id:string ->
    csrf_secret:string ->
    principal:Session.Principal.t option ->
    default_created_at_s:float ->
    Yojson.Safe.t ->
    (Session.t, string) result
  (** Public documented counterpart to internal session payload codecs so
      external stores (such as [camavel_driver_redis]) preserve exact SHA-256
      keying, flash/error bag persistence, and fixation rotation invariants. *)

  val make :
    backend_name:string ->
    cookie_name:string ->
    ?policy:ttl_policy ->
    load_or_create:
      (clock:float Eio.Time.clock_ty Eio.Resource.t ->
      cookie_value:string option ->
      Session.t) ->
    persist:
      (clock:float Eio.Time.clock_ty Eio.Resource.t ->
      Session.t ->
      (string, Session.Store.persist_error) result) ->
    unit ->
    Session.Store.t
end

exception Unavailable of string
(** Raised by [load_or_create] of a driver that cannot read its backend. The
    reason must not contain credentials. {!Middleware.wrap} answers with [503]
    and leaves the session cookie unchanged. *)

module Middleware : sig
  val session_key : Session.t Request.Attr.key
  val get_session : Request.t -> Session.t option
  val require_session : Request.t -> Session.t

  val wrap :
    store:Session.Store.t ->
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    secure_cookies:bool ->
    ?policy:ttl_policy ->
    ?skip_persist:(Request.t -> bool) ->
    Middleware.t
  (** Loads or creates [Session.t] from [store], attaches [session_key] to
      [Request.t], runs the downstream handler, persists [Session.t], and emits
      [Session.clear_cookie_header] when invalidated without flash or errors or
      [Session.cookie_header] with [Max-Age] matching the active standard or
      [remember_me] TTL window plus [Csrf.xsrf_cookie_header].

      When [skip_persist req] is [true] the session is still loaded and
      attached, but the store is not written and no session or CSRF cookie is
      emitted for that request. Bearer-token routes use this so a cookie that is
      presented alongside a bearer credential is never refreshed. *)
end
