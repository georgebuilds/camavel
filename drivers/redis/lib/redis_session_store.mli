(** Redis/Valkey session store preserving SHA-256 cookie token hashing at rest,
    atomic fixation rotation cleanup, idle/absolute/[remember_me] TTL policies,
    and per-user session revocation. *)

(** {1 Types and operations} *)

type t

val backend_name : string

val create :
  ?cookie_name:string ->
  ?policy:Camavel_http.Session_store.ttl_policy ->
  ?prefix:string ->
  ?refresh_principal:
    (Camavel_shared.Ids.User_id.t -> Camavel_http.Session.Principal.t option) ->
  Redis_client.t ->
  t

val to_store : t -> Camavel_http.Session.Store.t
(** Key format: [<prefix>:sess:<Session.sha256_token raw_cookie>]. Does not
    store raw session cookie tokens in Redis. Atomically removes every digest
    from [Session.drain_retired_token_hashes] before writing rotated keys,
    enforces idle/absolute/[remember_me] TTLs, and tracks
    [<prefix>:user_sess:<uid>].

    [load_or_create] raises {!Camavel_http.Session_store.Unavailable} when Redis
    cannot be read. {!Camavel_http.Session_store.Middleware.wrap} then answers
    with [503] and keeps the session cookie. *)

val revoke_user_sessions :
  ?except_token_hash:string ->
  t ->
  user_id:Camavel_shared.Ids.User_id.t ->
  (int, Redis_client.error) result

val on_password_reset :
  t -> Camavel_db.Tx.t -> user_id:Camavel_shared.Ids.User_id.t -> unit
(** Pass [on_password_reset t] to [Camavel.Auth.create] when using [to_store t].
    Raises on Redis failure so the SQL reset rolls back. Redis deletions cannot
    be rolled back if a later SQL operation fails. *)
