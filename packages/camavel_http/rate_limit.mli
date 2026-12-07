(** Request rate limiting rules, key extractors, and in-memory or SQL-backed
    sliding-window stores. *)

(** {1 Types and operations} *)

type key_decision = [ `Key of string | `Bypass ]
type key_extractor = Request.t -> key_decision

module Key_by : sig
  val ip : ?proxies:Trusted_proxy.t -> unit -> key_extractor
  (** Uses [Request.attr Trusted_proxy.attr_key] when [Trusted_proxy.middleware]
      already executed on the request; otherwise resolves
      [Trusted_proxy.resolve] with [proxies] (default [Trusted_proxy.none],
      ignoring untrusted [X-Forwarded-*] headers) and returns
      [`Key ("ip:" ^ client_ip)]. *)

  val user_or_ip : ?proxies:Trusted_proxy.t -> unit -> key_extractor
  (** Returns [`Key ("user:" ^ User_id.to_string p.user_id)] when
      [Session_store.Middleware.get_session req] carries an authenticated
      [Principal.t], falling back to [ip ?proxies () req] for guests. *)

  val user_only : key_extractor
  (** Keys authenticated requests by [User_id.t] and returns [`Bypass] for
      unauthenticated requests. *)

  val custom : (Request.t -> key_decision) -> key_extractor
end

module Rule : sig
  type t = private {
    name : string;
    limit : int;
    window_s : int;
    cost : int;
    key_by : key_extractor;
  }

  val fixed_window :
    name:string ->
    limit:int ->
    window_s:int ->
    ?cost:int ->
    key_by:key_extractor ->
    unit ->
    t
  (** Validates [name] against [^[a-z0-9][a-z0-9._:-]{0,63}$], [limit >= 1],
      [window_s >= 1], and [cost >= 1] (default [1]). *)

  val per_minute : name:string -> limit:int -> key_by:key_extractor -> t
  val per_hour : name:string -> limit:int -> key_by:key_extractor -> t
end

type decision = {
  limiter : string;
  allowed : bool;
  limit : int;
  remaining : int;
  reset_epoch_s : int64;
  retry_after_s : int;  (** [0] when [allowed = true], [>= 1] when throttled. *)
}

module Store : sig
  type t

  val register_queries : unit -> unit

  val sql :
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    ?hmac_subkey:string ->
    Camavel_db.Pool.t ->
    t
  (** Multi-instance atomic fixed-window store over [rate_limit_windows].
      Derives ["<rule.name>:" ^ hex(HMAC_SHA256(hmac_subkey, actor_key))] (or
      SHA-256 when [hmac_subkey] is omitted in low-level tests) and executes a
      single-round-trip
      [INSERT ... ON CONFLICT (bucket_key) DO UPDATE ... RETURNING hits,
       reset_at] clamping [hits] at [2_147_483_647]. *)

  val in_memory :
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    ?max_buckets:int ->
    unit ->
    t
  (** Deterministic [Eio.Mutex.t]-guarded store reading [Eio.Time.now clock] for
      unit suites and [Eio_mock.Clock] window-reset assertions. *)

  val check : t -> Rule.t -> actor_key:string -> decision
  val reset : t -> limiter:string -> actor_key:string -> unit
end

module Driver : sig
  module type S = sig
    type driver

    val driver_name : string
    val to_store : driver -> Store.t
  end

  val bucket_key :
    ?hmac_subkey:string -> limiter:string -> actor_key:string -> string
  (** Deterministic ["<limiter>:" ^ hex(HMAC_SHA256(subkey, actor_key))] (or
      SHA-256 when [hmac_subkey] is omitted), matching [Store.sql] key hygiene
      so raw IPs and emails are not written directly as Redis keys. *)

  val make :
    driver_name:string ->
    check:(Rule.t -> actor_key:string -> decision) ->
    reset:(limiter:string -> actor_key:string -> unit) ->
    Store.t
end

val prune_expired : ?now:Ptime.t -> Camavel_db.Pool.t -> int
(** Deletes expired rows from [rate_limit_windows] where [reset_at <= now]. *)

val attach_quota_headers : decision -> Response.t -> Response.t
(** Sets [X-RateLimit-Limit], [X-RateLimit-Remaining], and [X-RateLimit-Reset]
    on [Response.t]. *)

val default_429_response : Request.t -> decision -> Response.t
(** Emits HTTP [429 Too Many Requests] with [Retry-After], [X-RateLimit-*],
    [Cache-Control: no-store, private], and [Vary: Accept, X-Inertia]: 1. JSON
    [{"schemaVersion": 1, "error": "too_many_requests", "message": ...,
     "limiter": ..., "limit": ..., "remaining": 0, "resetAt": ...,
     "retryAfterSeconds": ...}] when the request path starts with ["/api/"],
    [Accept] includes ["application/json"], or [X-Inertia: true] is set. 2.
    Escaped [.cm-flash-error] HTML fragment (without [<!DOCTYPE html>]) when
    [HX-Request: true] is present. 3. Escaped standalone HTML5
    [429 Too Many Requests] document otherwise. *)

val middleware :
  store:Store.t ->
  ?on_throttled:(Request.t -> decision -> Response.t) ->
  Rule.t ->
  Middleware.t

val middleware_many :
  store:Store.t ->
  ?on_throttled:(Request.t -> decision -> Response.t) ->
  Rule.t list ->
  Middleware.t
(** Evaluates rules sequentially; short-circuits immediately with [429] on the
    first exhausted rule, or runs the handler and attaches [X-RateLimit-*]
    headers from the rule with the lowest [remaining] count. *)
