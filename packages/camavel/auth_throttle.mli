(** Persistent and in-memory login and password-reset rate throttling policies.
*)

(** {1 Types and operations} *)

type rule = {
  scope : string;  (** E.g. ["login:ip"], ["login:acct"], ["reset_req:acct"]. *)
  max_attempts : int;  (** Maximum permitted hits inside [window_s]. *)
  window_s : int;  (** Fixed window duration in seconds (> 0). *)
}

type rate_limited = {
  scope : string;
  retry_after_s : int;
      (** Strictly positive integer [>= 1] for [Retry-After]. *)
}

type policy = {
  login_per_ip : rule;  (** Default: 20 attempts / 60 s *)
  login_per_account : rule;  (** Default: 5 attempts / 300 s *)
  register_per_ip : rule;  (** Default: 10 attempts / 300 s *)
  reset_request_per_ip : rule;  (** Default: 10 attempts / 900 s *)
  reset_request_per_account : rule;  (** Default: 3 attempts / 900 s *)
  reset_consume_per_ip : rule;  (** Default: 10 attempts / 900 s *)
}

val default_policy : policy

val derive_bucket_key :
  app_key:Secret.t -> scope:string -> subject:string -> string
(** Derives ["<scope>:" ^ hex(HMAC_SHA256(subkey, lowercase_trimmed_subject))]
    using
    [Secret.derive_subkey app_key ~context:"camavel.auth.throttle.v1"
     ~bytes_len:32] so raw IP addresses and probed email addresses are not
    stored in plaintext. *)

val hit :
  Camavel_db.Pool.t ->
  app_key:Secret.t ->
  now:Ptime.t ->
  rule:rule ->
  subject:string ->
  (int, [ `Rate_limited of rate_limited ]) result
(** Atomically increments or resets the expired window in [auth_rate_buckets]
    via
    [INSERT ... ON CONFLICT (bucket_key) DO UPDATE ... RETURNING attempts,
     reset_at]. Returns [Ok remaining_attempts] when
    [attempts <= rule.max_attempts] or
    [Error (`Rate_limited { scope; retry_after_s })] when exceeded. *)

val reserve_login :
  Camavel_db.Pool.t ->
  app_key:Secret.t ->
  now:Ptime.t ->
  account_scope:string ->
  (rule * string) list ->
  (unit -> unit, [ `Rate_limited of rate_limited ]) result
(** Reserve all login buckets atomically. Invoke the returned callback once
    after successful verification to clear the account bucket and refund the
    other reservations. *)

val check_many :
  Camavel_db.Pool.t ->
  app_key:Secret.t ->
  now:Ptime.t ->
  (rule * string) list ->
  (unit, [ `Rate_limited of rate_limited ]) result
(** Evaluates rules in order (coarse IP bucket before per-account bucket) and
    returns the strictest [Rate_limited] error if any bucket is exhausted. *)

val peek_many :
  Camavel_db.Pool.t ->
  app_key:Secret.t ->
  now:Ptime.t ->
  (rule * string) list ->
  (unit, [ `Rate_limited of rate_limited ]) result
(** Read-only check that returns [Error (`Rate_limited _)] if any rule's active
    window already has [attempts >= rule.max_attempts], without incrementing
    counters. *)

val clear_bucket :
  Camavel_db.Pool.t ->
  app_key:Secret.t ->
  scope:string ->
  subject:string ->
  unit

val prune_expired : Camavel_db.Pool.t -> now:Ptime.t -> int

val with_retry_after_headers :
  rate_limited -> Camavel_http.Response.t -> Camavel_http.Response.t
(** Sets status [429 Too Many Requests] and header
    [Retry-After: <retry_after_s>]. *)

val json_429_response : rate_limited -> Camavel_http.Response.t
val ensure_registered : unit -> unit
