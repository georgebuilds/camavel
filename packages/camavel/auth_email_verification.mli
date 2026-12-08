(** Signed email verification links, persistent resend throttling, idempotent
    account updates, and immediate session principal refresh. *)

(** {1 Configuration} *)

type throttle_policy = {
  per_ip : Auth_throttle.rule;
  per_account : Auth_throttle.rule;
}

val default_throttle_policy : throttle_policy
(** Ten resends per IP and three resends per account per 900-second fixed
    window, persisted by {!Camavel.Auth.Throttle}. *)

val default_ttl_s : int
(** Equal to [3_600] seconds (60 minutes). *)

val default_verification_path : string
(** Equal to ["/email/verify"]. *)

type t

val create :
  env:Env.t ->
  ?base_url:string ->
  ?path:string ->
  ?ttl_s:int ->
  ?throttle_policy:throttle_policy ->
  unit ->
  t
(** Creates a verification flow using [env.config.app_key], [env.db], and
    [env.clock]. [base_url] defaults to [env.config.app_url], [path] defaults to
    {!default_verification_path}, and [ttl_s] defaults to {!default_ttl_s}.
    Raises [Invalid_argument] for invalid signed URL configuration, non-positive
    TTLs, or invalid throttle rules. *)

type issued = { url : string; expires_at : Ptime.t }

(** {1 Issuance and resend throttling} *)

val issue : t -> principal:Camavel_http.Session.Principal.t -> issued option
(** Issues a GET URL signed by {!Camavel_http.Signed_url}. The signed query
    binds the account's user ID and current email address. Returns [None] when
    the principal is already verified. Initial post-registration delivery uses
    this unthrottled function; user-triggered delivery should use {!resend}. *)

val resend :
  t ->
  session:Camavel_http.Session.t ->
  client_ip:string ->
  ( issued option,
    [ `Unauthenticated | `Rate_limited of Auth_throttle.rate_limited ] )
  result
(** Requires an authenticated session principal, returns [Ok None] if it is
    already verified, and otherwise charges both [per_ip] and [per_account]
    buckets through {!Camavel.Auth.Throttle.check_many} before issuing a fresh
    link. *)

(** {1 Verification and persistence} *)

type verify_error =
  [ `Unauthenticated
  | `Invalid_or_expired_link
  | `Principal_mismatch
  | `Account_not_found ]

val pp_verify_error : Format.formatter -> verify_error -> unit
val verify_error_to_string : verify_error -> string

val mark_email_verified_tx :
  Camavel_db.Tx.t ->
  now:Ptime.t ->
  user_id:Camavel_shared.Id.User_id.t ->
  (string, [ `Account_not_found ]) result
(** Atomically executes
    [UPDATE users SET email_verified_at = COALESCE(email_verified_at, now)] and
    returns the stored RFC 3339 UTC timestamp. Repeated calls preserve the
    original timestamp, making verification and signed-link replay idempotent
    across SQLite 3 and PostgreSQL 16. *)

val verify :
  t ->
  session:Camavel_http.Session.t ->
  Camavel_http.Request.t ->
  (Camavel_http.Session.Principal.t, verify_error) result
(** Requires an authenticated session, verifies the request method, configured
    path, sorted query, signature, and expiry, and binds the signed user ID and
    email to the current session principal. On success it runs
    {!mark_email_verified_tx} in a transaction, refreshes the principal stored
    in [session] with the persisted timestamp, and returns that principal.
    Replaying a valid link is safe and retains the original verification time.
*)

val ensure_registered : unit -> unit
