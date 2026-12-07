(** Authentication facade combining Argon2id password hashing, TOTP two-factor
    authentication, SHA-256 reset tokens, persistent auth throttling, and
    normalized emails. *)

(** {1 Modules and types} *)

module Password = Auth_password
module Reset_token = Auth_reset_token
module Throttle = Auth_throttle
module Totp = Auth_totp

module Email_norm : sig
  type error = [ `Empty | `Too_long | `Invalid_format ]

  val normalize : string -> (string, error) result
  (** Trims ASCII whitespace, lowercases ASCII characters, enforces length
      [<= 254] bytes, and checks a single ['@'] with non-empty local and domain
      labels containing at least one ['.']. *)

  val error_to_string : error -> string
end

type account_record = {
  user_id : Camavel_shared.Id.User_id.t;
  email : string;
  password_hash : string;
  email_verified_at : string option;
}

type repository = {
  find_by_email : Camavel_db.Pool.t -> string -> account_record option;
  find_by_id :
    Camavel_db.Pool.t -> Camavel_shared.Id.User_id.t -> account_record option;
  insert_user :
    Camavel_db.Tx.t ->
    user_id:Camavel_shared.Id.User_id.t ->
    email:string ->
    password_hash:Password.encoded_hash ->
    (account_record, [ `Email_taken ]) result;
  update_password_hash :
    Camavel_db.Tx.t ->
    user_id:Camavel_shared.Id.User_id.t ->
    password_hash:Password.encoded_hash ->
    unit;
}

type t

val create :
  env:Env.t ->
  repo:repository ->
  ?password_cost:Password.cost ->
  ?throttle_policy:Throttle.policy ->
  ?reset_ttl_s:int ->
  ?resolve_client_ip:(Camavel_http.Request.t -> string) ->
  ?legacy_verifier:
    (pool:Eio.Executor_pool.t -> encoded:string -> string -> bool) ->
  unit ->
  t
(** Precomputes [dummy_hash] on [env.executor_pool] for [password_cost] (default
    [Password.owasp_production]) and defaults [resolve_client_ip] to
    [Camavel_http.Trusted_proxy.client_ip]. When optional [legacy_verifier] is
    provided and a stored account hash is not an Argon2id v19 PHC string,
    {!login} delegates verification to [legacy_verifier] and immediately
    rehashes matching passwords to Argon2id via [repo.update_password_hash]. *)

val client_ip : t -> Camavel_http.Request.t -> string

val sanitize_intended_path : ?default:string -> string option -> string
(** Accepts only relative paths starting with a single ['/'] (rejecting ['//'],
    ['/\\'], control characters, and absolute URLs) and defaults to ["/posts"].
*)

val register :
  t ->
  session:Camavel_http.Session.t ->
  client_ip:string ->
  new_user_id:(unit -> Camavel_shared.Id.User_id.t) ->
  email:string ->
  password:string ->
  password_confirmation:string ->
  ( Camavel_http.Session.Principal.t,
    [ `Validation of Validation.Field_errors.t
    | `Rate_limited of Throttle.rate_limited ] )
  result

val login :
  t ->
  session:Camavel_http.Session.t ->
  client_ip:string ->
  email:string ->
  password:string ->
  remember_me:bool ->
  ( Camavel_http.Session.Principal.t,
    [ `Invalid_credentials
    | `Validation of Validation.Field_errors.t
    | `Rate_limited of Throttle.rate_limited ] )
  result
(** Checks [login_per_ip], the [(client_ip, email)] [login_per_account] bucket,
    and a high global per-account stuffing ceiling; verifies Argon2id hashes (or
    falls back to [legacy_verifier] for non-Argon2id hashes) on
    [env.executor_pool] with dummy-hash timing parity; transparently upgrades
    [users.password_hash] to Argon2id when [Password.needs_rehash] is [true];
    clears the [(client_ip, email)] bucket on success (charging failed attempts
    only); calls [Session.regenerate ~rotate_csrf:true session], sets
    [remember_me], and binds [Principal.t]. *)

val logout : t -> session:Camavel_http.Session.t -> unit
(** Calls [Session.invalidate session] so [Session_store.Middleware] deletes the
    server-side [sessions] row and clears the browser session cookie. *)

val request_password_reset :
  t ->
  client_ip:string ->
  email:string ->
  ( Reset_token.issued option,
    [ `Validation of Validation.Field_errors.t
    | `Rate_limited of Throttle.rate_limited ] )
  result
(** Enforces [reset_request_per_ip] and [reset_request_per_account]. Returns
    [Ok (Some issued)] when [email] matches an account or [Ok None] after a
    constant-shape dummy digest step when [email] is unknown, allowing callers
    to render a non-enumerating success response in both cases. *)

val reset_password :
  t ->
  session:Camavel_http.Session.t ->
  client_ip:string ->
  raw_token:string ->
  password:string ->
  password_confirmation:string ->
  ( unit,
    [ `Invalid_or_expired_token
    | `Validation of Validation.Field_errors.t
    | `Rate_limited of Throttle.rate_limited ] )
  result
(** Enforces [reset_consume_per_ip], validates password bounds and confirmation,
    computes the new Argon2id hash on [env.executor_pool] before opening the DB
    transaction, then atomically consumes the reset token, updates
    [users.password_hash], revokes all existing [sessions] rows for that user,
    and rotates the caller's [session] ID and CSRF secret. *)

val ensure_registered : unit -> unit
