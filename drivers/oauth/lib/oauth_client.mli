(** Pure-OCaml Eio OAuth2 Authorization Code + PKCE S256 client with single-use
    session-bound CSRF state/nonce verification and cached JWKS rotation. *)

(** {1 Types and operations} *)

type mode = Login | Link_existing_account

type token_set = {
  access_token : Camavel.Secret.t;
  token_type : string;
  expires_in_s : int option;
  refresh_token : Camavel.Secret.t option;
  id_token : Camavel.Secret.t option;
  scope : string option;
}

type profile = {
  provider : string;
  provider_user_id : string;
  email : string option;
  email_verified : bool;
  display_name : string option;
  avatar_url : string option;
  tokens : token_set;
}

type error =
  | Provider_denied of { error : string; description : string option }
  | Missing_pending_state
  | Expired_pending_state
  | State_mismatch
  | Provider_mismatch
  | Missing_authorization_code
  | Token_exchange_failed of string
  | Id_token_verification_failed of Jwk_verify.verify_error
  | Userinfo_failed of string

val pp_token_set : Format.formatter -> token_set -> unit
val pp_profile : Format.formatter -> profile -> unit
val pp_error : Format.formatter -> error -> unit

type t

val create :
  net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?https:
    (Uri.t ->
    [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t ->
    [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t) ->
  ?state_ttl_s:int ->
  ?external_verifiers:Jwk_verify.External_verifier.t list ->
  Provider.config ->
  t
(** Keep one client for each provider, because it holds the key cache. Raises
    [Invalid_argument] when [state_ttl_s] is not between 30 and 3600, or when a
    [Google] or [Oidc] configuration sets [require_oidc_id_token] to [false] and
    has an [id_token_policy] other than the default, which would be ignored.

    Also raises [Invalid_argument] when [trusted_audiences] has an empty or a
    repeated entry, or is not empty while [require_oidc_id_token] is [false].

    Each [provider_id] belongs to one provider, because accounts are found by it
    and the subject. Raises [Invalid_argument] when an earlier call in this
    process used the same [provider_id] with another issuer (or another
    [userinfo_endpoint] or [token_endpoint], when the configuration does not use
    ID tokens), or when the configuration of another provider uses ["google"] or
    ["github"]. The same provider can be used again. The first check leaves out
    a provider on a loopback address over plain HTTP, which needs
    [allow_insecure_http_for_tests].

    [external_verifiers] (default [[]]) connects ML-DSA implementations that the
    application supplies, see {!Jwk_verify.External_verifier}. A verifier is
    ignored when [id_token_policy] does not list its algorithm. Raises
    [Invalid_argument] when the configuration requires an ID token and the
    policy lists an ML-DSA algorithm that does not have exactly one verifier. *)

val begin_authorization :
  t ->
  session:Camavel_http.Session.t ->
  ?mode:mode ->
  ?redirect_to:string ->
  unit ->
  Camavel_http.Response.t
(** Persists single-use PKCE S256 verifier, [state], [nonce], [provider_id],
    [mode], sanitized [redirect_to], and timestamp into [session], returning
    [302 Found] with [Cache-Control: no-store, private]. *)

val complete_callback :
  t ->
  session:Camavel_http.Session.t ->
  Camavel_http.Request.t ->
  (profile * mode * string option, error) result
(** Atomically removes pending state from [session] BEFORE calling the token
    endpoint (preventing replay), checks TTL and [Eqaf.equal state], exchanges
    [code] + [code_verifier], validates JWKS ID token (Google/OIDC presets) or
    fetches GitHub user + verified primary email, and returns normalized
    [profile].

    When [require_oidc_id_token] is [false], it does {e not} verify an ID token,
    whatever the [kind] of the configuration. It then reads the profile from
    [userinfo_endpoint] in the format of GitHub's [/user] response. The presets
    for Google and OIDC set the field to [true].

    [provider_user_id] is the [sub] of the ID token, or the [id] of the
    response, exactly as the provider sends it. An empty one, or one that is
    only whitespace, is refused. One that starts or ends with whitespace is
    logged as the warning [oauth.subject_outer_whitespace], without the value.

    The provider's keys are cached for 5 minutes. A token with a new key ID
    requests them again, at most once in 30 seconds for each client, so sign-in
    can fail for about that long when a provider signs with a key before it
    publishes it. An algorithm that the policy does not allow is refused without
    a request.

    Both times are measured with the monotonic clock and the wall clock, and the
    clock that shows more elapsed time decides. Time during which the host is
    suspended therefore counts, and setting the wall clock back does not extend
    them. Setting it forward can cause an earlier request. One case remains: on
    Linux, the time of a suspend does not count when the wall clock is also set
    back by a similar or larger amount.

    When the callback is cancelled during a key request, the request still
    finishes, and its result is kept for other callbacks. Each HTTP request has
    a 10-second timer, which is not a hard limit: it stops the request through
    cooperative cancellation, and a DNS lookup cannot be interrupted. A slow
    lookup can hold the callback, or the shutdown of the server, for longer. *)

(** {1 Test seams}

    Not part of the stable public API. *)
module For_tests : sig
  val with_monotonic_clock : (unit -> Mtime.t) -> t -> t
  (** Replaces the monotonic clock that measures the age of the key cache and
      the time between key requests. *)
end
