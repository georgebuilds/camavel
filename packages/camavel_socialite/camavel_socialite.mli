(** Optional OAuth 2.0 Authorization Code + RFC 7636 S256 PKCE client built on
    [Camavel_http.Client] and [Camavel_http.Session], with Google OIDC and
    GitHub OAuth presets plus custom provider extensibility. *)

(** {1 Submodules} *)

module Pkce = Pkce
module Token = Token
module User = User
module Provider = Provider

(** {1 Types and errors} *)

type error =
  | Provider_denied of { error : string; description : string option }
  | Missing_pending_state
  | Invalid_pending_state of string
  | Expired_pending_state
  | State_mismatch
  | Provider_mismatch of { expected : string; actual : string }
  | Missing_authorization_code
  | Token_exchange_failed of string
  | Userinfo_failed of string

val pp_error : Format.formatter -> error -> unit
val error_to_string : error -> string

type pending_state = {
  provider : string;
  state : string;
  code_verifier : Camavel_http.Secret.t option;
  nonce : string option;
  redirect_to : string option;
  created_at_s : float;
}

type authorization = {
  url : Uri.t;
  state : string;
  pkce : Pkce.t option;
  nonce : string option;
  redirect_to : string option;
}

type callback_result = {
  user : User.t;
  tokens : Token.t;
  redirect_to : string option;
  nonce : string option;
}

type t

(** {1 Defaults and utilities} *)

val default_state_ttl_s : int
(** Default pending OAuth state lifetime ([600] seconds / 10 minutes). *)

val default_session_key : string
(** Default session storage key (["_camavel_socialite.pending"]). *)

val default_user_agent : string
(** Default outbound [User-Agent] header (["Camavel-Socialite/0.4.0"]). *)

val sanitize_redirect_to : string -> string option
(** Sanitizes an intended post-login redirect target against open redirects.
    Accepts only same-origin absolute paths starting with ['/'] (rejecting
    ["//"], ["/\\"], backslashes, absolute URLs, and control characters). *)

(** {1 Client construction and OAuth 2.0 workflow} *)

val create :
  client:Camavel_http.Client.t ->
  ?now:(unit -> float) ->
  ?clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?state_ttl_s:int ->
  ?session_key:string ->
  ?user_agent:string ->
  Provider.t ->
  t
(** Creates a Socialite client bound to [provider] and outbound [client] (which
    may be a live [Camavel_http.Client.make] or deterministic
    [Camavel_http.Client.Fake.client]).

    Time is read from [?now] when provided, else [?clock] when provided, else
    [Unix.gettimeofday]. Raises [Invalid_argument] if [state_ttl_s] is outside
    [30..3600], [session_key] is empty, or [user_agent] is empty or contains
    control characters.

    Each provider ID belongs to one provider, because applications find accounts
    by it and the user ID. Raises [Invalid_argument] when an earlier call in
    this process used the same ID with another [userinfo_endpoint] or
    [token_endpoint]. The same provider can be used again. Providers on a
    loopback address over plain [http], which are only for tests, are left out
    of this check. *)

val provider : t -> Provider.t

val authorization_url :
  t ->
  session:Camavel_http.Session.t ->
  ?scopes:string list ->
  ?extra_params:(string * string) list ->
  ?redirect_to:string ->
  unit ->
  authorization
(** Generates CSPRNG [state], RFC 7636 S256 PKCE verifier/challenge (when
    enabled on the provider), and optional OIDC [nonce], persists the pending
    state into [session], and returns the authorization URL and metadata.
    Call-site [?extra_params] cannot overwrite security-critical OAuth
    parameters ([response_type], [client_id], [redirect_uri], [state],
    [code_challenge], [code_challenge_method], or [nonce]). *)

val redirect :
  t ->
  session:Camavel_http.Session.t ->
  ?scopes:string list ->
  ?extra_params:(string * string) list ->
  ?redirect_to:string ->
  unit ->
  Camavel_http.Response.t
(** Calls {!authorization_url} and returns a [302 Found] redirect response with
    [Cache-Control: no-store, private] and [Pragma: no-cache]. *)

val clear_pending : t -> session:Camavel_http.Session.t -> unit
(** Removes any pending OAuth state stored under this client's session key. *)

val verify_callback :
  t ->
  session:Camavel_http.Session.t ->
  Camavel_http.Request.t ->
  (string * pending_state, error) result
(** Atomically consumes pending state from [session] before performing any
    checks (preventing replay), checks provider [error] parameters, validates
    provider ID match, TTL window, constant-time [state] equality, PKCE verifier
    presence, and extracts the non-empty authorization [code]. *)

val exchange_code :
  t ->
  code:string ->
  ?code_verifier:Camavel_http.Secret.t ->
  unit ->
  (Token.t, error) result
(** Exchanges an authorization [code] (and optional PKCE [code_verifier]) at the
    provider's token endpoint via [Camavel_http.Client.post_form], scrubbing
    [client_secret] and [code_verifier] from all error messages.

    With [Standard_oidc], a response with an [id_token] that is not a single,
    non-empty string is [Token_exchange_failed]. A missing one is accepted. *)

val fetch_user : t -> Token.t -> (User.t, error) result
(** Fetches and normalizes the provider user profile using
    [Camavel_http.Client.get ~bearer_token:tokens.access_token], scrubbing
    [access_token] and [client_secret] from all error messages.

    With [Standard_oidc], the [sub] of the response must be exactly the [sub] of
    the ID token when the provider sent one, and both must be strings that are
    not repeated. Otherwise, or when the ID token does not have a single,
    readable string [sub], the result is [Userinfo_failed]. Without an ID token,
    [sub] can also be a whole number. The signature of the ID token is not
    verified. [Custom_parser] and [Custom_fetcher] results are not compared.

    The user ID is used exactly as the provider sends it. With [Standard_oidc]
    and [Github], one that starts or ends with whitespace causes a warning on
    the log source [camavel.socialite], without the value. *)

val handle_callback :
  t ->
  session:Camavel_http.Session.t ->
  Camavel_http.Request.t ->
  (callback_result, error) result
(** Runs {!verify_callback}, {!exchange_code}, and {!fetch_user} in sequence.
    Pending session state is always consumed before any outbound HTTP call. *)
