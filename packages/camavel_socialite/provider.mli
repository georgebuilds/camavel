(** OAuth 2.0 and OIDC provider descriptors for Google, GitHub, and custom
    providers. *)

(** {1 Types} *)

type token_auth_method =
  | Form_body
      (** Sends [client_id] and [client_secret] in the
          [application/x-www-form-urlencoded] token request body (default; used
          by Google and GitHub). *)
  | Basic_auth
      (** Sends [client_id] and [client_secret] via HTTP Basic authentication
          (RFC 6749 Section 2.3.1 [client_secret_basic]) and omits
          [client_secret] from the form body. *)

type userinfo_mode =
  | Standard_oidc
      (** Fetches JSON from [userinfo_endpoint] and parses standard OpenID
          Connect claims ([sub], [email], [email_verified], [name], [picture]).
      *)
  | Github of { emails_endpoint : Uri.t option }
      (** Fetches GitHub [/user] and optionally [/user/emails] to determine the
          verified primary email address. *)
  | Custom_parser of
      (provider:string -> Yojson.Safe.t -> (User.t, string) result)
      (** Fetches JSON from [userinfo_endpoint] and delegates profile parsing to
          the supplied function. *)
  | Custom_fetcher of
      (client:Camavel_http.Client.t ->
      tokens:Token.t ->
      (User.t, string) result)
      (** Delegates the entire userinfo lookup to the supplied function using
          the configured [Camavel_http.Client.t] and exchanged [Token.t]. *)

type t

(** {1 Built-in presets and custom constructors} *)

val default_google_authorization_endpoint : Uri.t
val default_google_token_endpoint : Uri.t
val default_google_userinfo_endpoint : Uri.t
val default_github_authorization_endpoint : Uri.t
val default_github_token_endpoint : Uri.t
val default_github_userinfo_endpoint : Uri.t
val default_github_emails_endpoint : Uri.t

val google :
  client_id:string ->
  client_secret:Camavel_http.Secret.t ->
  redirect_uri:Uri.t ->
  ?scopes:string list ->
  ?extra_auth_params:(string * string) list ->
  ?authorization_endpoint:Uri.t ->
  ?token_endpoint:Uri.t ->
  ?userinfo_endpoint:Uri.t ->
  ?allow_insecure_http_for_tests:bool ->
  unit ->
  (t, string) result
(** Constructs the Google OIDC provider preset with S256 PKCE and OIDC [nonce]
    enabled and default scopes [["openid"; "email"; "profile"]]. Enforces
    [https://] on all endpoints and [redirect_uri] unless
    [allow_insecure_http_for_tests = true]. *)

val github :
  client_id:string ->
  client_secret:Camavel_http.Secret.t ->
  redirect_uri:Uri.t ->
  ?scopes:string list ->
  ?extra_auth_params:(string * string) list ->
  ?authorization_endpoint:Uri.t ->
  ?token_endpoint:Uri.t ->
  ?userinfo_endpoint:Uri.t ->
  ?emails_endpoint:Uri.t ->
  ?fetch_emails:bool ->
  ?allow_insecure_http_for_tests:bool ->
  unit ->
  (t, string) result
(** Constructs the GitHub OAuth 2.0 provider preset with S256 PKCE enabled,
    default scopes [["read:user"; "user:email"]], and verified primary email
    resolution via [/user/emails] (disable with [~fetch_emails:false]). Enforces
    [https://] on all endpoints and [redirect_uri] unless
    [allow_insecure_http_for_tests = true]. *)

val custom :
  id:string ->
  client_id:string ->
  client_secret:Camavel_http.Secret.t ->
  redirect_uri:Uri.t ->
  authorization_endpoint:Uri.t ->
  token_endpoint:Uri.t ->
  userinfo_endpoint:Uri.t ->
  ?scopes:string list ->
  ?scope_separator:string ->
  ?extra_auth_params:(string * string) list ->
  ?pkce:bool ->
  ?send_nonce:bool ->
  ?token_auth_method:token_auth_method ->
  ?userinfo_mode:userinfo_mode ->
  ?allow_insecure_http_for_tests:bool ->
  unit ->
  (t, string) result
(** Constructs a custom OAuth 2.0 / OIDC provider descriptor. [id] must be a
    lowercase slug matching [[a-z0-9][a-z0-9_-]*] (1..64 bytes), and cannot be
    ["google"] or ["github"], which belong to the presets. Defaults to
    [pkce = true], [send_nonce = false], [token_auth_method = Form_body],
    [scopes = ["openid"; "email"; "profile"]], [scope_separator = " "], and
    [userinfo_mode = Standard_oidc]. *)

(** {1 Accessors and parsers} *)

val id : t -> string
val client_id : t -> string
val client_secret : t -> Camavel_http.Secret.t
val redirect_uri : t -> Uri.t
val scopes : t -> string list
val scope_separator : t -> string
val authorization_endpoint : t -> Uri.t
val token_endpoint : t -> Uri.t
val userinfo_endpoint : t -> Uri.t
val extra_auth_params : t -> (string * string) list
val pkce : t -> bool
val send_nonce : t -> bool
val token_auth_method : t -> token_auth_method
val userinfo_mode : t -> userinfo_mode

val parse_oidc_userinfo :
  provider:string -> Yojson.Safe.t -> (User.t, string) result
(** Parses a standard OpenID Connect userinfo JSON object ([sub], which is kept
    exactly as it is, must not be repeated, and must not be empty or only
    whitespace, optional [email], strict boolean [email_verified], [name] or
    [given_name]/[family_name], [preferred_username]/[nickname], and [picture]).

    OpenID Connect requires a string for [sub]. A whole number is also accepted
    for compatibility with providers that only have a userinfo endpoint. When
    the provider also sends an ID token, {!Camavel_socialite.fetch_user} refuses
    it. *)

val parse_github_user :
  provider:string ->
  ?emails_json:Yojson.Safe.t ->
  Yojson.Safe.t ->
  (User.t, string) result
(** Parses a GitHub [/user] JSON object and optional [/user/emails] JSON array.
    Sets [email_verified = true] only when [/user/emails] contains a verified
    email record; never trusts [/user.email] as verified on its own. Keeps [id]
    exactly as it is, and refuses an empty one or one that is only whitespace.
*)

val pp : Format.formatter -> t -> unit
(** Pretty-prints provider configuration while always redacting [client_secret].
*)
