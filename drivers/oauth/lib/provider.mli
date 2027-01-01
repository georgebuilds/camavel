(** OAuth2 and OIDC provider configuration presets for GitHub, Google, and
    generic OIDC Discovery ([/.well-known/openid-configuration]). *)

(** {1 Types and operations} *)

type kind = Github | Google | Oidc of { name : string; issuer : string }

type endpoints = {
  issuer : string option;
  authorization_endpoint : Uri.t;
  token_endpoint : Uri.t;
  jwks_uri : Uri.t option;
  userinfo_endpoint : Uri.t option;
  emails_endpoint : Uri.t option;
}

type config = {
  kind : kind;
  provider_id : string;
      (** Validated lowercase slug, e.g. ["github"], ["google"], ["okta"].
          Accounts are found by this name and the subject, so each name must
          stay with one provider. See {!Oauth_client.create}. *)
  client_id : string;
  client_secret : Camavel.Secret.t;
  redirect_uri : Uri.t;
  scopes : string list;
  endpoints : endpoints;
  require_oidc_id_token : bool;
  id_token_policy : Jwk_verify.Policy.t;
      (** Algorithms accepted for ID tokens. {!Oauth_client.create} refuses a
          [Google] or [Oidc] configuration that limits them while
          [require_oidc_id_token] is [false]. *)
  trusted_audiences : string list;
      (** Audiences, other than [client_id], that an ID token of this provider
          may name. Usually empty. A token that names any other audience is
          refused with {!Jwk_verify.Untrusted_audience}. *)
  allow_insecure_http_for_tests : bool;
      (** Default [false]; requires [https://] otherwise. *)
}

val github :
  client_id:string ->
  client_secret:Camavel.Secret.t ->
  redirect_uri:Uri.t ->
  ?scopes:string list ->
  ?endpoints:endpoints ->
  ?allow_insecure_http_for_tests:bool ->
  unit ->
  (config, string) result

val google :
  client_id:string ->
  client_secret:Camavel.Secret.t ->
  redirect_uri:Uri.t ->
  ?scopes:string list ->
  ?endpoints:endpoints ->
  ?id_token_policy:Jwk_verify.Policy.t ->
  ?trusted_audiences:string list ->
  ?allow_insecure_http_for_tests:bool ->
  unit ->
  (config, string) result
(** [id_token_policy] defaults to {!Jwk_verify.Policy.default}, and
    [trusted_audiences] to [[]]. An empty or a repeated audience is an error. *)

val oidc_discover :
  net:[> `Generic ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?https:
    (Uri.t ->
    [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t ->
    [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t) ->
  name:string ->
  issuer:string ->
  client_id:string ->
  client_secret:Camavel.Secret.t ->
  redirect_uri:Uri.t ->
  ?scopes:string list ->
  ?id_token_policy:Jwk_verify.Policy.t ->
  ?trusted_audiences:string list ->
  ?allow_insecure_http_for_tests:bool ->
  unit ->
  (config, string) result
(** Fetches [<issuer>/.well-known/openid-configuration] (bounded to 64 KiB, 10 s
    timeout) and asserts exact [discovered.issuer = issuer]. [name] cannot be
    ["google"] or ["github"], which belong to the presets. [id_token_policy]
    defaults to {!Jwk_verify.Policy.default}. The algorithms that the discovery
    document advertises do not change it. [trusted_audiences] is the same as for
    {!google}. *)

val decode_github :
  Camavel.Config.Source.t -> (config, Camavel.Config.Boot_error.t) result

(** Reads [OAUTH_GITHUB_CLIENT_ID], [OAUTH_GITHUB_CLIENT_SECRET], and
    [OAUTH_GITHUB_REDIRECT_URI]. [OAUTH_GITHUB_TRUSTED_AUDIENCES] is an error,
    because GitHub sign-in does not use ID tokens. *)

val decode_google :
  Camavel.Config.Source.t -> (config, Camavel.Config.Boot_error.t) result
(** Reads [OAUTH_GOOGLE_CLIENT_ID], [OAUTH_GOOGLE_CLIENT_SECRET],
    [OAUTH_GOOGLE_REDIRECT_URI], and optionally
    [OAUTH_GOOGLE_TRUSTED_AUDIENCES], see {!decode_trusted_audiences}. *)

val decode_trusted_audiences :
  key:string ->
  Camavel.Config.Source.t ->
  (string list, Camavel.Config.Boot_error.t) result
(** Reads a comma-separated list for {!oidc_discover} from the variable [key],
    for example [OAUTH_OKTA_TRUSTED_AUDIENCES]. Returns [[]] when the variable
    is not set. A blank value, an empty entry, or a repeated entry is an error.
*)

val pp_config : Format.formatter -> config -> unit
(** Always prints [<REDACTED>] for [client_secret]. *)
