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
  ?allow_insecure_http_for_tests:bool ->
  unit ->
  (config, string) result
(** [id_token_policy] defaults to {!Jwk_verify.Policy.default}. *)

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
  ?allow_insecure_http_for_tests:bool ->
  unit ->
  (config, string) result
(** Fetches [<issuer>/.well-known/openid-configuration] (bounded to 64 KiB, 10 s
    timeout) and asserts exact [discovered.issuer = issuer]. [name] cannot be
    ["google"] or ["github"], which belong to the presets. [id_token_policy]
    defaults to {!Jwk_verify.Policy.default}. The algorithms that the discovery
    document advertises do not change it. *)

val decode_github :
  Camavel.Config.Source.t -> (config, Camavel.Config.Boot_error.t) result

val decode_google :
  Camavel.Config.Source.t -> (config, Camavel.Config.Boot_error.t) result

val pp_config : Format.formatter -> config -> unit
(** Always prints [<REDACTED>] for [client_secret]. *)
