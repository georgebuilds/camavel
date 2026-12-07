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
      (** Validated lowercase slug, e.g. ["github"], ["google"], ["okta"]. *)
  client_id : string;
  client_secret : Camavel.Secret.t;
  redirect_uri : Uri.t;
  scopes : string list;
  endpoints : endpoints;
  require_oidc_id_token : bool;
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
  ?allow_insecure_http_for_tests:bool ->
  unit ->
  (config, string) result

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
  ?allow_insecure_http_for_tests:bool ->
  unit ->
  (config, string) result
(** Fetches [<issuer>/.well-known/openid-configuration] (bounded to 64 KiB, 10 s
    timeout) and asserts exact [discovered.issuer = issuer]. *)

val decode_github :
  Camavel.Config.Source.t -> (config, Camavel.Config.Boot_error.t) result

val decode_google :
  Camavel.Config.Source.t -> (config, Camavel.Config.Boot_error.t) result

val pp_config : Format.formatter -> config -> unit
(** Always prints [<REDACTED>] for [client_secret]. *)
