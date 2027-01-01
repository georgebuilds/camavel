(** OAuth 2.0 token response parsing with automatic [Camavel_http.Secret.t]
    redaction for bearer, refresh, and ID tokens. *)

(** {1 Types and operations} *)

type t = {
  access_token : Camavel_http.Secret.t;
  token_type : string;
  expires_in_s : int option;
  refresh_token : Camavel_http.Secret.t option;
  id_token : Camavel_http.Secret.t option;
  scope : string option;
}

val of_yojson : Yojson.Safe.t -> (t, string) result
(** Parses an OAuth 2.0 token endpoint JSON response. Detects RFC 6749 error
    objects (["error"] and optional ["error_description"]), requires a non-empty
    ["access_token"], and wraps [access_token], [refresh_token], and [id_token]
    in [Camavel_http.Secret.t].

    An [id_token] that is empty or not a string becomes [None], like a missing
    one. {!Camavel_socialite.exchange_code} refuses it for [Standard_oidc]. If
    you call this function yourself for such a provider, check it first. *)

val pp : Format.formatter -> t -> unit
(** Always prints [<REDACTED>] for [access_token], [refresh_token], and
    [id_token]. *)
