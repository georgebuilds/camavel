(* MIT License. Internal: the exact user ID of a provider. *)

val of_oidc :
  (string * Yojson.Safe.t) list -> (string, [ `Missing | `Repeated ]) result
(** The [sub] of a UserInfo response, exactly as it is. A whole number is also
    accepted, for providers that do not follow OpenID Connect. [`Missing] also
    means empty, only whitespace, or another type. *)

val of_github : (string * Yojson.Safe.t) list -> string option
(** The [id] of a GitHub user: a whole number or a string. [None] when it is
    missing, empty, or only whitespace. *)

val check_token_response : Yojson.Safe.t -> (unit, string) result
(** An error when a token response has an [id_token] that is not a single,
    non-empty string. {!Token.of_yojson} reads such a value as absent, which
    would skip {!check_id_token}. *)

val check_id_token : Token.t -> userinfo:Yojson.Safe.t -> (unit, string) result
(** [Ok] when the provider did not send an ID token, or when [sub] is exactly
    the same string in both (OpenID Connect Core section 5.3.2). The token comes
    from the token endpoint, and its signature is not verified. Errors do not
    contain either value. *)
