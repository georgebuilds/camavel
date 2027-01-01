(* MIT License. Internal: the exact user ID of a provider. *)

val of_claim : (string * Yojson.Safe.t) list -> string -> string option
(** Reads a string or an integer, exactly as it is. [None] when the claim is
    missing, empty, or only whitespace. *)

val check_id_token : Token.t -> user_id:string -> (unit, string) result
(** [Ok] when the provider did not send an ID token, or when its [sub] is
    exactly [user_id] (OpenID Connect Core section 5.3.2). The token comes from
    the token endpoint, and its signature is not verified. Errors do not contain
    either value. *)
