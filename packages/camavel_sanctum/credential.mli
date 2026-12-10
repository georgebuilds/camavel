(** The typed request attribute carrying an authenticated token. *)

(** {1 Type} *)

type t = {
  token_id : string;  (** Private row key. Never appears in a token string. *)
  lookup_id : string;  (** Public handle, safe to log. *)
  principal : Camavel_http.Session.Principal.t;  (** The token owner. *)
  abilities : string list;
  expires_at : Ptime.t;
}

val equal : t -> t -> bool

val pp : Format.formatter -> t -> unit
(** Prints the lookup id and owner, never the token secret. *)

(** {1 Request attribute} *)

val get : Camavel_http.Request.t -> t option
(** [None] for a cookie request. Only the authenticating middleware sets it. *)

val principal :
  Camavel_http.Request.t -> Camavel_http.Session.Principal.t option

val abilities : Camavel_http.Request.t -> string list option
val lookup_id : Camavel_http.Request.t -> string option

(**/**)

val key : t Camavel_http.Request.Attr.key
(** Internal key used by {!module:Camavel_sanctum.Middleware}. *)

val attach : Camavel_http.Request.t -> t -> Camavel_http.Request.t
(** Internal attachment point. Applications read credentials through {!val:get};
    only the authenticating middleware attaches one. *)
