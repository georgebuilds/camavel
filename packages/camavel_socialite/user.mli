(** Normalized social user identity returned by OAuth 2.0 and OIDC providers. *)

(** {1 Types and operations} *)

type t = {
  provider : string;
  provider_user_id : string;
  email : string option;
  email_verified : bool;
  name : string option;
  nickname : string option;
  avatar_url : string option;
  raw : Yojson.Safe.t;
}

val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
