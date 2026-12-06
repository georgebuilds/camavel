(* MIT License. Abstract normalized email domain type for Starter_app. *)

type t

val parse : string -> (t, string) result
(** Trims whitespace, ASCII-lowercases local and domain parts for case-folded
    uniqueness against [users_email_key], and validates RFC 5321/5322 web
    bounds. *)

val validate : ?field:string -> string option -> t Camavel.Validation.t
(** Default [field] is ["email"]. Composes [trimmed_non_empty] and [parse]. *)

val to_string : t -> string
val domain_part : t -> string
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Format.formatter -> t -> unit
