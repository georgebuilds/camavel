(** Ability requirements and exact-name matching.

    This release matches ability names exactly. The registry and wildcard
    grammar ([posts:*] and the opt-in full-access wildcard) arrive with a later
    pull request; {!val:requires} already stores a {!type:requirement} so the
    route declaration does not change when they do. *)

(** {1 Requirements} *)

type requirement =
  | All of string list  (** Every named ability must be present. *)
  | Any of string list  (** At least one named ability must be present. *)

val names : requirement -> string list
(** Every ability name mentioned by a requirement, in declaration order. *)

val satisfies : abilities:string list -> requirement -> bool
(** [satisfies ~abilities requirement] is [true] only when the requirement is
    non-empty and its exact names are present. An empty [All []] or [Any []] is
    refused so a forgotten ability list cannot open a route. *)

val pp_requirement : Format.formatter -> requirement -> unit

val requirement_to_string : requirement -> string
(** Renders [All [a; b]] as [a b] and [Any [a; b]] as [a, b]. *)
