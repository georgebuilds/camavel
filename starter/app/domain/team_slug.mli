(* MIT License. Abstract team slug domain type for Starter_app. *)

type t

val parse : string -> (t, string) result
(** Enforces lowercase ASCII [[a-z0-9]+(?:-[a-z0-9]+)*] of length [2..48] and
    rejects reserved routing segments (["admin"], ["api"], ["auth"], ["_dev"]).
*)

val validate : ?field:string -> string option -> t Camavel.Validation.t
val of_shared_id : Starter_shared.Ids.Team_slug.t -> (t, string) result
val to_shared_id : t -> Starter_shared.Ids.Team_slug.t
val to_string : t -> string
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
