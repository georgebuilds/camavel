(** Map-backed validation error bag utilities bridged with
    [Camavel_shared.Field_errors.t]. *)

(** {1 Modules and types} *)

module String_map : Map.S with type key = string

type t = string list String_map.t

val empty : t
val singleton : string -> string -> t
val is_empty : t -> bool
val field_count : t -> int
val error_count : t -> int
val get : string -> t -> string list
val for_field : string -> t -> string list
val first : string -> t -> string option
val add : string -> string -> t -> t
val add_all : string -> string list -> t -> t
val merge : t -> t -> t
val prefix : string -> t -> t
val to_assoc : t -> (string * string list) list
val of_assoc : (string * string list) list -> t
val to_yojson : t -> Yojson.Safe.t
val of_yojson : Yojson.Safe.t -> (t, string) result
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
