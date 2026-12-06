(** Branded opaque identifier functors preventing accidental mixing of entity
    IDs across server handlers, SQL queries, and Melange components. *)

(** {1 Modules and types} *)

module type BRANDED_ID = sig
  type t

  val brand : string
  val of_string : string -> (t, string) result
  val to_string : t -> string
  val equal : t -> t -> bool
  val compare : t -> t -> int
end

module Make (_ : sig
  val brand : string
end) : BRANDED_ID

module Make_string_id (_ : sig
  val brand : string
  val prefix : string option
  val max_length : int
end) : BRANDED_ID

(** Parses canonical base-10 signed 64-bit integers (rejecting leading zeros on
    non-zero numbers, whitespace, '+' prefixes, overflow outside
    [Int64.min_int .. Int64.max_int], and [n <= 0L] when
    [allow_non_positive = false]) and formats via [Int64.to_string] so URL path
    params and JSON strings round-trip without 53-bit IEEE-754 truncation. *)
module Make_int64_id (_ : sig
  val brand : string
  val allow_non_positive : bool
end) : sig
  include BRANDED_ID

  val of_int64 : int64 -> (t, string) result
  val to_int64 : t -> int64
end

module User_id : BRANDED_ID
module Post_id : BRANDED_ID
module Team_slug : BRANDED_ID
module Job_id : BRANDED_ID

module Int32_count : sig
  type t

  val zero : t
  val one : t
  val min_value : int32
  val max_value : int32
  val of_int32 : int32 -> (t, string) result
  val to_int32 : t -> int32
  val of_int : int -> (t, string) result
  val succ : t -> (t, string) result
  val equal : t -> t -> bool
  val compare : t -> t -> int
end
