(** Single-pass applicative validation combinators accumulating all field errors
    into [Camavel_http.Field_errors.t]. *)

module Field_errors = Camavel_http.Field_errors

type 'a t = ('a, Field_errors.t) result

val ok : 'a -> 'a t
val error : string -> string -> _ t
val of_field_errors : Field_errors.t -> _ t
val of_result : field:string -> ('a, string) result -> 'a t
val map : ('a -> 'b) -> 'a t -> 'b t
val both : 'a t -> 'b t -> ('a * 'b) t
val and_then : 'a t -> ('a -> 'b t) -> 'b t

(** {1 UTF-8 inspection and composable field validators} *)

val utf8_char_count : string -> (int, [ `Invalid_utf8 ]) result
(** Counts Unicode scalar values using [Stdlib.String.get_utf_8_uchar] without
    external dependencies. Returns [Error `Invalid_utf8] if any byte sequence is
    not valid UTF-8. *)

val required : field:string -> ?message:string -> 'a option -> 'a t
(** Returns [Error] with [message] (default ["<Field> is required."]) when
    [None]. *)

val trimmed_non_empty :
  field:string -> ?message:string -> string option -> string t
(** Validates UTF-8 encoding, trims leading and trailing ASCII/Unicode
    whitespace, and requires at least 1 character. *)

val required_string : field:string -> ?trim:bool -> string option -> string t
val optional_string : ?trim:bool -> string option -> string option t
val min_chars : field:string -> min:int -> ?message:string -> string -> string t

val max_chars : field:string -> max:int -> ?message:string -> string -> string t
(** Enforces [utf8_char_count s <= max], matching PostgreSQL [length()] and
    SQLite [length()] character semantics. *)

val byte_bounds :
  field:string ->
  min_bytes:int ->
  max_bytes:int ->
  ?message:string ->
  string ->
  string t

val email : field:string -> ?message:string -> string -> string t
(** Trims and ASCII-lowercases an email address, enforcing RFC 5321/5322
    practical web bounds: total length 3..254 bytes, local part 1..64 bytes
    without leading, trailing, or consecutive dots or whitespace/control bytes,
    exactly one ['@'], and a multi-label domain whose labels are 1..63 [a-z0-9-]
    characters without leading or trailing hyphens. *)

val slug : field:string -> ?max_len:int -> ?message:string -> string -> string t
(** Trims input and enforces lowercase ASCII [[a-z0-9]+(?:-[a-z0-9]+)*] with
    length [1..max_len] (default [80]). *)

val one_of :
  field:string -> ?message:string -> (string * 'a) list -> string -> 'a t

val int_range : field:string -> min:int -> max:int -> string -> int t
val int32_positive : field:string -> string -> Camavel_shared.Id.Int32_count.t t
val float_positive : field:string -> string -> float t
val bool_string : field:string -> string -> bool t

val confirmed :
  field:string ->
  confirmation_field:string ->
  ?message:string ->
  string ->
  string option ->
  string t
(** Compares [value] against [confirmation_opt] using [Eqaf.equal] when lengths
    match, attaching any mismatch error to [confirmation_field]. *)

val optional : ('raw -> 'a t) -> 'raw option -> 'a option t

val optional_trimmed :
  field:string ->
  (field:string -> string -> 'a t) ->
  string option ->
  'a option t
(** Maps [None] or whitespace-only [Some "   "] to [Ok None], and runs the inner
    validator on non-empty trimmed strings. *)

val patch_field :
  field:string ->
  parse:(string -> ('a, string) result) ->
  string Camavel_shared.Patch.t ->
  'a Camavel_shared.Patch.t t
(** Validates a 3-state nullable patch: [Keep -> Ok Keep], [Clear -> Ok Clear],
    and [Set raw -> parse raw] mapped into [Field_errors] on [field]. *)

val patch_required_field :
  field:string ->
  ?clear_message:string ->
  parse:(string -> ('a, string) result) ->
  string Camavel_shared.Patch.t ->
  'a Camavel_shared.Patch.t t
(** Validates a 3-state non-nullable patch: [Keep -> Ok Keep], [Clear -> Error]
    with [clear_message] (default
    ["<Field> is required and cannot be cleared."]), and [Set raw -> parse raw].
*)

val nested : prefix:string -> 'a t -> 'a t
(** Prefixes every error key in [t] with [prefix ^ "."]. *)

val all : 'a t list -> 'a list t

val all_indexed : prefix:string -> ('raw -> 'a t) -> 'raw list -> 'a list t
(** Validates every element in one pass, prefixing element [i] errors with
    [Printf.sprintf "%s.%d" prefix i]. *)

(** {1 Database unique-constraint race translation} *)

type unique_rule = {
  constraint_ : string;
  sqlite_columns : string list;
  field : string;
  message : string;
}

val on_unique_field :
  ?sqlite_columns:string list ->
  constraint_:string ->
  field:string ->
  message:string ->
  (unit -> ('a, Field_errors.t) result) ->
  ('a, Field_errors.t) result

val savepoint_on_unique_field :
  Camavel_db.Tx.t ->
  ?sqlite_columns:string list ->
  constraint_:string ->
  field:string ->
  message:string ->
  (Camavel_db.Tx.t -> ('a, Field_errors.t) result) ->
  ('a, Field_errors.t) result
(** Executes the callback inside [Camavel_db.Tx.savepoint_on_unique] so a unique
    violation on PostgreSQL ([constraint_]) or SQLite 3 ([sqlite_columns]) rolls
    back only the inner savepoint without poisoning the enclosing transaction
    with SQLSTATE [25P02], returning
    [Error (Field_errors.singleton field message)]. *)

val savepoint_on_unique_rules :
  Camavel_db.Tx.t ->
  unique_rule list ->
  (Camavel_db.Tx.t -> ('a, Field_errors.t) result) ->
  ('a, Field_errors.t) result

module Syntax : sig
  val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t
  val ( and+ ) : 'a t -> 'b t -> ('a * 'b) t
end
