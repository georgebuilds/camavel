(** Direct [Js.Json.t] encoder and decoder interpreting
    [Camavel_shared.Contract.t] schemas without generated glue code. *)

(** {1 Types and operations} *)

type decode_error = { path : string list; message : string }

val format_errors : decode_error list -> string
(** Formats non-empty [decode_error list] deterministically as
    ["field.sub: msg; other: msg"] (using ["<root>"] when [path = []]). *)

val wire_to_json : Camavel_shared.Contract.Wire.t -> Js.Json.t

val wire_of_json : Js.Json.t -> (Camavel_shared.Contract.Wire.t, string) result
(** Converts [Js.Json.t] (including Inertia-revived JS [bigint] values as
    [Wire.Int64_bigint] and safe signed 32-bit integer numbers as [Wire.Int32])
    into [Contract.Wire.t], rejecting non-integer floats and out-of-range
    numbers. *)

val encode : 'a Camavel_shared.Contract.t -> 'a -> Js.Json.t
(** Encodes ['a] according to its reified [Contract.t] descriptor:
    - [Int32_count] -> [Js.Json.number (Int32.to_float ...)]
    - [Int64_bigint] -> [{"$bigint": "<Int64.to_string n>"}]
    - [Id] -> [Js.Json.string (to_string id)] (preserving full 64-bit string
      IDs)
    - [Option None] -> [Js.Json.null]; [Option (Some v)] -> [encode inner v]
    - [Obj.patch_field]: [Patch.Keep] omits the key from the JS object;
      [Patch.Clear] sets the key to [Js.Json.null]; [Patch.Set v] sets
      [encode codec v]
    - [Variant]: emits [{ [discriminator]: tag, ...case_fields }]. *)

val decode_detailed :
  'a Camavel_shared.Contract.t -> Js.Json.t -> ('a, decode_error list) result
(** Applicatively decodes [Js.Json.t], accumulating all field and list-element
    errors in one pass:
    - [Int32_count] requires [Number.isInteger(n)] within signed 32-bit bounds.
    - [Int64_bigint] accepts (1) a native JS [bigint] revived by Inertia v3
      [bigIntegers: true], (2) [{"$bigint": "<decimal>"}], or (3) a canonical
      decimal [JSONString "<decimal>"], rejecting bare JS numbers.
    - [Iso_date] and [Rfc3339_utc] enforce exact Gregorian calendar bounds
      (including leap-year rules) and trailing ['Z'] UTC offsets in pure Stdlib.
    - [Obj.field] treats missing or [undefined] keys as [None] when [codec] is
      [Option _], and returns ["Missing required field"] otherwise.
    - [Obj.patch_field] decodes absent or [undefined] keys as [Patch.Keep],
      [null] as [Patch.Clear], and non-null values as [Patch.Set v]. *)

val decode : 'a Camavel_shared.Contract.t -> Js.Json.t -> ('a, string) result
(** Calls [decode_detailed] and maps any error list through [format_errors]. *)
