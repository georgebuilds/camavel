(** Pure reified contract descriptor primitives for shared native, bytecode, and
    Melange schemas. Width-ambiguous bare [int] is excluded by construction. *)

(** {1 Modules and types} *)

module Wire : sig
  type t =
    | Null
    | Bool of bool
    | Int32 of int32
    | Int64_bigint of int64
    | String of string
    | Array of t list
    | Assoc of (string * t) list

  val equal : t -> t -> bool
end

type 'a t =
  | String : string t
  | Bool : bool t
  | Int32_count : Ids.Int32_count.t t
  | Int64_bigint : int64 t
  | Iso_date : string t
  | Rfc3339_utc : string t
  | Id : {
      brand : string;
      of_string : string -> ('a, string) result;
      to_string : 'a -> string;
    }
      -> 'a t
  | Option : 'a t -> 'a option t
  | Patch : 'a t -> 'a Patch.t t
  | List : 'a t -> 'a list t
  | Object : { name : string; fields : ('a, 'a) obj } -> 'a t
  | Variant : {
      name : string;
      discriminator : string;
      cases : 'a variant_case list;
    }
      -> 'a t
  | Custom : {
      name : string;
      ts_declaration : string;
      fixture : string;
      to_wire : 'a -> Wire.t;
      of_wire : Wire.t -> ('a, string) result;
      equal : 'a -> 'a -> bool;
    }
      -> 'a t
  | Named : { name : string; inner : 'a t } -> 'a t

and ('obj, 'ctor) obj =
  | Done : 'ctor -> ('obj, 'ctor) obj
  | Field : {
      name : string;
      codec : 'a t;
      get : 'obj -> 'a;
      rest : ('obj, 'a -> 'ctor) obj;
    }
      -> ('obj, 'ctor) obj
  | Patch_field : {
      name : string;
      codec : 'a t;
      get : 'obj -> 'a Patch.t;
      rest : ('obj, 'a Patch.t -> 'ctor) obj;
    }
      -> ('obj, 'ctor) obj

and 'a variant_case =
  | Case : {
      tag : string;
      fields : ('p, 'p) obj;
      inject : 'p -> 'a;
      project : 'a -> 'p option;
    }
      -> 'a variant_case

type any = Any : _ t -> any

val string : string t
val bool : bool t
val int32_count : Ids.Int32_count.t t
val int64_bigint : int64 t
val iso_date : string t
val rfc3339_utc : string t
val id : (module Ids.BRANDED_ID with type t = 'a) -> 'a t
val option : 'a t -> 'a option t
val patch : 'a t -> 'a Patch.t t
val list : 'a t -> 'a list t
val object_ : name:string -> ('a, 'a) obj -> 'a t

val variant :
  name:string -> discriminator:string -> 'a variant_case list -> 'a t

val custom :
  name:string ->
  ts_declaration:string ->
  fixture:string ->
  to_wire:('a -> Wire.t) ->
  of_wire:(Wire.t -> ('a, string) result) ->
  equal:('a -> 'a -> bool) ->
  'a t

val named : string -> 'a t -> 'a t
val schema_name : 'a t -> string option

module Obj : sig
  val make : 'ctor -> ('obj, 'ctor) obj

  val field :
    string ->
    'a t ->
    ('obj -> 'a) ->
    ('obj, 'a -> 'ctor) obj ->
    ('obj, 'ctor) obj

  val patch_field :
    string ->
    'a t ->
    ('obj -> 'a Patch.t) ->
    ('obj, 'a Patch.t -> 'ctor) obj ->
    ('obj, 'ctor) obj
end

val case :
  tag:string ->
  fields:('p, 'p) obj ->
  inject:('p -> 'a) ->
  project:('a -> 'p option) ->
  'a variant_case

val uses_bigint : _ t -> bool
(** Returns [true] when any nested field or variant case contains
    [Int64_bigint]. *)
