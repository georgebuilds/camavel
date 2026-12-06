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
    } -> 'a t
  | Option : 'a t -> 'a option t
  | Patch : 'a t -> 'a Patch.t t
  | List : 'a t -> 'a list t
  | Object : {
      name : string;
      fields : ('a, 'a) obj;
    } -> 'a t
  | Variant : {
      name : string;
      discriminator : string;
      cases : 'a variant_case list;
    } -> 'a t

and ('obj, 'ctor) obj =
  | Done : 'ctor -> ('obj, 'ctor) obj
  | Field : {
      name : string;
      codec : 'a t;
      get : 'obj -> 'a;
      rest : ('obj, 'a -> 'ctor) obj;
    } -> ('obj, 'ctor) obj
  | Patch_field : {
      name : string;
      codec : 'a t;
      get : 'obj -> 'a Patch.t;
      rest : ('obj, 'a Patch.t -> 'ctor) obj;
    } -> ('obj, 'ctor) obj

and 'a variant_case =
  | Case : {
      tag : string;
      fields : ('p, 'p) obj;
      inject : 'p -> 'a;
      project : 'a -> 'p option;
    } -> 'a variant_case

let string = String
let bool = Bool
let int32_count = Int32_count
let int64_bigint = Int64_bigint
let iso_date = Iso_date
let rfc3339_utc = Rfc3339_utc

let id (type a) (module M : Ids.BRANDED_ID with type t = a) =
  Id { brand = M.brand; of_string = M.of_string; to_string = M.to_string }

let option inner = Option inner
let patch inner = Patch inner
let list inner = List inner
let object_ ~name fields = Object { name; fields }
let variant ~name ~discriminator cases = Variant { name; discriminator; cases }

module Obj = struct
  let make ctor = Done ctor
  let field name codec get rest = Field { name; codec; get; rest }
  let patch_field name codec get rest = Patch_field { name; codec; get; rest }
end

let case ~tag ~fields ~inject ~project =
  Case { tag; fields; inject; project }

let rec uses_bigint : type a. a t -> bool = function
  | String | Bool | Int32_count | Iso_date | Rfc3339_utc | Id _ -> false
  | Int64_bigint -> true
  | Option inner -> uses_bigint inner
  | Patch inner -> uses_bigint inner
  | List inner -> uses_bigint inner
  | Object { fields; _ } -> obj_uses_bigint fields
  | Variant { cases; _ } -> Stdlib.List.exists case_uses_bigint cases

and obj_uses_bigint : type o c. (o, c) obj -> bool = function
  | Done _ -> false
  | Field { codec; rest; _ } -> obj_uses_bigint rest || uses_bigint codec
  | Patch_field { codec; rest; _ } -> obj_uses_bigint rest || uses_bigint codec

and case_uses_bigint : type a. a variant_case -> bool = function
  | Case { fields; _ } -> obj_uses_bigint fields
