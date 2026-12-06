module Wire = struct
  type t =
    | Null
    | Bool of bool
    | Int32 of int32
    | Int64_bigint of int64
    | String of string
    | Array of t list
    | Assoc of (string * t) list

  let rec equal a b =
    match (a, b) with
    | Null, Null -> true
    | Bool x, Bool y -> Bool.equal x y
    | Int32 x, Int32 y -> Int32.equal x y
    | Int64_bigint x, Int64_bigint y -> Int64.equal x y
    | String x, String y -> String.equal x y
    | Array xs, Array ys -> Stdlib.List.equal equal xs ys
    | Assoc xs, Assoc ys ->
        let sort =
          Stdlib.List.sort (fun (k1, _) (k2, _) -> String.compare k1 k2)
        in
        Stdlib.List.equal
          (fun (k1, v1) (k2, v2) -> String.equal k1 k2 && equal v1 v2)
          (sort xs) (sort ys)
    | _ -> false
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

let custom ~name ~ts_declaration ~fixture ~to_wire ~of_wire ~equal =
  Custom { name; ts_declaration; fixture; to_wire; of_wire; equal }

let named name inner = Named { name; inner }

let schema_name : type a. a t -> string option = function
  | Named { name; _ }
  | Object { name; _ }
  | Variant { name; _ }
  | Custom { name; _ } ->
      Some name
  | String | Bool | Int32_count | Int64_bigint | Iso_date | Rfc3339_utc | Id _
  | Option _ | Patch _ | List _ ->
      None

module Obj = struct
  let make ctor = Done ctor
  let field name codec get rest = Field { name; codec; get; rest }
  let patch_field name codec get rest = Patch_field { name; codec; get; rest }
end

let case ~tag ~fields ~inject ~project = Case { tag; fields; inject; project }

let rec uses_bigint : type a. a t -> bool = function
  | String | Bool | Int32_count | Iso_date | Rfc3339_utc | Id _ | Custom _ ->
      false
  | Int64_bigint -> true
  | Option inner -> uses_bigint inner
  | Patch inner -> uses_bigint inner
  | List inner -> uses_bigint inner
  | Named { inner; _ } -> uses_bigint inner
  | Object { fields; _ } -> obj_uses_bigint fields
  | Variant { cases; _ } -> Stdlib.List.exists case_uses_bigint cases

and obj_uses_bigint : type o c. (o, c) obj -> bool = function
  | Done _ -> false
  | Field { codec; rest; _ } -> obj_uses_bigint rest || uses_bigint codec
  | Patch_field { codec; rest; _ } -> obj_uses_bigint rest || uses_bigint codec

and case_uses_bigint : type a. a variant_case -> bool = function
  | Case { fields; _ } -> obj_uses_bigint fields
