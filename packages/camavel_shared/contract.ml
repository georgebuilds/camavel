type 'a t =
  | String : string t
  | Bool : bool t
  | Int32_count : Ids.Int32_count.t t
  | Named : { name : string; inner : 'a t } -> 'a t

let string = String
let bool = Bool
let int32_count = Int32_count
let named name inner = Named { name; inner }

let schema_name : type a. a t -> string option = function
  | Named { name; _ } -> Some name
  | String | Bool | Int32_count -> None
