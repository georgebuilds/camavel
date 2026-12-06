module type BRANDED_ID = sig
  type t

  val brand : string
  val of_string : string -> (t, string) result
  val to_string : t -> string
  val equal : t -> t -> bool
  val compare : t -> t -> int
end

let is_valid_id_token ~max_length s =
  let len = String.length s in
  if len = 0 || len > max_length then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      let ch = String.unsafe_get s i in
      let code = Char.code ch in
      if code <= 0x20 || code >= 0x7f || ch = '/' then ok := false
    done;
    !ok

module Make_string_id (Spec : sig
  val brand : string
  val prefix : string option
  val max_length : int
end) : BRANDED_ID = struct
  type t = string

  let brand = Spec.brand

  let of_string raw =
    if not (is_valid_id_token ~max_length:Spec.max_length raw) then
      Error
        (Printf.sprintf
           "Invalid %s: expected 1..%d printable ASCII characters without \
            whitespace or '/'"
           brand Spec.max_length)
    else
      match Spec.prefix with
      | None -> Ok raw
      | Some prefix ->
          if
            String.starts_with ~prefix raw
            && String.length raw > String.length prefix
          then Ok raw
          else
            Error
              (Printf.sprintf "Invalid %s: expected prefix '%s'" brand prefix)

  let to_string t = t
  let equal = String.equal
  let compare = String.compare
end

module Make (Spec : sig
  val brand : string
end) : BRANDED_ID = Make_string_id (struct
  let brand = Spec.brand
  let prefix = None
  let max_length = 128
end)

module User_id = Make (struct
  let brand = "UserId"
end)

module Post_id = Make (struct
  let brand = "PostId"
end)

module Team_slug : BRANDED_ID = struct
  type t = string

  let brand = "TeamSlug"

  let is_slug_char = function
    | 'a' .. 'z' | '0' .. '9' | '-' -> true
    | _ -> false

  let of_string raw =
    let len = String.length raw in
    if len = 0 || len > 64 then
      Error
        "Invalid TeamSlug: expected 1..64 lowercase alphanumeric or hyphen \
         characters"
    else if raw.[0] = '-' || raw.[len - 1] = '-' then
      Error "Invalid TeamSlug: slug cannot start or end with a hyphen"
    else
      let ok = ref true in
      for i = 0 to len - 1 do
        if not (is_slug_char raw.[i]) then ok := false
      done;
      if !ok then Ok raw
      else Error "Invalid TeamSlug: expected lowercase a-z, 0-9, and '-'"

  let to_string t = t
  let equal = String.equal
  let compare = String.compare
end

module Job_id = Make (struct
  let brand = "JobId"
end)

module Int32_count = struct
  type t = int32

  let zero = 0l
  let one = 1l
  let min_value = Int32.min_int
  let max_value = Int32.max_int
  let of_int32 n = Ok n
  let to_int32 t = t

  let of_int n =
    let i32 = Int32.of_int n in
    if Int32.to_int i32 = n then Ok i32
    else Error "Int32_count out of 32-bit signed range"

  let succ t =
    if Int32.equal t Int32.max_int then Error "Int32_count overflow"
    else Ok (Int32.succ t)

  let equal = Int32.equal
  let compare = Int32.compare
end
