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

let is_canonical_int64_string s =
  let len = String.length s in
  if len = 0 then false
  else if String.equal s "0" then true
  else
    let start = if s.[0] = '-' then if len >= 2 then 1 else -1 else 0 in
    if start < 0 then false
    else
      let first = s.[start] in
      if first < '1' || first > '9' then false
      else
        let ok = ref true in
        for i = start + 1 to len - 1 do
          let ch = String.unsafe_get s i in
          if ch < '0' || ch > '9' then ok := false
        done;
        !ok

module Make_int64_id (Spec : sig
  val brand : string
  val allow_non_positive : bool
end) =
struct
  type t = int64

  let brand = Spec.brand

  let of_int64 n =
    if (not Spec.allow_non_positive) && Int64.compare n 0L <= 0 then
      Error
        (Printf.sprintf "Invalid %s: expected positive 64-bit integer" brand)
    else Ok n

  let of_string raw =
    if not (is_canonical_int64_string raw) then
      Error
        (Printf.sprintf "Invalid %s: expected canonical base-10 64-bit integer"
           brand)
    else
      match Int64.of_string_opt raw with
      | Some n when String.equal (Int64.to_string n) raw -> of_int64 n
      | _ ->
          Error
            (Printf.sprintf "Invalid %s: 64-bit integer out of signed range"
               brand)

  let to_int64 t = t
  let to_string t = Int64.to_string t
  let equal = Int64.equal
  let compare = Int64.compare
end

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
