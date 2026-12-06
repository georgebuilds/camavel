module type BRANDED_ID = sig
  type t

  val brand : string
  val of_string : string -> (t, string) result
  val to_string : t -> string
  val equal : t -> t -> bool
  val compare : t -> t -> int
end

let is_printable_ascii_token s =
  let len = String.length s in
  if len = 0 || len > 128 then
    false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      let code = Char.code (String.unsafe_get s i) in
      if code <= 0x20 || code >= 0x7f then
        ok := false
    done;
    !ok

module Make_id (Spec : sig
  val brand : string
end) : BRANDED_ID = struct
  type t = string

  let brand = Spec.brand

  let of_string raw =
    let trimmed = String.trim raw in
    if is_printable_ascii_token trimmed then
      Ok trimmed
    else
      Error ("Invalid " ^ brand ^ ": expected 1..128 non-whitespace ASCII characters")

  let to_string t = t
  let equal = String.equal
  let compare = String.compare
end

module User_id = Make_id (struct
  let brand = "UserId"
end)

module Post_id = Make_id (struct
  let brand = "PostId"
end)

module Team_slug = struct
  type t = string

  let brand = "TeamSlug"

  let is_slug_char = function
    | 'a' .. 'z' | '0' .. '9' | '-' -> true
    | _ -> false

  let of_string raw =
    let len = String.length raw in
    if len = 0 || len > 64 then
      Error "Invalid TeamSlug: expected 1..64 lowercase alphanumeric or hyphen characters"
    else if raw.[0] = '-' || raw.[len - 1] = '-' then
      Error "Invalid TeamSlug: slug cannot start or end with a hyphen"
    else
      let ok = ref true in
      for i = 0 to len - 1 do
        if not (is_slug_char raw.[i]) then
          ok := false
      done;
      if !ok then
        Ok raw
      else
        Error "Invalid TeamSlug: expected lowercase a-z, 0-9, and '-'"

  let to_string t = t
  let equal = String.equal
  let compare = String.compare
end

module Job_id = Make_id (struct
  let brand = "JobId"
end)

module Int32_count = struct
  type t = int32

  let zero = 0l
  let min_value = Int32.min_int
  let max_value = Int32.max_int
  let of_int32 n = Ok n
  let to_int32 t = t
  let equal = Int32.equal
  let compare = Int32.compare
end
