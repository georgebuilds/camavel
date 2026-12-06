module Field_errors = struct
  module String_map = Map.Make (String)

  type t = string list String_map.t

  let empty = String_map.empty

  let get field m =
    match String_map.find_opt field m with
    | Some errs -> errs
    | None -> []

  let for_field = get

  let first field m =
    match get field m with
    | hd :: _ -> Some hd
    | [] -> None

  let is_empty m = String_map.is_empty m

  let add field msg m =
    let existing = get field m in
    String_map.add field (existing @ [ msg ]) m

  let merge a b =
    String_map.union (fun _ xs ys -> Some (xs @ ys)) a b

  let to_assoc m = String_map.bindings m
  let all = to_assoc
end

type 'a t = ('a, Field_errors.t) result

let ok v = Ok v
let error field msg = Error (Field_errors.add field msg Field_errors.empty)

module Syntax = struct
  let ( let+ ) v f = Result.map f v

  let ( and+ ) a b =
    match a, b with
    | Ok va, Ok vb -> Ok (va, vb)
    | Error ea, Ok _ -> Error ea
    | Ok _, Error eb -> Error eb
    | Error ea, Error eb -> Error (Field_errors.merge ea eb)
end
