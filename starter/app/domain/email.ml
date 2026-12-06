(* MIT License. Abstract normalized email domain type for Starter_app. *)

module V = Camavel.Validation

type t = string

let parse raw =
  match V.email ~field:"email" raw with
  | Ok normalized -> Ok normalized
  | Error errs -> (
      match V.Field_errors.first "email" errs with
      | Some msg -> Error msg
      | None -> Error "Enter a valid email address.")

let validate ?(field = "email") raw_opt =
  V.and_then (V.trimmed_non_empty ~field ~message:"Email is required." raw_opt)
    (fun s -> V.of_result ~field (parse s))

let to_string t = t

let domain_part t =
  match String.index_opt t '@' with
  | Some idx -> String.sub t (idx + 1) (String.length t - idx - 1)
  | None -> ""

let equal = String.equal
let compare = String.compare
let pp fmt t = Format.pp_print_string fmt t
