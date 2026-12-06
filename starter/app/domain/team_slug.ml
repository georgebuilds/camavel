(* MIT License. Abstract team slug domain type for Starter_app. *)

module V = Camavel.Validation

type t = string

let reserved_segments = [ "admin"; "api"; "auth"; "_dev" ]

let parse raw =
  match
    V.slug ~field:"team_slug" ~max_len:48
      ~message:
        "Team slug must use lowercase letters, digits, and single hyphens \
         (2..48 characters)."
      raw
  with
  | Error errs -> (
      match V.Field_errors.first "team_slug" errs with
      | Some msg -> Error msg
      | None -> Error "Invalid team slug.")
  | Ok s ->
      if String.length s < 2 then
        Error "Team slug must be at least 2 characters."
      else if List.mem s reserved_segments then
        Error (Printf.sprintf "Team slug %S is reserved." s)
      else Ok s

let validate ?(field = "team_slug") raw_opt =
  V.and_then
    (V.trimmed_non_empty ~field ~message:"Team slug is required." raw_opt)
    (fun s -> V.of_result ~field (parse s))

let of_shared_id id = parse (Starter_shared.Ids.Team_slug.to_string id)

let to_shared_id t =
  match Starter_shared.Ids.Team_slug.of_string t with
  | Ok id -> id
  | Error msg -> failwith ("Starter_app.Domain.Team_slug.to_shared_id: " ^ msg)

let to_string t = t
let equal = String.equal
let pp fmt t = Format.pp_print_string fmt t
