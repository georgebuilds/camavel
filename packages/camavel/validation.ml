module Field_errors = Camavel_http.Field_errors

type 'a t = ('a, Field_errors.t) result

let ok x = Ok x
let error field msg = Error (Field_errors.singleton field msg)
let of_field_errors errs = Error errs

let of_result ~field = function
  | Ok v -> Ok v
  | Error msg -> Error (Field_errors.singleton field msg)

let and_then v fn = match v with Ok x -> fn x | Error _ as e -> e

let required_string ~field ?(trim = true) raw_opt =
  match raw_opt with
  | None -> error field (Printf.sprintf "%s is required" field)
  | Some s ->
      let value = if trim then String.trim s else s in
      if value = "" then error field (Printf.sprintf "%s cannot be empty" field)
      else Ok value

let optional_string ?(trim = true) raw_opt =
  match raw_opt with
  | None -> Ok None
  | Some s ->
      let value = if trim then String.trim s else s in
      if value = "" then Ok None else Ok (Some value)

let int_range ~field ~min ~max raw =
  let trimmed = String.trim raw in
  match int_of_string_opt trimmed with
  | Some n when n >= min && n <= max -> Ok n
  | _ ->
      error field
        (Printf.sprintf "%s must be an integer between %d and %d (got %S)" field
           min max trimmed)

let float_positive ~field raw =
  let trimmed = String.trim raw in
  match float_of_string_opt trimmed with
  | Some f when Float.is_finite f && f > 0.0 -> Ok f
  | _ ->
      error field
        (Printf.sprintf "%s must be a finite positive number (got %S)" field
           trimmed)

let bool_string ~field raw =
  match String.lowercase_ascii (String.trim raw) with
  | "true" | "1" | "yes" | "on" -> Ok true
  | "false" | "0" | "no" | "off" -> Ok false
  | _ ->
      error field
        (Printf.sprintf "%s must be a boolean (true/false/1/0, got %S)" field
           (String.trim raw))

let one_of ~field choices raw =
  let norm = String.lowercase_ascii (String.trim raw) in
  match
    List.find_opt
      (fun (k, _) -> String.equal (String.lowercase_ascii k) norm)
      choices
  with
  | Some (_, v) -> Ok v
  | None ->
      let names = String.concat ", " (List.map fst choices) in
      error field
        (Printf.sprintf "%s must be one of [%s] (got %S)" field names
           (String.trim raw))

module Syntax = struct
  let ( let+ ) v f = match v with Ok x -> Ok (f x) | Error _ as e -> e

  let ( and+ ) a b =
    match (a, b) with
    | Ok x, Ok y -> Ok (x, y)
    | Error e1, Error e2 -> Error (Field_errors.merge e1 e2)
    | Error e, Ok _ | Ok _, Error e -> Error e
end

let all items =
  let rec loop acc_ok acc_err = function
    | [] ->
        if Field_errors.is_empty acc_err then Ok (List.rev acc_ok)
        else Error acc_err
    | Ok x :: rest -> loop (x :: acc_ok) acc_err rest
    | Error e :: rest -> loop acc_ok (Field_errors.merge acc_err e) rest
  in
  loop [] Field_errors.empty items
