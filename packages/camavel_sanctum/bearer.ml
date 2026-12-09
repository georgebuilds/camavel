(* MIT License. Strict Authorization: Bearer header parsing. *)

let max_token_bytes = 256

type error =
  [ `Repeated_header
  | `Empty_value
  | `Invalid_scheme
  | `Malformed
  | `Token_too_long ]

let pp_error fmt = function
  | `Repeated_header ->
      Format.pp_print_string fmt "Repeated Authorization header"
  | `Empty_value -> Format.pp_print_string fmt "Empty bearer token"
  | `Invalid_scheme ->
      Format.pp_print_string fmt "Authorization scheme is not Bearer"
  | `Malformed -> Format.pp_print_string fmt "Malformed Authorization header"
  | `Token_too_long -> Format.pp_print_string fmt "Bearer token is too long"

let error_to_string err = Format.asprintf "%a" pp_error err

let has_space_or_control token =
  let rec loop i =
    if i >= String.length token then false
    else
      let code = Char.code token.[i] in
      if code <= 0x20 || code = 0x7f then true else loop (i + 1)
  in
  loop 0

let parse_header_value raw =
  let len = String.length raw in
  if len < 6 then Error `Invalid_scheme
  else
    let scheme = String.sub raw 0 6 in
    if not (String.equal (String.lowercase_ascii scheme) "bearer") then
      Error `Invalid_scheme
    else if len = 6 then Error `Malformed
    else if raw.[6] <> ' ' then Error `Malformed
    else
      let rec skip_spaces i =
        if i < len && raw.[i] = ' ' then skip_spaces (i + 1) else i
      in
      let start = skip_spaces 6 in
      if start >= len then Error `Empty_value
      else
        let token = String.sub raw start (len - start) in
        if has_space_or_control token then Error `Malformed
        else if String.length token > max_token_bytes then Error `Token_too_long
        else Ok token

let of_headers headers =
  let values =
    List.filter_map
      (fun (name, value) ->
        if String.equal (String.lowercase_ascii name) "authorization" then
          Some value
        else None)
      headers
  in
  match values with
  | [] -> Ok None
  | [ value ] -> (
      match parse_header_value value with
      | Ok token -> Ok (Some token)
      | Error `Invalid_scheme -> Ok None
      | Error err -> Error err)
  | _ -> Error `Repeated_header

let of_request req =
  of_headers (Camavel_http.Request.headers req |> Camavel_http.Headers.to_list)
