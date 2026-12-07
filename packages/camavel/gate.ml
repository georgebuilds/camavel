(* MIT License. Pure synchronous authorization gate combinators and HTTP 403 translator. *)

type decision = Allow | Deny of string

let default_reason = "This action is unauthorized."

let normalize_reason raw =
  let trimmed = String.trim raw in
  if String.length trimmed = 0 then default_reason else trimmed

module Error = struct
  type t = { reason : string }

  let make raw = { reason = normalize_reason raw }
  let reason t = t.reason
  let equal a b = String.equal a.reason b.reason
  let pp fmt t = Format.pp_print_string fmt t.reason
end

exception Forbidden of Error.t

let () =
  Printexc.register_printer (function
    | Forbidden err ->
        Some (Printf.sprintf "Camavel.Gate.Forbidden(%S)" err.reason)
    | _ -> None)

let allow = Allow
let deny reason = Deny (normalize_reason reason)
let allow_if cond ~reason = if cond then Allow else deny reason
let deny_if cond ~reason = if cond then deny reason else Allow
let is_allowed = function Allow -> true | Deny _ -> false
let is_denied = function Allow -> false | Deny _ -> true

let rec all = function
  | [] -> Allow
  | Allow :: rest -> all rest
  | (Deny _ as d) :: _ -> d

let any ~reason decisions =
  let rec loop first_deny = function
    | [] -> ( match first_deny with Some d -> d | None -> deny reason)
    | Allow :: _ -> Allow
    | (Deny _ as d) :: rest ->
        let next_deny =
          match first_deny with Some _ -> first_deny | None -> Some d
        in
        loop next_deny rest
  in
  loop None decisions

let authorize = function
  | Allow -> Ok ()
  | Deny reason -> Error (Error.make reason)

let authorize_exn = function
  | Allow -> ()
  | Deny reason -> raise (Forbidden (Error.make reason))

let contains_ci ~sub s =
  let sub_l = String.lowercase_ascii sub in
  let s_l = String.lowercase_ascii s in
  let sub_len = String.length sub_l in
  let s_len = String.length s_l in
  if sub_len = 0 then true
  else if sub_len > s_len then false
  else
    let rec loop i =
      if i + sub_len > s_len then false
      else if String.sub s_l i sub_len = sub_l then true
      else loop (i + 1)
    in
    loop 0

let prefers_json_forbidden req =
  let path = Camavel_http.Request.path req in
  let is_api =
    String.equal path "/api" || String.starts_with ~prefix:"/api/" path
  in
  let is_inertia =
    match Camavel_http.Request.header req "X-Inertia" with
    | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
    | None -> false
  in
  let accepts_json =
    match Camavel_http.Request.header req "Accept" with
    | Some v -> contains_ci ~sub:"application/json" v
    | None -> false
  in
  is_api || (accepts_json && not is_inertia)

let to_response ?(code = "forbidden") req (err : Error.t) =
  let resp =
    if prefers_json_forbidden req then
      Camavel_http.Response.json Camavel_http.Status.forbidden
        (`Assoc
           [ ("error", `String code); ("message", `String (Error.reason err)) ])
    else
      let open Camavel_html in
      let doc =
        document
          (html
             [ lang "en" ]
             [
               head []
                 [ meta [ charset "utf-8" ]; title [] [ text "403 Forbidden" ] ];
               body []
                 [
                   main []
                     [
                       h1 [] [ text "403 Forbidden" ];
                       p [] [ text (Error.reason err) ];
                     ];
                 ];
             ])
      in
      Camavel_http.Response.html Camavel_http.Status.forbidden doc
      |> Camavel_http.Response.add_vary "X-Inertia"
  in
  Camavel_http.Response.with_header "Cache-Control" "no-store, private" resp

let to_realtime_decision = function
  | Allow -> `Allow
  | Deny reason -> `Deny (normalize_reason reason)

let authorize_channel policy ~principal ~channel ~request =
  to_realtime_decision (policy ~principal ~channel ~request)

let equal_decision a b =
  match (a, b) with
  | Allow, Allow -> true
  | Deny r1, Deny r2 -> String.equal r1 r2
  | _ -> false

let pp_decision fmt = function
  | Allow -> Format.pp_print_string fmt "Allow"
  | Deny r -> Format.fprintf fmt "Deny(%S)" r
