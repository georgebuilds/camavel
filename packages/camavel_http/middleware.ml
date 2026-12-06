type handler = Request.t -> Response.t
type t = handler -> handler

let identity next = next
let compose outer inner next = outer (inner next)
let pipeline mws handler = List.fold_right (fun mw acc -> mw acc) mws handler

let with_body_cap ~max_bytes next req =
  match Request.content_length req with
  | Some cl when cl > Int64.of_int max_bytes ->
      Response.content_too_large_for_request ~max_bytes req
  | _ -> (
      let capped_req = Request.with_max_body_bytes max_bytes req in
      try next capped_req
      with Request.Payload_too_large { max_bytes = limit; _ } ->
        Response.content_too_large_for_request ~max_bytes:limit req)

let with_default_headers defaults next req =
  let resp = next req in
  List.fold_left
    (fun acc (k, v) ->
      match Response.header acc k with
      | Some _ -> acc
      | None -> Response.with_header k v acc)
    resp defaults
