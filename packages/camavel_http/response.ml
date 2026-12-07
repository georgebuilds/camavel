type t = { status : Status.t; headers : Headers.t; body : Body.t }

let make ?(headers = Headers.empty) status body = { status; headers; body }
let empty ?(headers = Headers.empty) status = { status; headers; body = Empty }

let text ?(headers = Headers.empty) status s =
  let headers =
    Headers.set headers "Content-Type" "text/plain; charset=utf-8"
  in
  { status; headers; body = Body.String s }

let html ?(headers = Headers.empty) status s =
  let headers = Headers.set headers "Content-Type" "text/html; charset=utf-8" in
  { status; headers; body = Body.String s }

let json ?(headers = Headers.empty) status payload =
  let headers =
    Headers.set headers "Content-Type" "application/json; charset=utf-8"
  in
  { status; headers; body = Body.String (Yojson.Safe.to_string payload) }

let stream ?(headers = Headers.empty) ?length status write =
  { status; headers; body = Body.Stream { length; write } }

let redirect ?(status = Status.found) location =
  let headers = Headers.set Headers.empty "Location" location in
  { status; headers; body = Body.Empty }

let content_too_large ?max_bytes () =
  let msg =
    match max_bytes with
    | Some limit ->
        Printf.sprintf "413 Content Too Large (limit %d bytes)" limit
    | None -> "413 Content Too Large"
  in
  let headers =
    Headers.of_list
      [
        ("Content-Type", "text/plain; charset=utf-8");
        ("Connection", "close");
        ("Cache-Control", "no-store, private");
      ]
  in
  { status = Status.content_too_large; headers; body = Body.String msg }

let request_prefers_json = Request.prefers_json

let content_too_large_for_request ?max_bytes req =
  if request_prefers_json req then
    let fields =
      ("error", `String "payload_too_large")
      ::
      (match max_bytes with
      | Some limit -> [ ("maxBytes", `Int limit) ]
      | None -> [])
    in
    json Status.content_too_large (`Assoc fields) |> fun r ->
    {
      r with
      headers =
        ( r.headers |> fun h ->
          Headers.set h "Connection" "close" |> fun h ->
          Headers.set h "Cache-Control" "no-store, private" );
    }
  else content_too_large ?max_bytes ()

let status t = t.status
let headers t = t.headers
let header t name = Headers.get t.headers name
let body t = t.body
let body_string t = Body.to_string t.body

type upgrade_handler =
  sw:Eio.Switch.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  stop:unit Eio.Promise.t ->
  input:Eio.Buf_read.t ->
  output:Eio.Buf_write.t ->
  unit

module Upgrade_ephemeron = Ephemeron.K1.Make (struct
  type nonrec t = t

  let equal = ( == )
  let hash r = Hashtbl.hash r.status
end)

let upgrade_mu = Stdlib.Mutex.create ()

let upgrade_table : upgrade_handler Upgrade_ephemeron.t =
  Upgrade_ephemeron.create 16

let attach_upgrade resp handler =
  Stdlib.Mutex.protect upgrade_mu (fun () ->
      Upgrade_ephemeron.replace upgrade_table resp handler);
  resp

let find_upgrade resp =
  Stdlib.Mutex.protect upgrade_mu (fun () ->
      Upgrade_ephemeron.find_opt upgrade_table resp)

let propagate_upgrade ~from ~to_ =
  match find_upgrade from with None -> to_ | Some h -> attach_upgrade to_ h

let upgrade ~headers handler =
  let resp =
    { status = Status.switching_protocols; headers; body = Body.Empty }
  in
  attach_upgrade resp handler

let has_upgrade resp = Option.is_some (find_upgrade resp)

module Internal = struct
  let take_upgrade resp =
    Stdlib.Mutex.protect upgrade_mu (fun () ->
        match Upgrade_ephemeron.find_opt upgrade_table resp with
        | None -> None
        | Some h ->
            Upgrade_ephemeron.remove upgrade_table resp;
            Some h)
end

let with_header k v t =
  let next = { t with headers = Headers.set t.headers k v } in
  propagate_upgrade ~from:t ~to_:next

let add_header k v t =
  let next = { t with headers = Headers.add t.headers k v } in
  propagate_upgrade ~from:t ~to_:next

let add_vary v t =
  let next = { t with headers = Headers.add_vary t.headers v } in
  propagate_upgrade ~from:t ~to_:next

let add_set_cookie v t =
  let next = { t with headers = Headers.add t.headers "Set-Cookie" v } in
  propagate_upgrade ~from:t ~to_:next
