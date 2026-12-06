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

let request_prefers_json req =
  let path = Request.path req in
  let is_api =
    String.equal path "/api" || String.starts_with ~prefix:"/api/" path
  in
  let is_inertia =
    match Request.header req "X-Inertia" with
    | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
    | None -> false
  in
  let accepts_json =
    match Request.header req "Accept" with
    | Some v -> contains_ci ~sub:"application/json" v
    | None -> false
  in
  is_api || is_inertia || accepts_json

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
let with_header k v t = { t with headers = Headers.set t.headers k v }
let add_header k v t = { t with headers = Headers.add t.headers k v }
let add_vary v t = { t with headers = Headers.add_vary t.headers v }

let add_set_cookie v t =
  { t with headers = Headers.add t.headers "Set-Cookie" v }
