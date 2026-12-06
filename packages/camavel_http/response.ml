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

let redirect ?(status = Status.found) location =
  let headers = Headers.set Headers.empty "Location" location in
  { status; headers; body = Body.Empty }

let status t = t.status
let headers t = t.headers
let header t name = Headers.get t.headers name
let body t = t.body
let body_string t = Body.to_string t.body
let with_header k v t = { t with headers = Headers.set t.headers k v }
let add_header k v t = { t with headers = Headers.add t.headers k v }
let add_vary v t = { t with headers = Headers.add_vary t.headers v }
