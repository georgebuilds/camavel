type t = { status : int; headers : (string * string) list; body : string }

let text ?(status = 200) ?(headers = []) body =
  {
    status;
    headers = ("Content-Type", "text/plain; charset=utf-8") :: headers;
    body;
  }

let json ?(status = 200) ?(headers = []) payload =
  {
    status;
    headers = ("Content-Type", "application/json; charset=utf-8") :: headers;
    body = Yojson.Safe.to_string payload;
  }

let status t = t.status
let headers t = t.headers
let body t = t.body
