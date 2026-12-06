type t = {
  meth : Method.t;
  target : string;
  headers : (string * string) list;
  body : string;
}

let make ?(headers = []) ?(body = "") ~meth ~target () =
  { meth; target; headers; body }

let meth t = t.meth
let target t = t.target
let headers t = t.headers
let body t = t.body
