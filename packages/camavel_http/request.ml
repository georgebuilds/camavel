type t = {
  meth : Method.t;
  raw_target : string;
  headers : Headers.t;
  body : string;
  client_addr : string;
}

let make ?(headers = []) ?(body = "") ?(client_addr = "127.0.0.1") ~meth ~target
    () =
  {
    meth;
    raw_target = target;
    headers = Headers.of_list headers;
    body;
    client_addr;
  }

let make_test ?sw:_ ?(client_addr = "127.0.0.1") ?(headers = []) ?(body = "")
    meth target =
  make ~headers ~body ~client_addr ~meth ~target ()

let meth t = t.meth
let target t = t.raw_target
let raw_target t = t.raw_target
let path t = Uri.path (Uri.of_string t.raw_target)
let query t = Uri.query (Uri.of_string t.raw_target)

let query_param t name =
  match List.assoc_opt name (query t) with Some (v :: _) -> Some v | _ -> None

let headers t = t.headers
let header t name = Headers.get t.headers name

let cookie t name =
  let cookie_headers = Headers.get_all t.headers "Cookie" in
  let parse_pairs raw =
    String.split_on_char ';' raw
    |> List.filter_map (fun part ->
        let trimmed = String.trim part in
        match String.index_opt trimmed '=' with
        | None -> None
        | Some eq ->
            let k = String.trim (String.sub trimmed 0 eq) in
            let v =
              String.trim
                (String.sub trimmed (eq + 1) (String.length trimmed - eq - 1))
            in
            Some (k, v))
  in
  List.concat_map parse_pairs cookie_headers |> List.assoc_opt name

let content_length t =
  match Headers.get t.headers "Content-Length" with
  | Some s -> Int64.of_string_opt (String.trim s)
  | None -> Some (Int64.of_int (String.length t.body))

let client_addr t = t.client_addr
let body t = t.body
