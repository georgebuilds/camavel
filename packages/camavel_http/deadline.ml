let contains_substring ~sub s =
  let sub_len = String.length sub in
  let s_len = String.length s in
  if sub_len = 0 then true
  else if sub_len > s_len then false
  else
    let rec loop i =
      if i + sub_len > s_len then false
      else if String.sub s i sub_len = sub then true
      else loop (i + 1)
    in
    loop 0

let wants_json req =
  let is_inertia =
    match Request.header req "X-Inertia" with
    | Some v -> String.lowercase_ascii (String.trim v) = "true"
    | None -> false
  in
  let accepts_json =
    match Request.header req "Accept" with
    | Some v ->
        contains_substring ~sub:"application/json" (String.lowercase_ascii v)
    | None -> false
  in
  is_inertia || accepts_json

let default_timeout_response ~timeout_s req =
  let headers = Headers.of_list [ ("Connection", "close") ] in
  if wants_json req then
    Response.json ~headers Status.request_timeout
      (`Assoc
         [
           ("error", `String "request_timeout");
           ("deadlineSeconds", `Float timeout_s);
         ])
  else
    Response.text ~headers Status.request_timeout
      (Printf.sprintf "408 Request Timeout (deadline %.3fs exceeded)" timeout_s)

let with_deadline ~clock ~timeout_s ?(on_timeout = default_timeout_response)
    handler req =
  match Eio.Time.with_timeout clock timeout_s (fun () -> Ok (handler req)) with
  | Ok resp -> resp
  | Error `Timeout -> on_timeout ~timeout_s req
