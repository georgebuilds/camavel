let default_timeout_response ~timeout_s req =
  let headers = Headers.of_list [ ("Connection", "close") ] in
  if Request.prefers_json req then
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
