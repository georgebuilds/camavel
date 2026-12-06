(* MIT License. In-process Eio Resend and Postmark transactional mail mock server. *)

module Http_mail_driver = Camavel_driver_smtp.Http_mail_driver

type captured_api_call = {
  http_method : string;
  path : string;
  headers : (string * string) list;
  json_body : Yojson.Safe.t;
}

type fault = { status : int; body_json : Yojson.Safe.t }

type t = {
  port : int;
  expected_provider : Http_mail_driver.provider;
  expected_token : string;
  mutex : Mutex.t;
  mutable calls_rev : captured_api_call list;
  mutable next_fault : fault option;
  mutable seq : int;
}

let with_lock t f =
  Mutex.lock t.mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.mutex) f

let respond_json ~status body_json =
  let headers =
    Http.Header.of_list
      [ ("content-type", "application/json"); ("connection", "close") ]
  in
  Cohttp_eio.Server.respond_string ~headers ~status
    ~body:(Yojson.Safe.to_string body_json)
    ()

let handle_request t _conn req body =
  let http_method = Http.Method.to_string (Http.Request.meth req) in
  let path = Http.Request.resource req in
  let req_headers_h = Http.Request.headers req in
  let headers = Http.Header.to_list req_headers_h in
  let raw_body =
    try Eio.Buf_read.(parse_exn take_all) body ~max_size:1_048_576
    with _ -> ""
  in
  let json_body = try Yojson.Safe.from_string raw_body with _ -> `Null in
  with_lock t (fun () ->
      t.calls_rev <- { http_method; path; headers; json_body } :: t.calls_rev);
  let fault =
    with_lock t (fun () ->
        let f = t.next_fault in
        t.next_fault <- None;
        f)
  in
  match fault with
  | Some f -> respond_json ~status:(Http.Status.of_int f.status) f.body_json
  | None -> (
      let expected_path, auth_ok =
        match t.expected_provider with
        | Http_mail_driver.Resend ->
            let got = Http.Header.get req_headers_h "authorization" in
            let ok =
              match got with
              | Some v -> Eqaf.equal v ("Bearer " ^ t.expected_token)
              | None -> false
            in
            ("/emails", ok)
        | Http_mail_driver.Postmark ->
            let got = Http.Header.get req_headers_h "x-postmark-server-token" in
            let ok =
              match got with
              | Some v -> Eqaf.equal v t.expected_token
              | None -> false
            in
            ("/email", ok)
      in
      if not auth_ok then
        respond_json ~status:`Unauthorized
          (`Assoc [ ("message", `String "Invalid API token") ])
      else if not (String.equal path expected_path) then
        respond_json ~status:`Not_found
          (`Assoc [ ("message", `String ("Unexpected path: " ^ path)) ])
      else
        let n =
          with_lock t (fun () ->
              t.seq <- t.seq + 1;
              t.seq)
        in
        match t.expected_provider with
        | Http_mail_driver.Resend ->
            respond_json ~status:`OK
              (`Assoc [ ("id", `String (Printf.sprintf "re_mock_%04d" n)) ])
        | Http_mail_driver.Postmark ->
            respond_json ~status:`OK
              (`Assoc
                 [
                   ("ErrorCode", `Int 0);
                   ("MessageID", `String (Printf.sprintf "pm_mock_%04d" n));
                   ("Message", `String "OK");
                 ]))

let with_server ~sw ~net ~expected_provider ~expected_token fn =
  let _ = sw in
  Eio.Switch.run @@ fun server_sw ->
  let socket =
    Eio.Net.listen net ~sw:server_sw ~reuse_addr:true ~backlog:32
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, p) -> p
    | _ -> failwith "Expected TCP listening socket"
  in
  let state =
    {
      port;
      expected_provider;
      expected_token;
      mutex = Mutex.create ();
      calls_rev = [];
      next_fault = None;
      seq = 0;
    }
  in
  let server = Cohttp_eio.Server.make ~callback:(handle_request state) () in
  Eio.Fiber.fork_daemon ~sw:server_sw (fun () ->
      Cohttp_eio.Server.run ~on_error:(fun _ -> ()) socket server);
  fn state

let endpoint_uri t =
  let path =
    match t.expected_provider with
    | Http_mail_driver.Resend -> "/emails"
    | Http_mail_driver.Postmark -> "/email"
  in
  Uri.of_string (Printf.sprintf "http://127.0.0.1:%d%s" t.port path)

let calls t = with_lock t (fun () -> List.rev t.calls_rev)

let fail_next t ~status ~body_json =
  with_lock t (fun () -> t.next_fault <- Some { status; body_json })
