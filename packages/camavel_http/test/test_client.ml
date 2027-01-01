(* MIT License. Unit and loopback integration tests for Camavel_http.Client. *)

module Http = Camavel_http
module Client = Camavel_http.Client
module Secret = Camavel_http.Secret

let contains_sub ~sub s =
  let sl = String.length sub in
  let hl = String.length s in
  if sl = 0 then true
  else if sl > hl then false
  else
    let rec loop i =
      if i + sl > hl then false
      else if String.sub s i sl = sub then true
      else loop (i + 1)
    in
    loop 0

let port_of_socket sock =
  match Eio.Net.listening_addr sock with
  | `Tcp (_, port) -> port
  | `Unix _ -> failwith "Expected TCP socket"

let with_loopback_server ~env handler fn =
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  let sock =
    Eio.Net.listen net ~sw ~reuse_addr:true ~backlog:32
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port = port_of_socket sock in
  let stop, wake_stop = Eio.Promise.create () in
  let server_done, wake_done = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Fun.protect
        ~finally:(fun () -> Eio.Promise.resolve wake_done ())
        (fun () ->
          Http.Server.serve_socket ~sw ~clock
            ~config:
              {
                Http.Server.Config.default with
                default_max_body_bytes = 262_144;
              }
            ~stop ~socket:sock handler));
  Fun.protect
    ~finally:(fun () ->
      Eio.Promise.resolve wake_stop ();
      Eio.Promise.await server_done)
    (fun () -> fn ~port ~net ~clock)

let test_live_methods_json_form_multipart () =
  Alcotest.(check (option string))
    "query retains commas" (Some "red,blue")
    (Http.Request.query_param
       (Http.Request.make_test GET "/search?q=red,blue&q=next")
       "q");
  Eio_main.run @@ fun env ->
  let bearer =
    Result.get_ok (Secret.of_nonempty_token "sk_live_test_token_9911")
  in
  let api_key = Result.get_ok (Secret.of_nonempty_token "x_secret_hdr_4455") in
  let basic_pass = Result.get_ok (Secret.of_nonempty_token "basic_pw_8822") in
  let handler (req : Http.Request.t) =
    match (Http.Request.meth req, Http.Request.path req) with
    | Http.Method.GET, "/v1/echo" ->
        let auth =
          Option.value (Http.Request.header req "Authorization") ~default:""
        in
        let custom =
          Option.value (Http.Request.header req "X-Custom-Key") ~default:""
        in
        let q = Option.value (Http.Request.query_param req "q") ~default:"" in
        Http.Response.json
          ~headers:(Http.Headers.of_list [ ("X-Echo-Tag", "ok") ])
          Http.Status.ok
          (`Assoc
             [
               ("auth", `String auth);
               ("custom", `String custom);
               ("q", `String q);
             ])
    | Http.Method.HEAD, "/v1/echo" ->
        Http.Response.empty
          ~headers:(Http.Headers.of_list [ ("X-Head-Check", "yes") ])
          Http.Status.ok
    | Http.Method.POST, "/v1/json" ->
        let body =
          Result.get_ok (Http.Request.read_body req ~max_bytes:65_536)
        in
        let ct =
          Option.value (Http.Request.header req "Content-Type") ~default:""
        in
        Http.Response.json Http.Status.created
          (`Assoc
             [
               ("contentType", `String ct);
               ("received", Yojson.Safe.from_string body);
             ])
    | Http.Method.PUT, "/v1/json" ->
        let body =
          Result.get_ok (Http.Request.read_body req ~max_bytes:65_536)
        in
        Http.Response.json Http.Status.ok
          (`Assoc [ ("method", `String "PUT"); ("body", `String body) ])
    | Http.Method.PATCH, "/v1/json" ->
        let body =
          Result.get_ok (Http.Request.read_body req ~max_bytes:65_536)
        in
        Http.Response.json Http.Status.ok
          (`Assoc [ ("method", `String "PATCH"); ("body", `String body) ])
    | Http.Method.DELETE, "/v1/item/42" ->
        Http.Response.empty Http.Status.no_content
    | Http.Method.POST, "/v1/form" ->
        let body =
          Result.get_ok (Http.Request.read_body req ~max_bytes:65_536)
        in
        let ct =
          Option.value (Http.Request.header req "Content-Type") ~default:""
        in
        let pairs =
          Uri.query_of_encoded body
          |> List.map (fun (k, vs) -> (k, `String (String.concat "," vs)))
        in
        Http.Response.json Http.Status.ok
          (`Assoc [ ("contentType", `String ct); ("fields", `Assoc pairs) ])
    | Http.Method.POST, "/v1/upload" ->
        let body =
          Result.get_ok (Http.Request.read_body req ~max_bytes:65_536)
        in
        let ct =
          Option.value (Http.Request.header req "Content-Type") ~default:""
        in
        Http.Response.json Http.Status.ok
          (`Assoc
             [
               ("contentType", `String ct);
               ("hasCaption", `Bool (contains_sub ~sub:"name=\"caption\"" body));
               ( "hasFilename",
                 `Bool (contains_sub ~sub:"filename=\"hero.png\"" body) );
               ("hasPayload", `Bool (contains_sub ~sub:"PNGDATA123" body));
             ])
    | Http.Method.GET, "/v1/basic" ->
        let auth =
          Option.value (Http.Request.header req "Authorization") ~default:""
        in
        Http.Response.text Http.Status.ok auth
    | _ -> Http.Response.text Http.Status.not_found "not found"
  in
  with_loopback_server ~env handler @@ fun ~port ~net ~clock ->
  let base_url = Printf.sprintf "http://127.0.0.1:%d/v1" port in
  let client =
    Client.make ~net ~clock ~base_url ~bearer_token:bearer
      ~secret_headers:[ ("X-Custom-Key", api_key) ]
      ()
  in
  (* GET with relative path + query string + auth headers *)
  let resp = Result.get_ok (Client.get client "/echo?q=camavel") in
  Alcotest.(check int) "GET 200" 200 resp.status;
  Alcotest.(check bool) "is_success" true (Client.is_success resp);
  Alcotest.(check (option string))
    "response header" (Some "ok")
    (Http.Headers.get resp.headers "X-Echo-Tag");
  let json = Result.get_ok (Client.response_json resp) in
  let open Yojson.Safe.Util in
  Alcotest.(check string)
    "bearer header" "Bearer sk_live_test_token_9911"
    (json |> member "auth" |> to_string);
  Alcotest.(check string)
    "secret header" "x_secret_hdr_4455"
    (json |> member "custom" |> to_string);
  Alcotest.(check string)
    "query param" "camavel"
    (json |> member "q" |> to_string);

  (* HEAD *)
  let head_resp = Result.get_ok (Client.head client "/echo") in
  Alcotest.(check int) "HEAD 200" 200 head_resp.status;
  Alcotest.(check string) "HEAD empty body" "" head_resp.body;
  Alcotest.(check (option string))
    "HEAD header" (Some "yes")
    (Http.Headers.get head_resp.headers "X-Head-Check");

  (* POST JSON *)
  let post_resp =
    Result.get_ok
      (Client.post_json client "/json"
         (`Assoc [ ("priceCents", `Int 100); ("game", `String "scroller") ]))
  in
  Alcotest.(check int) "POST 201" 201 post_resp.status;
  let post_json = Result.get_ok (Client.response_json post_resp) in
  Alcotest.(check string)
    "json content-type" "application/json"
    (post_json |> member "contentType" |> to_string);
  Alcotest.(check int)
    "json payload round-trip" 100
    (post_json |> member "received" |> member "priceCents" |> to_int);

  (* PUT / PATCH / DELETE *)
  let put_resp =
    Result.get_ok (Client.put_json client "/json" (`Assoc [ ("a", `Int 1) ]))
  in
  Alcotest.(check string)
    "PUT method" "PUT"
    (Result.get_ok (Client.response_json put_resp)
    |> member "method" |> to_string);
  let patch_resp =
    Result.get_ok (Client.patch_json client "/json" (`Assoc [ ("b", `Int 2) ]))
  in
  Alcotest.(check string)
    "PATCH method" "PATCH"
    (Result.get_ok (Client.response_json patch_resp)
    |> member "method" |> to_string);
  let del_resp = Result.get_ok (Client.delete client "/item/42") in
  Alcotest.(check int) "DELETE 204" 204 del_resp.status;

  (* POST form *)
  let form_resp =
    Result.get_ok
      (Client.post_form client "/form"
         [ ("mode", "payment"); ("metadata[note]", "hello & world = 100%") ])
  in
  let form_json = Result.get_ok (Client.response_json form_resp) in
  Alcotest.(check string)
    "form content-type" "application/x-www-form-urlencoded"
    (form_json |> member "contentType" |> to_string);
  Alcotest.(check string)
    "form field decoded" "hello & world = 100%"
    (form_json |> member "fields" |> member "metadata[note]" |> to_string);

  (* POST multipart *)
  let mp_resp =
    Result.get_ok
      (Client.post_multipart client "/upload"
         [
           Client.Field { name = "caption"; value = "Happy birthday!" };
           Client.File
             {
               name = "sprite";
               filename = "hero.png";
               content_type = Some "image/png";
               content = "PNGDATA123";
             };
         ])
  in
  let mp_json = Result.get_ok (Client.response_json mp_resp) in
  Alcotest.(check bool)
    "multipart content-type" true
    (String.starts_with ~prefix:"multipart/form-data; boundary="
       (mp_json |> member "contentType" |> to_string));
  Alcotest.(check bool)
    "caption field present" true
    (mp_json |> member "hasCaption" |> to_bool);
  Alcotest.(check bool)
    "filename present" true
    (mp_json |> member "hasFilename" |> to_bool);
  Alcotest.(check bool)
    "file payload present" true
    (mp_json |> member "hasPayload" |> to_bool);

  (* Per-request Basic auth overrides client default bearer *)
  let basic_resp =
    Result.get_ok
      (Client.get client ~basic_auth:("acct_123", basic_pass) "/basic")
  in
  Alcotest.(check string)
    "basic auth header"
    ("Basic " ^ Base64.encode_string "acct_123:basic_pw_8822")
    basic_resp.body

let test_timeout_and_parent_cancellation () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let handler (req : Http.Request.t) =
    match Http.Request.path req with
    | "/slow" ->
        Eio.Time.sleep clock 1.5;
        Http.Response.text Http.Status.ok "too late"
    | _ -> Http.Response.text Http.Status.ok "ok"
  in
  with_loopback_server ~env handler @@ fun ~port ~net ~clock ->
  let client = Client.make ~net ~clock ~timeout_s:0.08 () in
  let secret =
    Result.get_ok (Secret.of_nonempty_token "tok_timeout_secret_777")
  in
  let url =
    Printf.sprintf "http://127.0.0.1:%d/slow?api_key=tok_timeout_secret_777"
      port
  in
  (match Client.get client ~bearer_token:secret url with
  | Ok _ -> Alcotest.fail "Expected Timeout error"
  | Error (Client.Timeout { url = err_url; timeout_s } as err) ->
      Alcotest.(check (float 0.01)) "timeout_s recorded" 0.08 timeout_s;
      Alcotest.(check bool)
        "secret scrubbed from timeout url" false
        (contains_sub ~sub:"tok_timeout_secret_777" err_url);
      Alcotest.(check bool)
        "secret scrubbed from error_to_string" false
        (contains_sub ~sub:"tok_timeout_secret_777"
           (Client.error_to_string err))
  | Error other ->
      Alcotest.fail ("Expected Timeout, got: " ^ Client.error_to_string other));

  (* Parent switch cancellation must re-raise Eio.Cancel.Cancelled, not return Timeout *)
  let cancelled_seen = ref false in
  (try
     Eio.Switch.run @@ fun parent_sw ->
     Eio.Fiber.both
       (fun () ->
         ignore
           (Client.get client ~timeout_s:5.0
              (Printf.sprintf "http://127.0.0.1:%d/slow" port)))
       (fun () ->
         Eio.Time.sleep clock 0.05;
         Eio.Switch.fail parent_sw Exit)
   with
  | Exit -> cancelled_seen := true
  | Eio.Cancel.Cancelled _ -> cancelled_seen := true);
  Alcotest.(check bool) "parent cancellation propagated" true !cancelled_seen

let test_response_body_byte_cap () =
  Eio_main.run @@ fun env ->
  let handler (req : Http.Request.t) =
    match Http.Request.path req with
    | "/exact" -> Http.Response.text Http.Status.ok (String.make 64 'x')
    | "/too-big-fixed" ->
        Http.Response.text Http.Status.ok (String.make 128 'y')
    | "/too-big-stream" ->
        Http.Response.stream
          ~headers:(Http.Headers.of_list [ ("Content-Type", "text/plain") ])
          Http.Status.ok
          (fun sink -> Eio.Flow.copy_string (String.make 256 'z') sink)
    | _ -> Http.Response.text Http.Status.ok "ok"
  in
  with_loopback_server ~env handler @@ fun ~port ~net ~clock ->
  let base_url = Printf.sprintf "http://127.0.0.1:%d" port in
  let client = Client.make ~net ~clock ~base_url ~max_response_bytes:64 () in
  let ok_resp = Result.get_ok (Client.get client "/exact") in
  Alcotest.(check int) "exact cap allowed" 64 (String.length ok_resp.body);

  (match Client.get client "/too-big-fixed" with
  | Error (Client.Response_too_large { status; max_bytes; observed_bytes; _ })
    ->
      Alcotest.(check int) "status" 200 status;
      Alcotest.(check int) "max_bytes" 64 max_bytes;
      Alcotest.(check bool) "observed > max" true (observed_bytes > 64)
  | Ok _ -> Alcotest.fail "Expected Response_too_large for fixed body"
  | Error err ->
      Alcotest.fail ("Unexpected error: " ^ Client.error_to_string err));

  match Client.get client "/too-big-stream" with
  | Error (Client.Response_too_large { status; max_bytes; observed_bytes; _ })
    ->
      Alcotest.(check int) "stream status" 200 status;
      Alcotest.(check int) "stream max_bytes" 64 max_bytes;
      Alcotest.(check bool) "stream observed > max" true (observed_bytes > 64)
  | Ok _ -> Alcotest.fail "Expected Response_too_large for streamed body"
  | Error err ->
      Alcotest.fail ("Unexpected stream error: " ^ Client.error_to_string err)

let test_https_fail_closed_and_url_validation () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let client = Client.make ~net ~clock () in
  let secret = Result.get_ok (Secret.of_nonempty_token "sk_live_no_tls_leak") in
  (match
     Client.get client ~bearer_token:secret
       "https://api.example.test/v1?token=sk_live_no_tls_leak"
   with
  | Error (Client.Https_not_configured { url } as err) ->
      Alcotest.(check bool)
        "secret scrubbed from Https_not_configured" false
        (contains_sub ~sub:"sk_live_no_tls_leak" url);
      Alcotest.(check bool)
        "redacted marker present" true
        (contains_sub ~sub:Secret.redacted (Client.error_to_string err))
  | _ -> Alcotest.fail "Expected Https_not_configured");

  List.iter
    (fun bad_url ->
      match Client.get client bad_url with
      | Error (Client.Invalid_url _) -> ()
      | _ -> Alcotest.fail ("Expected Invalid_url for " ^ bad_url))
    [
      "";
      "file:///etc/passwd";
      "ftp://example.com/file";
      "/relative-without-base";
      "http://example.com/bad\r\nheader";
      "http://example.com/has space";
    ]

let test_default_credentials_stay_on_base_origin () =
  let secret s = Result.get_ok (Secret.of_nonempty_token s) in
  let headers_for ?base_url ?bearer_token url =
    let fake =
      Client.Fake.make ?base_url
        ~default_headers:
          [ ("Accept", "application/json"); ("Cookie", "default-cookie") ]
        ~secret_headers:[ ("X-Api-Key", secret "default-key") ]
        ~bearer_token:(secret "default-token") ()
    in
    Client.Fake.stub fake (fun _ ->
        Client.Fake.Respond (Client.Fake.response "ok"));
    ignore
      (Result.get_ok (Client.get (Client.Fake.client fake) ?bearer_token url));
    (List.hd (Client.Fake.recorded fake)).headers
  in
  let check name ~sent url base_url =
    let h = headers_for ?base_url url in
    let expect v = if sent then Some v else None in
    let get = Http.Headers.get h in
    Alcotest.(check (option string))
      (name ^ ": bearer")
      (expect "Bearer default-token")
      (get "Authorization");
    Alcotest.(check (option string))
      (name ^ ": secret header") (expect "default-key") (get "X-Api-Key");
    Alcotest.(check (option string))
      (name ^ ": cookie") (expect "default-cookie") (get "Cookie");
    Alcotest.(check (option string))
      (name ^ ": ordinary default")
      (Some "application/json") (get "Accept")
  in
  let base = Some "https://api.example.test/v1" in
  check "relative" ~sent:true "/items" base;
  check "same origin" ~sent:true "https://API.example.test:443/items" base;
  check "other host" ~sent:false "https://other.example.test/items" base;
  check "other scheme" ~sent:false "http://api.example.test/items" base;
  check "other port" ~sent:false "https://api.example.test:8443/items" base;
  check "without a base URL" ~sent:true "https://other.example.test/" None;
  let explicit =
    headers_for ?base_url:base ~bearer_token:(secret "explicit")
      "https://other.example.test/items"
  in
  Alcotest.(check (option string))
    "explicit credentials are sent" (Some "Bearer explicit")
    (Http.Headers.get explicit "Authorization")

let test_secret_redaction_exhaustive () =
  let raw_bearer = "sk_live_99aabbccdd_secret+slash/eq=" in
  let raw_basic = "pw_super_secret_42" in
  let raw_extra = "oauth_client_secret_xyz987" in
  let bearer = Result.get_ok (Secret.of_nonempty_token raw_bearer) in
  let basic_pass = Result.get_ok (Secret.of_nonempty_token raw_basic) in
  let extra = Result.get_ok (Secret.of_nonempty_token raw_extra) in
  let b64_bearer = Base64.encode_string raw_bearer in
  let pct_bearer = Uri.pct_encode raw_bearer in
  let basic_b64 = Base64.encode_string ("acct:" ^ raw_basic) in

  let fake =
    Client.Fake.make ~bearer_token:bearer ~basic_auth:("acct", basic_pass)
      ~redact_secrets:[ extra ] ()
  in
  Client.Fake.stub fake (fun _req ->
      Client.Fake.Raise
        (Failure
           (Printf.sprintf
              "upstream rejected raw=%s pct=%s b64=%s basic=%s extra=%s"
              raw_bearer pct_bearer b64_bearer basic_b64 raw_extra)));
  let client = Client.Fake.client fake in
  (match
     Client.get client
       "https://user:url_pw_secret@api.example.test/v1?access_token=qtok_999"
   with
  | Ok _ -> Alcotest.fail "Expected Transport_error"
  | Error (Client.Transport_error { url; reason } as err) ->
      let rendered = Client.error_to_string err in
      List.iter
        (fun leaked ->
          Alcotest.(check bool)
            ("must not leak " ^ leaked)
            false
            (contains_sub ~sub:leaked url
            || contains_sub ~sub:leaked reason
            || contains_sub ~sub:leaked rendered))
        [
          raw_bearer;
          pct_bearer;
          b64_bearer;
          raw_basic;
          basic_b64;
          raw_extra;
          "url_pw_secret";
          "qtok_999";
        ];
      Alcotest.(check bool)
        "contains <REDACTED>" true
        (contains_sub ~sub:Secret.redacted reason)
  | Error other ->
      Alcotest.fail ("Unexpected error: " ^ Client.error_to_string other));

  (* response_json also scrubs secrets from parse errors *)
  let bad_resp =
    Client.Fake.response ~status:200 ("not-json-" ^ raw_extra ^ "-tail")
  in
  match
    Client.response_json
      ~url:("https://api.example.test?secret=" ^ raw_extra)
      ~redact_secrets:[ extra ] bad_resp
  with
  | Error (Client.Invalid_json _ as err) ->
      Alcotest.(check bool)
        "Invalid_json scrubs secret" false
        (contains_sub ~sub:raw_extra (Client.error_to_string err))
  | _ -> Alcotest.fail "Expected Invalid_json"

let test_fake_stubs_sequences_and_limits () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let fake =
    Client.Fake.make ~clock ~base_url:"https://api.stripe.com/v1"
      ~max_response_bytes:128 ()
  in
  Client.Fake.stub_sequence fake ~meth:Http.Method.POST
    ~url_exact:"https://api.stripe.com/v1/checkout/sessions"
    [
      Client.Fake.Respond
        (Client.Fake.json_response ~status:503
           (`Assoc [ ("error", `String "busy") ]));
      Client.Fake.Respond
        (Client.Fake.json_response ~status:200
           (`Assoc [ ("id", `String "cs_test_123") ]));
    ];
  Client.Fake.stub fake ~url_prefix:"https://api.stripe.com/v1/huge"
    (fun _req ->
      Client.Fake.Respond (Client.Fake.response (String.make 256 'a')));
  Client.Fake.stub fake ~url_prefix:"https://api.stripe.com/v1/slow"
    (fun _req ->
      Eio.Time.sleep clock 0.5;
      Client.Fake.Respond (Client.Fake.response "late"));

  let client = Client.Fake.client fake in
  let r1 =
    Result.get_ok
      (Client.post_form client "/checkout/sessions" [ ("mode", "payment") ])
  in
  Alcotest.(check int) "first call 503" 503 r1.status;
  let r2 =
    Result.get_ok
      (Client.post_form client "/checkout/sessions" [ ("mode", "payment") ])
  in
  Alcotest.(check int) "second call 200" 200 r2.status;
  Alcotest.(check int)
    "recorded 2 requests" 2
    (List.length (Client.Fake.recorded fake));

  (* Strict mode rejects unmatched URL *)
  (match Client.get client "/unmatched" with
  | Error (Client.Transport_error _) -> ()
  | _ -> Alcotest.fail "Expected strict unmatched Transport_error");

  (* Fake enforces max_response_bytes *)
  (match Client.get client "/huge" with
  | Error
      (Client.Response_too_large { max_bytes = 128; observed_bytes = 256; _ })
    ->
      ()
  | _ -> Alcotest.fail "Expected Response_too_large from Fake");

  (* Fake enforces Eio timeout when clock supplied *)
  (match Client.get client ~timeout_s:0.05 "/slow" with
  | Error (Client.Timeout _) -> ()
  | _ -> Alcotest.fail "Expected Timeout from Fake");

  Client.Fake.clear_recorded fake;
  Alcotest.(check int)
    "cleared recorded" 0
    (List.length (Client.Fake.recorded fake))

let test_client_validation_and_error_branches () =
  Eio_main.run @@ fun stdenv ->
  let net = Eio.Stdenv.net stdenv in
  let clock = Eio.Stdenv.clock stdenv in
  let module C = Camavel_http.Client in
  let client = C.make ~net ~clock () in
  let url_error url =
    match C.get client url with
    | Error (C.Invalid_url _) -> ()
    | Error e -> Alcotest.fail ("unexpected error: " ^ C.error_to_string e)
    | Ok _ -> Alcotest.fail ("unexpected success for " ^ url)
  in
  List.iter url_error [ ""; "not a url"; "ftp://example.com/x" ];
  (match C.get client "https://example.com/" with
  | Error (C.Https_not_configured _) -> ()
  | _ -> Alcotest.fail "https without wrapper should fail closed");
  (try
     ignore (C.make ~net ~clock ~timeout_s:0.0 ());
     Alcotest.fail "zero timeout accepted"
   with Invalid_argument _ -> ());
  (try
     ignore (C.make ~net ~clock ~max_response_bytes:(-1) ());
     Alcotest.fail "negative response cap accepted"
   with Invalid_argument _ -> ());
  (try
     ignore (C.make ~net ~clock ~base_url:"bad" ());
     Alcotest.fail "invalid base_url accepted"
   with Invalid_argument _ -> ());
  (try
     ignore (C.make ~net ~clock ~default_headers:[ ("X-Bad", "a\r\nb") ] ());
     Alcotest.fail "control header accepted"
   with Invalid_argument _ -> ());
  (try
     ignore (C.encode_multipart ~boundary:"" []);
     Alcotest.fail "empty boundary accepted"
   with Invalid_argument _ -> ());
  (try
     ignore (C.encode_multipart ~boundary:(String.make 71 'x') []);
     Alcotest.fail "over-long boundary accepted"
   with Invalid_argument _ -> ());
  let ct, body =
    C.encode_multipart ~boundary:"b"
      [
        C.Field { name = "k"; value = "v" };
        C.File
          {
            name = "f";
            filename = "a.txt";
            content_type = Some "text/plain";
            content = "data";
          };
      ]
  in
  Alcotest.(check bool)
    "multipart content type" true
    (String.starts_with ~prefix:"multipart/form-data; boundary=b" ct);
  Alcotest.(check bool)
    "multipart fields" true
    (String.length body > 0 && String.contains body 'k')

let test_server_bind_from_env () =
  let module S = Camavel_http.Server in
  let with_env k v f =
    let old = Sys.getenv_opt k in
    (match v with
    | Some x -> Unix.putenv k x
    | None -> ( try Unix.unsetenv k with _ -> ()));
    Fun.protect
      ~finally:(fun () ->
        match old with
        | Some x -> Unix.putenv k x
        | None -> ( try Unix.unsetenv k with _ -> ()))
      f
  in
  with_env S.default_unix_socket_var None @@ fun () ->
  with_env "CAMAVEL_LISTEN_FD" None @@ fun () ->
  (match S.bind_from_env ~default_host:"127.0.0.1" ~default_port:8080 () with
  | Ok (`Tcp ("127.0.0.1", 8080)) -> ()
  | _ -> Alcotest.fail "default bind expected");
  with_env S.default_unix_socket_var (Some "/tmp/camavel.sock") @@ fun () ->
  (match S.bind_from_env ~default_host:"127.0.0.1" ~default_port:8080 () with
  | Ok (`Unix_domain "/tmp/camavel.sock") -> ()
  | _ -> Alcotest.fail "unix bind expected");
  with_env S.default_unix_socket_var (Some "   ") @@ fun () ->
  (match S.bind_from_env ~default_host:"0.0.0.0" ~default_port:9000 () with
  | Ok (`Tcp ("0.0.0.0", 9000)) -> ()
  | _ -> Alcotest.fail "blank unix env should fall back to tcp");
  with_env "CAMAVEL_LISTEN_FD" (Some "not-a-fd") @@ fun () ->
  match S.bind_from_env ~default_host:"127.0.0.1" ~default_port:8080 () with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "invalid listen fd accepted"

let () =
  Alcotest.run "camavel_http.client"
    [
      ( "validation",
        [
          Alcotest.test_case "URL/timeout/header/multipart validation" `Quick
            test_client_validation_and_error_branches;
          Alcotest.test_case "Server.bind_from_env TCP/unix/fd branches" `Quick
            test_server_bind_from_env;
        ] );
      ( "live_http",
        [
          Loopback_case.test_case
            "GET, HEAD, POST/PUT/PATCH JSON, form, multipart, and auth" `Quick
            test_live_methods_json_form_multipart;
          Loopback_case.test_case
            "per-request Eio timeout deadline and parent cancellation" `Quick
            test_timeout_and_parent_cancellation;
          Loopback_case.test_case
            "response body byte cap (fixed Content-Length and streamed)" `Quick
            test_response_body_byte_cap;
          Alcotest.test_case "HTTPS fail-closed without ~https and URL checks"
            `Quick test_https_fail_closed_and_url_validation;
        ] );
      ( "redaction_and_fake",
        [
          Alcotest.test_case "default credentials stay on the base origin"
            `Quick test_default_credentials_stay_on_base_origin;
          Alcotest.test_case
            "exhaustive Secret.t, Basic, URL password, and query redaction"
            `Quick test_secret_redaction_exhaustive;
          Alcotest.test_case
            "deterministic Client.Fake stubs, sequences, caps, and timeouts"
            `Quick test_fake_stubs_sequences_and_limits;
        ] );
    ]
