(* Deterministic tests for the development-supervisor seams exposed through
   Dev_supervisor.For_tests: csexp channels, SSE fan-out, request framing,
   Unix-socket forwarding, Dune RPC discovery, and environment resolution. *)

module Dev = Camavel_cli.Dev_supervisor
module Http = Camavel_http
module T = Dev.For_tests

let contains_sub haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let strip_cr s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun n -> rm_rf (Filename.concat path n)) (Sys.readdir path);
      Unix.rmdir path)
    else Unix.unlink path

(* Unix socket paths are limited to about 100 bytes, and the macOS temporary
   directory uses most of them. Dune's Linux sandbox allows only its own
   temporary directory, which is short. *)
let short_temp_dir () =
  let dir = Filename.get_temp_dir_name () in
  if String.length dir > 40 then "/tmp" else dir

let with_temp_dir prefix fn =
  let dir =
    Filename.concat (short_temp_dir ())
      (Printf.sprintf "%s_%d_%06x" prefix (Unix.getpid ())
         (Random.bits () land 0xFFFFFF))
  in
  rm_rf dir;
  Unix.mkdir dir 0o755;
  Fun.protect
    ~finally:(fun () -> try rm_rf dir with _ -> ())
    (fun () -> fn dir)

let rec mkdir_p path =
  if path = "" || path = "." || path = "/" || Sys.file_exists path then ()
  else (
    mkdir_p (Filename.dirname path);
    try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let write_file path content =
  mkdir_p (Filename.dirname path);
  Out_channel.with_open_bin path (fun oc ->
      Out_channel.output_string oc content)

let with_env_var key value fn =
  let previous = Sys.getenv_opt key in
  (match value with Some v -> Unix.putenv key v | None -> Unix.putenv key "");
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some v -> Unix.putenv key v
      | None -> Unix.putenv key "")
    fn

let test_csexp_channels () =
  Eio_main.run @@ fun env ->
  ignore env;
  Eio.Switch.run @@ fun sw ->
  let left, right = Eio_unix.Net.socketpair_stream ~sw () in
  let l =
    T.eio_chan_create
      (left :> [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t)
  in
  let r =
    T.eio_chan_create
      (right :> [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t)
  in
  let values =
    [ Csexp.Atom "hello"; Csexp.List [ Csexp.Atom "one"; Csexp.Atom "two" ] ]
  in
  T.eio_chan_write l values ();
  List.iter
    (fun expected ->
      match T.eio_chan_read r () with
      | None -> Alcotest.fail "expected a csexp value"
      | Some got ->
          Alcotest.(check string)
            "csexp roundtrip" (Csexp.to_string expected) (Csexp.to_string got))
    values;
  T.eio_chan_close l ();
  T.eio_chan_close l ();
  Alcotest.(check bool)
    "closed channel reads as end-of-stream" true
    (T.eio_chan_read r () = None)

let test_sse_hub () =
  Eio_main.run @@ fun env ->
  ignore env;
  let hub = T.sse_create () in
  let sub_a = Option.get (T.sse_subscribe hub) in
  let sub_b = Option.get (T.sse_subscribe hub) in
  let id_a, stream_a = sub_a in
  let _, stream_b = sub_b in
  T.sse_unsubscribe hub 9999;
  T.sse_broadcast hub ~event:"build_failed" ~data:"{}";
  Alcotest.(check string)
    "SSE frame format" "event: build_failed\ndata: {}\n\n"
    (Eio.Stream.take stream_a);
  Alcotest.(check int)
    "second subscriber received one frame" 1
    (Eio.Stream.length stream_b);
  T.sse_unsubscribe hub id_a;
  T.sse_broadcast hub ~event:"healthy" ~data:"{\"generation\":2}";
  Alcotest.(check int)
    "unsubscribed stream stays empty" 0
    (Eio.Stream.length stream_a);
  Alcotest.(check int)
    "remaining subscriber received both frames" 2
    (Eio.Stream.length stream_b);
  Alcotest.(check string)
    "remaining subscriber first frame" "event: build_failed\ndata: {}\n\n"
    (Eio.Stream.take stream_b);
  Alcotest.(check string)
    "remaining subscriber second frame"
    "event: healthy\ndata: {\"generation\":2}\n\n" (Eio.Stream.take stream_b);
  T.sse_close_all hub;
  Alcotest.(check string)
    "close_all wakes subscribers" "" (Eio.Stream.take stream_b);
  Alcotest.(check bool)
    "closed hub rejects subscriptions" true
    (T.sse_subscribe hub = None)

let test_request_helpers () =
  Eio_main.run @@ fun env ->
  ignore env;
  let read_chunked raw =
    let reader =
      Eio.Buf_read.of_flow ~max_size:4096
        (Eio.Flow.string_source raw :> Eio.Flow.source_ty Eio.Resource.t)
    in
    T.read_chunked_body reader
  in
  Alcotest.(check string)
    "chunked body with extension and trailer" "hello world"
    (read_chunked
       "5\r\nhello\r\n6;ext=1\r\n world\r\n0\r\nX-Trailer: yes\r\n\r\n");
  Alcotest.(check string) "empty chunked body" "" (read_chunked "0\r\n\r\n");
  Alcotest.(check string)
    "invalid chunk size terminates safely" "abc"
    (read_chunked "3\r\nabc\r\nnot-a-size\r\n\r\n");

  Alcotest.(check bool)
    "empty header value is safe" false
    (T.has_unsafe_header_wire_chars "");
  Alcotest.(check bool)
    "tab is safe in a header value" false
    (T.has_unsafe_header_wire_chars "a\tb");
  List.iter
    (fun s ->
      Alcotest.(check bool)
        ("unsafe header bytes rejected: " ^ s)
        true
        (T.has_unsafe_header_wire_chars s))
    [ "a\rb"; "a\nb"; "a\000b"; "a\127b"; "a\001b" ];

  let wants ?headers target =
    T.wants_json_response
      (Http.Request.make ?headers ~meth:Http.Method.GET ~target ())
  in
  Alcotest.(check bool)
    "Inertia request prefers JSON" true
    (wants ~headers:[ ("X-Inertia", "TRUE") ] "/posts");
  Alcotest.(check bool) "/api/ prefix prefers JSON" true (wants "/api/posts");
  Alcotest.(check bool)
    "Accept application/json prefers JSON" true
    (wants ~headers:[ ("Accept", "application/json") ] "/posts");
  Alcotest.(check bool)
    "Accept JSON and HTML prefers HTML" false
    (wants ~headers:[ ("Accept", "text/html, application/json") ] "/posts");
  Alcotest.(check bool)
    "plain browser request prefers HTML" false
    (wants ~headers:[ ("Accept", "text/html") ] "/posts");
  Alcotest.(check bool) "no Accept header prefers HTML" false (wants "/posts")

(* Minimal HTTP/1.1 request parser used by the fake worker server. *)
let read_request flow =
  let reader = Eio.Buf_read.of_flow ~max_size:65536 flow in
  let request_line = strip_cr (Eio.Buf_read.line reader) in
  let rec read_headers acc =
    let line = strip_cr (Eio.Buf_read.line reader) in
    if line = "" then List.rev acc
    else
      match String.index_opt line ':' with
      | None -> read_headers acc
      | Some idx ->
          let name = String.trim (String.sub line 0 idx) in
          let value =
            String.trim
              (String.sub line (idx + 1) (String.length line - idx - 1))
          in
          read_headers ((name, value) :: acc)
  in
  let headers = read_headers [] in
  let content_length =
    List.find_map
      (fun (name, value) ->
        if String.lowercase_ascii name = "content-length" then
          int_of_string_opt value
        else None)
      headers
  in
  let body =
    match content_length with
    | Some n when n > 0 -> Eio.Buf_read.take n reader
    | _ -> ""
  in
  (request_line, headers, body)

let with_unix_worker ~response
    ~(capture : (string * (string * string) list * string) option ref) fn =
  with_temp_dir "camavel_dev_forward" (fun dir ->
      Eio_main.run @@ fun env ->
      let net = Eio.Stdenv.net env in
      Eio.Switch.run @@ fun sw ->
      let socket_path = Filename.concat dir "worker.sock" in
      let server = Eio.Net.listen ~sw ~backlog:8 net (`Unix socket_path) in
      Eio.Fiber.fork ~sw (fun () ->
          try
            let flow, _ = Eio.Net.accept ~sw server in
            let request_line, headers, body = read_request flow in
            capture := Some (request_line, headers, body);
            Eio.Flow.copy_string response flow;
            Eio.Flow.shutdown flow `Send
          with _ -> ());
      fn ~net ~socket_path)

let test_forward_over_unix_socket () =
  let capture = ref None in
  let response =
    "HTTP/1.1 200 OK\r\n\
     Content-Type: text/plain\r\n\
     X-Worker: 1\r\n\
     Connection: keep-alive\r\n\
     Transfer-Encoding: chunked\r\n\
     Content-Length: 999\r\n\
     \r\n\
     5\r\n\
     hello\r\n\
     0\r\n\
     \r\n"
  in
  with_unix_worker ~response ~capture (fun ~net ~socket_path ->
      let result =
        T.forward_over_unix_socket ~net ~socket_path ~meth_s:"POST"
          ~raw_target:"/posts?draft=1"
          ~req_headers:
            [
              ("Host", "example.test");
              ("Connection", "keep-alive");
              ("Transfer-Encoding", "chunked");
              ("Content-Length", "3");
              ("X-Custom", "yes");
            ]
          ~body_bytes:"abc"
      in
      match result with
      | Error exn -> Alcotest.fail ("forward failed: " ^ Printexc.to_string exn)
      | Ok resp ->
          Alcotest.(check int)
            "forwarded status" 200
            (Http.Response.status resp);
          Alcotest.(check string)
            "forwarded body" "hello"
            (Http.Response.body_string resp);
          Alcotest.(check (option string))
            "worker content-type preserved" (Some "text/plain")
            (Http.Response.header resp "Content-Type");
          Alcotest.(check (option string))
            "worker custom header preserved" (Some "1")
            (Http.Response.header resp "X-Worker");
          Alcotest.(check (option string))
            "connection header stripped" None
            (Http.Response.header resp "Connection");
          Alcotest.(check (option string))
            "transfer-encoding stripped" None
            (Http.Response.header resp "Transfer-Encoding");
          Alcotest.(check (option string))
            "content-length stripped" None
            (Http.Response.header resp "Content-Length"));
  (match !capture with
  | None -> Alcotest.fail "fake worker did not receive a request"
  | Some (request_line, headers, body) ->
      Alcotest.(check string)
        "request line preserves target" "POST /posts?draft=1 HTTP/1.1"
        request_line;
      Alcotest.(check string) "request body forwarded" "abc" body;
      let header name =
        List.find_map
          (fun (k, v) ->
            if String.lowercase_ascii k = name then Some v else None)
          headers
      in
      Alcotest.(check (option string))
        "host preserved" (Some "example.test") (header "host");
      Alcotest.(check (option string))
        "custom header preserved" (Some "yes") (header "x-custom");
      Alcotest.(check (option string))
        "hop-by-hop connection replaced" (Some "close") (header "connection");
      Alcotest.(check (option string))
        "transfer-encoding stripped" None
        (header "transfer-encoding");
      Alcotest.(check (option string))
        "content-length replaced" (Some "3") (header "content-length"));

  (* Missing Host is synthesized; GET without body omits Content-Length. *)
  let capture_get = ref None in
  with_unix_worker ~response:"HTTP/1.1 204 No Content\r\n\r\n"
    ~capture:capture_get (fun ~net ~socket_path ->
      let result =
        T.forward_over_unix_socket ~net ~socket_path ~meth_s:"GET"
          ~raw_target:"/healthz" ~req_headers:[] ~body_bytes:""
      in
      match result with
      | Error exn ->
          Alcotest.fail ("GET forward failed: " ^ Printexc.to_string exn)
      | Ok resp ->
          Alcotest.(check int) "204 status" 204 (Http.Response.status resp);
          Alcotest.(check string)
            "204 body empty" ""
            (Http.Response.body_string resp));
  (match !capture_get with
  | None -> Alcotest.fail "fake worker did not receive GET request"
  | Some (request_line, headers, body) ->
      Alcotest.(check string)
        "GET request line" "GET /healthz HTTP/1.1" request_line;
      Alcotest.(check string) "GET body empty" "" body;
      let header name =
        List.find_map
          (fun (k, v) ->
            if String.lowercase_ascii k = name then Some v else None)
          headers
      in
      Alcotest.(check (option string))
        "Host synthesized" (Some "localhost") (header "host");
      Alcotest.(check (option string))
        "GET has no Content-Length" None (header "content-length"));

  (* Content-length framing and HEAD/304 suppression. *)
  let response = "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhello" in
  let capture = ref None in
  with_unix_worker ~response ~capture (fun ~net ~socket_path ->
      let result =
        T.forward_over_unix_socket ~net ~socket_path ~meth_s:"GET"
          ~raw_target:"/"
          ~req_headers:[ ("Host", "h") ]
          ~body_bytes:""
      in
      match result with
      | Ok resp ->
          Alcotest.(check string)
            "content-length body" "hello"
            (Http.Response.body_string resp)
      | Error exn -> Alcotest.fail (Printexc.to_string exn));
  let capture = ref None in
  let response =
    "HTTP/1.1 304 Not Modified\r\nContent-Length: 9\r\n\r\nignored"
  in
  with_unix_worker ~response ~capture (fun ~net ~socket_path ->
      let result =
        T.forward_over_unix_socket ~net ~socket_path ~meth_s:"HEAD"
          ~raw_target:"/"
          ~req_headers:[ ("Host", "h") ]
          ~body_bytes:""
      in
      match result with
      | Ok resp ->
          Alcotest.(check string)
            "HEAD body suppressed" ""
            (Http.Response.body_string resp);
          Alcotest.(check int)
            "HEAD status preserved" 304
            (Http.Response.status resp)
      | Error exn -> Alcotest.fail (Printexc.to_string exn));

  (* Chunked response decoding and malformed status handling. *)
  let capture = ref None in
  let response =
    "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n"
  in
  with_unix_worker ~response ~capture (fun ~net ~socket_path ->
      let result =
        T.forward_over_unix_socket ~net ~socket_path ~meth_s:"GET"
          ~raw_target:"/"
          ~req_headers:[ ("Host", "h") ]
          ~body_bytes:""
      in
      match result with
      | Ok resp ->
          Alcotest.(check string)
            "chunked response body" "abc"
            (Http.Response.body_string resp)
      | Error exn -> Alcotest.fail (Printexc.to_string exn));

  let capture = ref None in
  with_unix_worker ~response:"garbage\r\n\r\n" ~capture
    (fun ~net ~socket_path ->
      let result =
        T.forward_over_unix_socket ~net ~socket_path ~meth_s:"GET"
          ~raw_target:"/"
          ~req_headers:[ ("Host", "h") ]
          ~body_bytes:""
      in
      match result with
      | Ok resp ->
          Alcotest.(check int)
            "malformed status falls back to 502" 502
            (Http.Response.status resp)
      | Error exn -> Alcotest.fail (Printexc.to_string exn));

  (* Unsafe wire bytes are rejected before or during proxying. *)
  let capture = ref None in
  with_unix_worker ~response:"HTTP/1.1 200 OK\r\n\r\n" ~capture
    (fun ~net ~socket_path ->
      let unsafe what result =
        match result with
        | Ok _ -> Alcotest.fail ("expected unsafe " ^ what ^ " rejection")
        | Error (Invalid_argument _) -> ()
        | Error exn ->
            Alcotest.fail
              ("unexpected " ^ what ^ " error: " ^ Printexc.to_string exn)
      in
      unsafe "header"
        (T.forward_over_unix_socket ~net ~socket_path ~meth_s:"GET"
           ~raw_target:"/"
           ~req_headers:[ ("X-Bad", "a\r\nInjected: 1") ]
           ~body_bytes:"");
      unsafe "method"
        (T.forward_over_unix_socket ~net ~socket_path ~meth_s:"GE\rT"
           ~raw_target:"/" ~req_headers:[] ~body_bytes:"");
      unsafe "target"
        (T.forward_over_unix_socket ~net ~socket_path ~meth_s:"GET"
           ~raw_target:"/a\nb" ~req_headers:[] ~body_bytes:""));
  ignore capture;

  (* Connection failures surface as Error rather than raising. *)
  with_temp_dir "camavel_dev_forward_missing" (fun dir ->
      Eio_main.run @@ fun env ->
      let net = Eio.Stdenv.net env in
      match
        T.forward_over_unix_socket ~net
          ~socket_path:(Filename.concat dir "missing.sock")
          ~meth_s:"GET" ~raw_target:"/" ~req_headers:[] ~body_bytes:""
      with
      | Error _ -> ()
      | Ok _ -> Alcotest.fail "expected connect failure")

let test_dune_where_discovery () =
  Eio_main.run @@ fun env ->
  ignore env;
  let no_env (_ : string) = None in
  let env_with v key = if key = "DUNE_RPC" then Some v else None in
  (match
     T.dune_where_get ~env:(env_with "unix:path=/tmp/rpc") ~build_dir:"/nope" ()
   with
  | Ok (Some (`Unix p)) ->
      Alcotest.(check string) "DUNE_RPC unix path" "/tmp/rpc" p
  | _ -> Alcotest.fail "expected DUNE_RPC unix socket");
  (match
     T.dune_where_get ~env:(env_with "not-an-address") ~build_dir:"/nope" ()
   with
  | Error _ -> ()
  | _ -> Alcotest.fail "expected invalid DUNE_RPC address error");
  with_temp_dir "camavel_dune_where" (fun dir ->
      let build_dir = Filename.concat dir "_build" in
      let rpc_file = Filename.concat build_dir ".rpc/dune" in
      mkdir_p (Filename.dirname rpc_file);
      write_file rpc_file "unix:path=/tmp/from-file";
      (match T.dune_where_get ~env:no_env ~build_dir () with
      | Ok (Some (`Unix p)) ->
          Alcotest.(check string) "rpc file unix path" "/tmp/from-file" p
      | _ -> Alcotest.fail "expected unix endpoint from rpc file");
      write_file rpc_file "bogus";
      (match T.dune_where_get ~env:no_env ~build_dir () with
      | Error _ -> ()
      | _ -> Alcotest.fail "expected invalid rpc file error");
      rm_rf rpc_file;
      (match T.dune_where_get ~env:no_env ~build_dir () with
      | Error _ -> ()
      | _ -> Alcotest.fail "expected missing rpc file error");
      Unix.mkdir rpc_file 0o755;
      (match T.dune_where_get ~env:no_env ~build_dir () with
      | Ok None -> ()
      | _ -> Alcotest.fail "expected non-socket rpc path to be ignored");
      Unix.rmdir rpc_file;
      let sock = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
      Unix.bind sock (Unix.ADDR_UNIX rpc_file);
      Unix.listen sock 1;
      Fun.protect
        ~finally:(fun () -> Unix.close sock)
        (fun () ->
          match T.dune_where_get ~env:no_env ~build_dir () with
          | Ok (Some (`Unix p)) ->
              Alcotest.(check string) "socket rpc path" rpc_file p
          | _ -> Alcotest.fail "expected unix socket endpoint"))

let test_direct_csexp_fallback () =
  with_temp_dir "camavel_dune_csexp" (fun dir ->
      Eio_main.run @@ fun env ->
      let net = Eio.Stdenv.net env in
      let clock = Eio.Stdenv.clock env in
      Eio.Switch.run @@ fun sw ->
      let socket_path = Filename.concat dir "dune.sock" in
      let server = Eio.Net.listen ~sw ~backlog:4 net (`Unix socket_path) in
      let progress = ref 0 in
      let successes = ref 0 in
      let failures = ref 0 in
      Eio.Fiber.fork ~sw (fun () ->
          let flow, _ = Eio.Net.accept ~sw server in
          let chan =
            T.eio_chan_create
              (flow
                :> [ `Generic | `Unix ] Eio.Net.stream_socket_ty Eio.Resource.t)
          in
          let step = ref 0 in
          let rec serve () =
            match T.eio_chan_read chan () with
            | None -> ()
            | Some _ ->
                incr step;
                let reply =
                  match !step with
                  | 1 | 2 -> Csexp.Atom "ok"
                  | 3 -> Csexp.Atom "I"
                  | 4 -> Csexp.Atom "6:Failed"
                  | 5 -> Csexp.Atom "7:Success"
                  | _ -> Csexp.Atom "ok"
                in
                T.eio_chan_write chan [ reply ] ();
                serve ()
          in
          (try serve () with _ -> ());
          T.eio_chan_close chan ());
      let stop_p, stop_u = Eio.Promise.create () in
      Eio.Fiber.fork ~sw (fun () ->
          Eio.Time.sleep clock 0.35;
          if not (Eio.Promise.is_resolved stop_p) then
            Eio.Promise.resolve stop_u ());
      T.run_direct_csexp_fallback ~sw ~net ~clock ~where:(`Unix socket_path)
        ~stop_p
        ~on_in_progress:(fun complete remaining failed ->
          incr progress;
          Alcotest.(check int) "progress complete" 0 complete;
          Alcotest.(check int) "progress remaining" 1 remaining;
          Alcotest.(check int) "progress failed" 0 failed)
        ~on_failed:(fun diags ->
          incr failures;
          Alcotest.(check int)
            "fallback failure has no diagnostics" 0 (List.length diags))
        ~on_success:(fun () -> incr successes);
      Alcotest.(check int) "fallback saw one progress event" 1 !progress;
      Alcotest.(check int) "fallback saw one failure event" 1 !failures;
      Alcotest.(check int) "fallback saw one success event" 1 !successes)

let test_environment_and_socket_helpers () =
  with_temp_dir "camavel_dev_env" (fun dir ->
      let app_root = Filename.concat dir "app" in
      mkdir_p app_root;
      let dev_dir = T.resolve_socket_dir ~app_root "" in
      Alcotest.(check string)
        "blank socket dir defaults under storage/dev"
        (Filename.concat app_root "storage/dev")
        dev_dir;
      Alcotest.(check bool)
        "default socket dir created" true
        (Sys.file_exists dev_dir && Sys.is_directory dev_dir);
      let perms = (Unix.stat dev_dir).Unix.st_perm land 0o777 in
      Alcotest.(check int) "socket dir is private" 0o700 perms;
      Alcotest.(check string)
        "relative socket dir anchored at app_root"
        (Filename.concat app_root "custom/dev")
        (T.resolve_socket_dir ~app_root "custom/dev");
      let absolute = Filename.concat dir "absolute/dev" in
      Alcotest.(check string)
        "absolute socket dir preserved" absolute
        (T.resolve_socket_dir ~app_root absolute);

      let long_root = Filename.concat dir (String.make 120 'x') in
      with_env_var "TMPDIR" (Some dir) (fun () ->
          let resolved = T.resolve_socket_dir ~app_root:long_root "" in
          Alcotest.(check bool)
            "long socket path falls back under TMPDIR" true
            (String.starts_with ~prefix:dir resolved);
          Alcotest.(check bool)
            "long socket fallback exists" true (Sys.file_exists resolved);
          Alcotest.(check bool)
            "long socket fallback uses cmv- prefix" true
            (contains_sub resolved "cmv-"));

      Alcotest.(check string)
        "strip_prefix removes matching prefix" "b/c"
        (T.strip_prefix "a/" "a/b/c");
      Alcotest.(check string)
        "strip_prefix keeps non-matching value" "b/c"
        (T.strip_prefix "a/" "b/c");
      let nested = Filename.concat dir "one/two/three" in
      T.mkdir_p 0o750 nested;
      Alcotest.(check bool)
        "mkdir_p creates nested path" true
        (Sys.file_exists nested && Sys.is_directory nested);

      Alcotest.(check (option string))
        "capture_first_line trims" (Some "hi")
        (T.run_capture_first_line "printf '  hi  \\n'");
      Alcotest.(check (option string))
        "capture_first_line empty output" None
        (T.run_capture_first_line "true");
      Alcotest.(check (option string))
        "capture_first_line missing command" None
        (T.run_capture_first_line "camavel-nonexistent-command-xyz");

      (match T.sample_rss_kb (Unix.getpid ()) with
      | Some kb -> Alcotest.(check bool) "own RSS is positive" true (kb > 0)
      | None -> Alcotest.fail "expected resident set size for current process");
      Alcotest.(check (option int))
        "invalid PID has no RSS" None
        (T.sample_rss_kb 2147483647);

      let key_a = T.generate_hex_app_key () in
      let key_b = T.generate_hex_app_key () in
      Alcotest.(check int) "app key is 32 bytes hex" 64 (String.length key_a);
      Alcotest.(check bool)
        "app key is hexadecimal" true
        (String.for_all
           (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false)
           key_a);
      Alcotest.(check bool) "app key is random" true (key_a <> key_b);

      let env_file = Filename.concat dir ".env" in
      write_file env_file "APP_KEY=0123456789abcdef\n";
      Alcotest.(check bool)
        "dotenv APP_KEY detected" true
        (T.dotenv_has_app_key env_file);
      write_file env_file "APP_KEY=\n";
      Alcotest.(check bool)
        "empty dotenv APP_KEY rejected" false
        (T.dotenv_has_app_key env_file);
      write_file env_file "OTHER=1\n";
      Alcotest.(check bool)
        "missing dotenv APP_KEY rejected" false
        (T.dotenv_has_app_key env_file);
      Alcotest.(check bool)
        "missing dotenv file rejected" false
        (T.dotenv_has_app_key (Filename.concat dir "absent.env"));
      Alcotest.(check bool)
        "dotenv directory rejected" false (T.dotenv_has_app_key dir);

      Alcotest.(check string)
        "exit status exited" "exited(7)"
        (T.format_exit_status (`Exited 7));
      Alcotest.(check string)
        "exit status signaled" "signaled(9)"
        (T.format_exit_status (`Signaled 9));

      let overrides = T.native_env_overrides () in
      List.iter
        (fun (key, value) ->
          Alcotest.(check bool)
            ("known native override key: " ^ key)
            true
            (List.mem key
               [ "LIBRARY_PATH"; "PKG_CONFIG_PATH"; "C_INCLUDE_PATH"; "PATH" ]);
          Alcotest.(check bool)
            ("native override value is non-empty: " ^ key)
            true
            (match value with Some v -> String.length v > 0 | None -> false))
        overrides);

  (* Stublib discovery and resolution. *)
  with_temp_dir "camavel_dev_stubs" (fun dir ->
      let dune_root = Filename.concat dir "project" in
      let build = Filename.concat dune_root "_build/default" in
      let stub_a = Filename.concat build "lib/a" in
      let stub_b = Filename.concat build "lib/b/c" in
      let plain = Filename.concat build "lib/plain" in
      mkdir_p stub_a;
      mkdir_p stub_b;
      mkdir_p plain;
      write_file (Filename.concat stub_a "dllfoo.so") "";
      write_file (Filename.concat stub_b "dllbar.dylib") "";
      write_file (Filename.concat plain "dllnot-stub.txt") "";
      let dirs = T.collect_build_stublib_dirs build [] in
      Alcotest.(check int) "two stublib dirs found" 2 (List.length dirs);
      Alcotest.(check bool) "so stublib found" true (List.mem stub_a dirs);
      Alcotest.(check bool) "dylib stublib found" true (List.mem stub_b dirs);
      Alcotest.(check bool) "plain dir ignored" false (List.mem plain dirs);

      let switch_prefix = Filename.concat dir "switch" in
      mkdir_p (Filename.concat switch_prefix "lib/stublibs");
      mkdir_p (Filename.concat switch_prefix "bin");
      write_file (Filename.concat switch_prefix "bin/ocamlrun") "";
      let existing_a = Filename.concat dir "existing-a" in
      let existing_b = Filename.concat dir "existing-b" in
      mkdir_p existing_a;
      mkdir_p existing_b;
      with_env_var "CAML_LD_LIBRARY_PATH"
        (Some (existing_a ^ ":" ^ existing_b ^ ":" ^ existing_a))
        (fun () ->
          with_env_var "OPAM_SWITCH_PREFIX" (Some switch_prefix) (fun () ->
              let path = T.resolve_stublibs_path ~dune_root () in
              let entries = String.split_on_char ':' path in
              Alcotest.(check bool)
                "existing stublib kept" true
                (List.mem existing_a entries);
              Alcotest.(check bool)
                "second existing stublib kept" true
                (List.mem existing_b entries);
              Alcotest.(check bool)
                "switch stublibs appended" true
                (List.mem
                   (Filename.concat switch_prefix "lib/stublibs")
                   entries);
              Alcotest.(check bool)
                "build stublibs appended" true (List.mem stub_a entries);
              Alcotest.(check int)
                "duplicate existing stublib deduplicated" 1
                (List.length (List.filter (String.equal existing_a) entries));
              Alcotest.(check (option string))
                "ocamlrun resolved from switch prefix"
                (Some (Filename.concat switch_prefix "bin/ocamlrun"))
                (T.resolve_ocamlrun ()))))

let () =
  Alcotest.run "test_dev_supervisor_seams"
    [
      ( "csexp",
        [
          Alcotest.test_case "channel read/write, malformed, and close" `Quick
            test_csexp_channels;
        ] );
      ( "sse",
        [
          Alcotest.test_case "subscribe, fan-out, unsubscribe, close" `Quick
            test_sse_hub;
        ] );
      ( "request_helpers",
        [
          Alcotest.test_case "chunked body and header safety" `Quick
            test_request_helpers;
        ] );
      ( "forwarding",
        [
          Alcotest.test_case
            "Unix socket forwarding framing, chunking, and unsafe bytes" `Quick
            test_forward_over_unix_socket;
        ] );
      ( "dune_rpc",
        [
          Alcotest.test_case "Dune RPC endpoint discovery" `Quick
            test_dune_where_discovery;
          Alcotest.test_case "direct csexp fallback callbacks" `Quick
            test_direct_csexp_fallback;
        ] );
      ( "environment",
        [
          Alcotest.test_case
            "socket dirs, stublibs, app keys, dotenv, and process sampling"
            `Quick test_environment_and_socket_helpers;
        ] );
    ]
