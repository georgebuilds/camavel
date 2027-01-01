(* MIT License. Unit and loopback HTTP/1.1 integration tests for Camavel_http.Static. *)

module Http = Camavel_http
module Static = Camavel_http.Static
module Client = Camavel_http.Client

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
          Http.Server.serve_socket ~sw ~clock ~config:Http.Server.Config.default
            ~stop ~socket:sock handler));
  Fun.protect
    ~finally:(fun () ->
      Eio.Promise.resolve wake_stop ();
      Eio.Promise.await server_done)
    (fun () -> fn ~port ~net ~clock)

let counter = Atomic.make 0

let with_temp_tree ~env fn =
  let fs = Eio.Stdenv.fs env in
  let id = Atomic.fetch_and_add counter 1 in
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel-static-test-%d-%d" (Unix.getpid ()) id)
  in
  let base_path = Eio.Path.(fs / dir) in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o755 base_path;
  Fun.protect
    ~finally:(fun () ->
      try Eio.Path.rmtree ~missing_ok:true base_path with _ -> ())
    (fun () -> fn ~fs ~base_dir:dir)

let write_file path data =
  let parent = Filename.dirname path in
  let rec mkdir_p d =
    if Sys.file_exists d then ()
    else (
      mkdir_p (Filename.dirname d);
      try Unix.mkdir d 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  mkdir_p parent;
  Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc data)

let make_deterministic_bytes len =
  Bytes.init len (fun i -> Char.chr (((i * 31) + (i / 257 * 17) + 7) land 0xff))
  |> Bytes.to_string

module Counting_sink = struct
  type t = {
    buf : Buffer.t;
    mutable chunk_count : int;
    mutable max_chunk : int;
  }

  let single_write t bufs =
    let total = ref 0 in
    List.iter
      (fun cs ->
        let n = Cstruct.length cs in
        if n > 0 then (
          t.chunk_count <- t.chunk_count + 1;
          if n > t.max_chunk then t.max_chunk <- n;
          Buffer.add_string t.buf (Cstruct.to_string cs);
          total := !total + n))
      bufs;
    !total

  let copy t ~src =
    let tmp = Cstruct.create 16384 in
    let rec loop () =
      match Eio.Flow.single_read src tmp with
      | n ->
          if n > 0 then ignore (single_write t [ Cstruct.sub tmp 0 n ]);
          loop ()
      | exception End_of_file -> ()
    in
    loop ()
end

let counting_sink_ops = Eio.Flow.Pi.sink (module Counting_sink)

let make_counting_sink () =
  let state =
    { Counting_sink.buf = Buffer.create 4096; chunk_count = 0; max_chunk = 0 }
  in
  let sink : Eio.Flow.sink_ty Eio.Resource.t =
    Eio.Resource.T (state, counting_sink_ops)
  in
  (state, sink)

let test_mime_types () =
  let cases =
    [
      ("audio/theme.ogg", "audio/ogg");
      ("audio/THEME.OGG", "audio/ogg");
      ("audio/voice.opus", "audio/ogg");
      ("audio/track.mp3", "audio/mpeg");
      ("audio/sfx.wav", "audio/wav");
      ("img/hero.webp", "image/webp");
      ("img/icon.svg", "image/svg+xml");
      ("img/sprite.png", "image/png");
      ("img/photo.jpg", "image/jpeg");
      ("img/photo.JPEG", "image/jpeg");
      ("favicon.ico", "image/x-icon");
      ("fonts/bangers.woff2", "font/woff2");
      ("fonts/bangers.woff", "font/woff");
      ("fonts/bangers.ttf", "font/ttf");
      ("wasm/game.wasm", "application/wasm");
      ("build/app.js", "text/javascript; charset=utf-8");
      ("build/app.mjs", "text/javascript; charset=utf-8");
      ("build/app.css", "text/css; charset=utf-8");
      ("index.html", "text/html; charset=utf-8");
      ("data.json", "application/json; charset=utf-8");
      ("site.webmanifest", "application/manifest+json; charset=utf-8");
      ("video/clip.mp4", "video/mp4");
      ("video/clip.webm", "video/webm");
      ("README", "application/octet-stream");
      ("archive.unknownext", "application/octet-stream");
      (".hiddenfile", "application/octet-stream");
    ]
  in
  List.iter
    (fun (path, expected) ->
      Alcotest.(check string)
        ("mime for " ^ path) expected
        (Static.mime_type_of_path path))
    cases;
  Alcotest.(check string)
    "custom override with dot" "application/x-custom"
    (Static.mime_type_of_path
       ~extra:[ (".ogg", "application/x-custom") ]
       "track.ogg");
  Alcotest.(check string)
    "custom override without dot" "text/x-glsl"
    (Static.mime_type_of_path
       ~extra:[ ("glsl", "text/x-glsl") ]
       "shaders/bloom.GLSL")

let test_byte_range_parser_and_resolver () =
  let open Static.Byte_range in
  let check_parse ~label raw expected =
    let actual = Static.Byte_range.parse_single raw in
    let show = function
      | `Ignore -> "Ignore"
      | `Unsatisfiable -> "Unsatisfiable"
      | `Range (Static.Byte_range.Bounded { start; end_ }) ->
          Printf.sprintf "Bounded(%Ld,%Ld)" start end_
      | `Range (Static.Byte_range.From s) -> Printf.sprintf "From(%Ld)" s
      | `Range (Static.Byte_range.Suffix s) -> Printf.sprintf "Suffix(%Ld)" s
    in
    Alcotest.(check string) label (show expected) (show actual)
  in
  check_parse ~label:"bounded" "bytes=0-9"
    (`Range (Bounded { start = 0L; end_ = 9L }));
  check_parse ~label:"case-insensitive unit" "BYTES=10-20"
    (`Range (Bounded { start = 10L; end_ = 20L }));
  check_parse ~label:"open-ended" "bytes=50-" (`Range (From 50L));
  check_parse ~label:"suffix" "bytes=-128" (`Range (Suffix 128L));
  check_parse ~label:"multi-range ignored" "bytes=0-10, 20-30" `Ignore;
  check_parse ~label:"non-bytes unit ignored" "items=0-5" `Ignore;
  check_parse ~label:"inverted bounds" "bytes=50-20" `Unsatisfiable;
  check_parse ~label:"zero suffix" "bytes=-0" `Unsatisfiable;
  check_parse ~label:"bare dash" "bytes=-" `Unsatisfiable;
  check_parse ~label:"empty spec" "bytes=" `Unsatisfiable;
  check_parse ~label:"non-numeric" "bytes=abc-def" `Unsatisfiable;
  check_parse ~label:"extra dash" "bytes=1-2-3" `Unsatisfiable;
  check_parse ~label:"underscore rejected" "bytes=1_0-20" `Unsatisfiable;
  check_parse ~label:"plus sign rejected" "bytes=+0-10" `Unsatisfiable;
  check_parse ~label:"missing equals" "garbage" `Unsatisfiable;

  (* Resolve against total = 100L *)
  let check_resolve ~label ~total spec expected =
    match (Static.Byte_range.resolve ~total spec, expected) with
    | Ok r, Ok (s, e) ->
        Alcotest.(check int64) (label ^ " start") s r.start;
        Alcotest.(check int64) (label ^ " end") e r.end_;
        Alcotest.(check int64) (label ^ " total") total r.total
    | Error `Unsatisfiable, Error () -> ()
    | Ok _, Error () -> Alcotest.fail (label ^ ": expected Unsatisfiable")
    | Error `Unsatisfiable, Ok _ ->
        Alcotest.fail (label ^ ": unexpected Unsatisfiable")
  in
  check_resolve ~label:"bounded normal" ~total:100L
    (Bounded { start = 0L; end_ = 9L })
    (Ok (0L, 9L));
  check_resolve ~label:"bounded clamped" ~total:100L
    (Bounded { start = 90L; end_ = 500L })
    (Ok (90L, 99L));
  check_resolve ~label:"bounded out of bounds" ~total:100L
    (Bounded { start = 100L; end_ = 120L })
    (Error ());
  check_resolve ~label:"from middle" ~total:100L (From 50L) (Ok (50L, 99L));
  check_resolve ~label:"from eof" ~total:100L (From 100L) (Error ());
  check_resolve ~label:"suffix normal" ~total:100L (Suffix 20L) (Ok (80L, 99L));
  check_resolve ~label:"suffix larger than file" ~total:100L (Suffix 500L)
    (Ok (0L, 99L));
  check_resolve ~label:"empty file bounded" ~total:0L
    (Bounded { start = 0L; end_ = 0L })
    (Error ());
  check_resolve ~label:"empty file from" ~total:0L (From 0L) (Error ());
  check_resolve ~label:"empty file suffix" ~total:0L (Suffix 5L) (Error ());

  Alcotest.(check string)
    "content-range header" "bytes 0-9/100"
    (Static.Byte_range.content_range_header
       { start = 0L; end_ = 9L; total = 100L });
  Alcotest.(check string)
    "unsatisfiable header" "bytes */100"
    (Static.Byte_range.unsatisfiable_content_range ~total:100L)

let test_etag_matching () =
  let weak =
    Static.Etag.make_weak ~size:1024L ~mtime:1700000000.5 ~ino:42L ()
  in
  Alcotest.(check bool)
    "weak starts with W/\"" true
    (String.starts_with ~prefix:"W/\"" weak);
  let strong = Static.Etag.make_strong_sha256 "abcdef0123456789" in
  Alcotest.(check string) "strong quoted" "\"abcdef0123456789\"" strong;

  Alcotest.(check bool)
    "INM exact weak" true
    (Static.Etag.matches_if_none_match ~header_value:weak ~etag:weak);
  Alcotest.(check bool)
    "INM weak comparison strips W/" true
    (Static.Etag.matches_if_none_match ~header_value:"\"abcdef0123456789\""
       ~etag:"W/\"abcdef0123456789\"");
  Alcotest.(check bool)
    "INM strong vs weak" true
    (Static.Etag.matches_if_none_match ~header_value:"W/\"abcdef0123456789\""
       ~etag:strong);
  Alcotest.(check bool)
    "INM comma list" true
    (Static.Etag.matches_if_none_match
       ~header_value:"\"other\", W/\"abcdef0123456789\", \"third\"" ~etag:strong);
  Alcotest.(check bool)
    "INM quoted comma" true
    (Static.Etag.matches_if_none_match ~header_value:"\"a,b\", \"c\""
       ~etag:"\"a,b\"");
  Alcotest.(check bool)
    "INM wildcard" true
    (Static.Etag.matches_if_none_match ~header_value:"*" ~etag:weak);
  Alcotest.(check bool)
    "INM mismatch" false
    (Static.Etag.matches_if_none_match ~header_value:"\"different\""
       ~etag:strong);
  Alcotest.(check bool)
    "INM rejects lowercase w/" false
    (Static.Etag.matches_if_none_match ~header_value:"w/\"abcdef0123456789\""
       ~etag:strong);

  Alcotest.(check bool)
    "If-Range strong exact" true
    (Static.Etag.matches_if_range ~header_value:strong ~etag:strong);
  Alcotest.(check bool)
    "If-Range rejects weak server etag" false
    (Static.Etag.matches_if_range ~header_value:weak ~etag:weak);
  Alcotest.(check bool)
    "If-Range rejects weak client header" false
    (Static.Etag.matches_if_range ~header_value:("W/" ^ strong) ~etag:strong);
  Alcotest.(check bool)
    "If-Range mismatch" false
    (Static.Etag.matches_if_range ~header_value:"\"other\"" ~etag:strong)

let test_config_validation () =
  Eio_main.run @@ fun env ->
  let fs = Eio.Stdenv.fs env in
  let raises label f =
    match f () with
    | _ -> Alcotest.fail (label ^ " was accepted")
    | exception Invalid_argument _ -> ()
  in
  raises "empty root" (fun () -> ignore (Static.Config.make ~fs ~root:"" ()));
  raises "NUL root" (fun () ->
      ignore (Static.Config.make ~fs ~root:"a\000b" ()));
  raises "zero chunk size" (fun () ->
      ignore (Static.Config.make ~fs ~root:"." ~chunk_size:0 ()));
  raises "CRLF cache control" (fun () ->
      ignore
        (Static.Config.make ~fs ~root:"."
           ~default_cache_control:(Some "public\r\nX-Evil: 1") ()));
  raises "CRLF mime type" (fun () ->
      ignore
        (Static.Config.make ~fs ~root:"."
           ~mime_types:[ (".foo", "text/plain\r\nX-Evil: 1") ]
           ()));
  raises "ETag CRLF" (fun () ->
      ignore (Static.Etag.make_strong_sha256 "abc\r\ndef"));
  let cfg =
    Static.Config.make ~fs ~root:"." ~url_prefix:"static" ~chunk_size:1024
      ~mime_types:[ (".foo", "text/x-foo") ]
      ()
  in
  ignore (Static.create cfg)

let test_traversal_symlink_and_dotfile_defense () =
  Eio_main.run @@ fun env ->
  with_temp_tree ~env @@ fun ~fs ~base_dir ->
  let outside_dir = Filename.concat base_dir "outside" in
  let public_dir = Filename.concat base_dir "public" in
  write_file (Filename.concat outside_dir "secret.txt") "TOP_SECRET_OUTSIDE";
  write_file (Filename.concat public_dir "ok.txt") "hello public";
  write_file (Filename.concat public_dir "sub/nested.txt") "nested ok";
  write_file (Filename.concat public_dir "space name.txt") "spaces ok";
  write_file (Filename.concat public_dir ".env") "APP_KEY=secret";
  write_file
    (Filename.concat public_dir "build/.vite/manifest.json")
    "{\"entry\":true}";
  write_file
    (Filename.concat public_dir "build/manifest.json")
    "{\"legacy\":true}";
  Unix.symlink
    (Filename.concat outside_dir "secret.txt")
    (Filename.concat public_dir "escape_file.txt");
  Unix.symlink "ok.txt" (Filename.concat public_dir "internal_link.txt");
  Unix.symlink outside_dir (Filename.concat public_dir "escape_dir");
  Unix.symlink "sub" (Filename.concat public_dir "internal_dir_link");

  let static =
    Static.make ~fs ~root:public_dir ~url_prefix:"/" ~deny_dotfiles:true
      ~deny_path:(fun rel -> String.equal rel "build/manifest.json")
      ()
  in
  let handler = Static.handler static in
  let mw_fallthrough =
    Static.middleware ~fallthrough:true static (fun _req ->
        Http.Response.text Http.Status.ok "FALLTHROUGH")
  in

  let assert_blocked target =
    let req = Http.Request.make_test Http.Method.GET target in
    let r1 = handler req in
    Alcotest.(check int)
      ("handler blocks " ^ target)
      Http.Status.not_found (Http.Response.status r1);
    Alcotest.(check string)
      ("handler empty body " ^ target)
      ""
      (Http.Response.body_string r1);
    let r2 = mw_fallthrough req in
    Alcotest.(check int)
      ("middleware blocks " ^ target)
      Http.Status.not_found (Http.Response.status r2)
  in
  List.iter assert_blocked
    [
      "/../outside/secret.txt";
      "/%2e%2e/outside/secret.txt";
      "/%2E%2E/outside/secret.txt";
      "/sub/../../outside/secret.txt";
      "/sub/..%2f..%2foutside/secret.txt";
      "/..%5coutside/secret.txt";
      "/ok.txt%00.png";
      "/sub\\nested.txt";
      "/%ZZinvalid";
      "/sub//nested.txt";
      "/.env";
      "/build/.vite/manifest.json";
      "/build/manifest.json";
      "/escape_file.txt";
      "/internal_link.txt";
      "/escape_dir/secret.txt";
      "/internal_dir_link/nested.txt";
    ];

  (* Legitimate files work, including percent-encoded space *)
  let r_ok = handler (Http.Request.make_test Http.Method.GET "/ok.txt") in
  Alcotest.(check int) "ok.txt 200" Http.Status.ok (Http.Response.status r_ok);
  Alcotest.(check string)
    "ok.txt body" "hello public"
    (Http.Response.body_string r_ok);

  let r_space =
    handler (Http.Request.make_test Http.Method.GET "/space%20name.txt")
  in
  Alcotest.(check int)
    "space name 200" Http.Status.ok
    (Http.Response.status r_space);
  Alcotest.(check string)
    "space name body" "spaces ok"
    (Http.Response.body_string r_space);

  (* Missing file and directory pass through in fallthrough middleware, 404 in handler *)
  let r_miss_mw =
    mw_fallthrough (Http.Request.make_test Http.Method.GET "/posts/123")
  in
  Alcotest.(check string)
    "missing falls through" "FALLTHROUGH"
    (Http.Response.body_string r_miss_mw);
  let r_dir_mw =
    mw_fallthrough (Http.Request.make_test Http.Method.GET "/sub/")
  in
  Alcotest.(check string)
    "directory falls through" "FALLTHROUGH"
    (Http.Response.body_string r_dir_mw);
  let r_dir_h = handler (Http.Request.make_test Http.Method.GET "/sub") in
  Alcotest.(check int)
    "directory 404 in handler" Http.Status.not_found
    (Http.Response.status r_dir_h)

let test_cache_rules_etag_modes_prefix_and_methods () =
  Eio_main.run @@ fun env ->
  with_temp_tree ~env @@ fun ~fs ~base_dir ->
  let public_dir = Filename.concat base_dir "public" in
  write_file (Filename.concat public_dir "build/app.js") "console.log(1);";
  write_file (Filename.concat public_dir "audio/song.ogg") "OggS_payload";
  write_file (Filename.concat public_dir "img/logo.webp") "RIFFWEBP";
  write_file (Filename.concat public_dir "empty.txt") "";

  let static =
    Static.make ~fs ~root:public_dir ~url_prefix:"/static"
      ~etag:Static.Etag.Strong
      ~cache_rules:
        [
          Static.Cache_rule.prefix "build/"
            "public, max-age=31536000, immutable";
          Static.Cache_rule.extension ".ogg" "public, max-age=86400";
          Static.Cache_rule.content_type_prefix "image/"
            "public, max-age=604800";
        ]
      ~default_cache_control:(Some "public, max-age=60") ()
  in
  let strict_mw =
    Static.middleware ~fallthrough:false static (fun _ ->
        Http.Response.text Http.Status.ok "NEXT")
  in

  (* Outside prefix passes through even with fallthrough:false *)
  let r_out =
    strict_mw (Http.Request.make_test Http.Method.GET "/static-other/app.js")
  in
  Alcotest.(check string)
    "outside prefix" "NEXT"
    (Http.Response.body_string r_out);

  (* Inside prefix with POST returns 405 with Allow: GET, HEAD *)
  let r_post =
    strict_mw (Http.Request.make_test Http.Method.POST "/static/build/app.js")
  in
  Alcotest.(check int)
    "POST 405" Http.Status.method_not_allowed
    (Http.Response.status r_post);
  Alcotest.(check (option string))
    "Allow header" (Some "GET, HEAD")
    (Http.Response.header r_post "Allow");

  (* Prefix cache rule + strong SHA-256 ETag *)
  let r_js =
    strict_mw (Http.Request.make_test Http.Method.GET "/static/build/app.js")
  in
  Alcotest.(check int) "js 200" Http.Status.ok (Http.Response.status r_js);
  Alcotest.(check (option string))
    "js cache rule" (Some "public, max-age=31536000, immutable")
    (Http.Response.header r_js "Cache-Control");
  let expected_sha =
    Printf.sprintf "\"%s\""
      Digestif.SHA256.(digest_string "console.log(1);" |> to_hex)
  in
  Alcotest.(check (option string))
    "strong ETag matches SHA-256" (Some expected_sha)
    (Http.Response.header r_js "ETag");

  (* Extension cache rule + audio/ogg MIME *)
  let r_ogg =
    strict_mw (Http.Request.make_test Http.Method.GET "/static/audio/song.ogg")
  in
  Alcotest.(check (option string))
    "ogg MIME" (Some "audio/ogg")
    (Http.Response.header r_ogg "Content-Type");
  Alcotest.(check (option string))
    "ogg cache rule" (Some "public, max-age=86400")
    (Http.Response.header r_ogg "Cache-Control");

  (* Content-Type prefix cache rule *)
  let r_webp =
    strict_mw (Http.Request.make_test Http.Method.GET "/static/img/logo.webp")
  in
  Alcotest.(check (option string))
    "webp MIME" (Some "image/webp")
    (Http.Response.header r_webp "Content-Type");
  Alcotest.(check (option string))
    "webp cache rule" (Some "public, max-age=604800")
    (Http.Response.header r_webp "Cache-Control");

  (* Default cache rule + empty 0-byte file *)
  let r_empty =
    strict_mw (Http.Request.make_test Http.Method.GET "/static/empty.txt")
  in
  Alcotest.(check int) "empty 200" Http.Status.ok (Http.Response.status r_empty);
  Alcotest.(check (option string))
    "empty content-length 0" (Some "0")
    (Http.Response.header r_empty "Content-Length");
  Alcotest.(check (option string))
    "empty default cache-control" (Some "public, max-age=60")
    (Http.Response.header r_empty "Cache-Control");
  Alcotest.(check string) "empty body" "" (Http.Response.body_string r_empty);

  let r_empty_range =
    strict_mw
      (Http.Request.make_test
         ~headers:[ ("Range", "bytes=0-0") ]
         Http.Method.GET "/static/empty.txt")
  in
  Alcotest.(check int)
    "empty range 416" Http.Status.range_not_satisfiable
    (Http.Response.status r_empty_range);
  Alcotest.(check (option string))
    "empty range Content-Range" (Some "bytes */0")
    (Http.Response.header r_empty_range "Content-Range");

  (* Disabled ETag mode omits ETag and ignores If-None-Match *)
  let no_etag =
    Static.make ~fs ~root:public_dir ~etag:Static.Etag.Disabled
      ~default_cache_control:None ()
  in
  let r_no_etag =
    Static.handler no_etag
      (Http.Request.make_test
         ~headers:[ ("If-None-Match", "*") ]
         Http.Method.GET "/audio/song.ogg")
  in
  Alcotest.(check int)
    "disabled etag serves 200 even with INM *" Http.Status.ok
    (Http.Response.status r_no_etag);
  Alcotest.(check (option string))
    "no ETag header" None
    (Http.Response.header r_no_etag "ETag");
  Alcotest.(check (option string))
    "no Cache-Control when None" None
    (Http.Response.header r_no_etag "Cache-Control");

  (* Missing root directory degrades cleanly without throwing *)
  let missing_static =
    Static.make ~fs ~root:(Filename.concat base_dir "does-not-exist") ()
  in
  Alcotest.(check (option int))
    "missing root returns None from try_serve" None
    (Option.map Http.Response.status
       (Static.try_serve missing_static
          (Http.Request.make_test Http.Method.GET "/anything.js")));

  (* Composing Static inside Security.middleware preserves Cache-Control even with Cookie *)
  let sec_cfg : Http.Security.config =
    {
      trusted_proxies = Http.Trusted_proxy.none;
      headers = Http.Security.Headers_policy.default ();
      default_max_body_bytes = 65_536;
      leak_guard = Http.Security.Response_leak_guard.disabled;
    }
  in
  let secured_static =
    Http.Security.middleware sec_cfg (Static.handler static)
  in
  let r_sec_audio =
    secured_static
      (Http.Request.make_test
         ~headers:[ ("Cookie", "camavel_session=abc123") ]
         Http.Method.GET "/static/audio/song.ogg")
  in
  Alcotest.(check int)
    "secured audio 200" Http.Status.ok
    (Http.Response.status r_sec_audio);
  Alcotest.(check (option string))
    "secured audio preserves Cache-Control" (Some "public, max-age=86400")
    (Http.Response.header r_sec_audio "Cache-Control");

  (* Config validation *)
  Alcotest.check_raises "empty root rejected"
    (Invalid_argument
       "Camavel_http.Static.Config.make: root must be a non-empty path without \
        NUL bytes") (fun () -> ignore (Static.Config.make ~fs ~root:"   " ()));
  Alcotest.check_raises "zero chunk_size rejected"
    (Invalid_argument
       "Camavel_http.Static.Config.make: chunk_size must be positive")
    (fun () ->
      ignore (Static.Config.make ~fs ~root:public_dir ~chunk_size:0 ()));
  Alcotest.check_raises "CRLF cache-control rejected"
    (Invalid_argument
       "Camavel_http.Static: unsafe control characters in default_cache_control")
    (fun () ->
      ignore
        (Static.Config.make ~fs ~root:public_dir
           ~default_cache_control:(Some "public\r\nX-Injected: 1") ()))

let test_streaming_64kib_chunks () =
  Eio_main.run @@ fun env ->
  with_temp_tree ~env @@ fun ~fs ~base_dir ->
  let public_dir = Filename.concat base_dir "public" in
  let total_len = 225_280 in
  let payload = make_deterministic_bytes total_len in
  write_file (Filename.concat public_dir "audio/big.ogg") payload;

  let static = Static.make ~fs ~root:public_dir () in
  let resp =
    Static.handler static
      (Http.Request.make_test Http.Method.GET "/audio/big.ogg")
  in
  Alcotest.(check int) "200 OK" Http.Status.ok (Http.Response.status resp);
  (match Http.Response.body resp with
  | Http.Body.Stream { length = Some len; write } ->
      Alcotest.(check int64) "stream length" (Int64.of_int total_len) len;
      let state, sink = make_counting_sink () in
      write sink;
      Alcotest.(check bool)
        "streamed in multiple chunks (>= 4 for 220 KiB)" true
        (state.chunk_count >= 4);
      Alcotest.(check bool)
        "each chunk <= 64 KiB" true
        (state.max_chunk <= Static.default_chunk_size);
      Alcotest.(check string)
        "full payload integrity" payload
        (Buffer.contents state.buf)
  | _ -> Alcotest.fail "Expected Body.Stream with exact int64 length");

  (* Partial range spanning 3 x 64 KiB chunks *)
  let start = 65_530 in
  let end_ = 196_620 in
  let expected_slice = String.sub payload start (end_ - start + 1) in
  let r_part =
    Static.handler static
      (Http.Request.make_test
         ~headers:[ ("Range", Printf.sprintf "bytes=%d-%d" start end_) ]
         Http.Method.GET "/audio/big.ogg")
  in
  Alcotest.(check int)
    "206 Partial Content" Http.Status.partial_content
    (Http.Response.status r_part);
  match Http.Response.body r_part with
  | Http.Body.Stream { length = Some len; write } ->
      Alcotest.(check int64)
        "partial stream length"
        (Int64.of_int (String.length expected_slice))
        len;
      let state, sink = make_counting_sink () in
      write sink;
      Alcotest.(check bool)
        "partial streamed in multiple chunks" true (state.chunk_count >= 2);
      Alcotest.(check bool)
        "partial chunk <= 64 KiB" true
        (state.max_chunk <= Static.default_chunk_size);
      Alcotest.(check string)
        "partial slice exact bytes" expected_slice
        (Buffer.contents state.buf)
  | _ -> Alcotest.fail "Expected Body.Stream for 206 Partial Content"

let test_http_integration_ranges_etag_head_and_keepalive () =
  Eio_main.run @@ fun env ->
  with_temp_tree ~env @@ fun ~fs ~base_dir ->
  let outside_dir = Filename.concat base_dir "outside" in
  let public_dir = Filename.concat base_dir "public" in
  let total_len = 225_280 in
  let ogg_bytes = make_deterministic_bytes total_len in
  write_file (Filename.concat outside_dir "secret.txt") "SECRET";
  write_file (Filename.concat public_dir "audio/soundtrack.ogg") ogg_bytes;
  write_file (Filename.concat public_dir "fonts/ui.woff2") "wOF2_font_bytes";
  Unix.symlink
    (Filename.concat outside_dir "secret.txt")
    (Filename.concat public_dir "leak.txt");

  let weak_static =
    Static.make ~fs ~root:public_dir ~url_prefix:"/" ~etag:Static.Etag.Weak
      ~cache_rules:
        [
          Static.Cache_rule.content_type_prefix "audio/" "public, max-age=86400";
        ]
      ()
  in
  let strong_static =
    Static.make ~fs ~root:public_dir ~url_prefix:"/strong"
      ~etag:Static.Etag.Strong ()
  in
  let app =
    Static.middleware ~fallthrough:true strong_static
      (Static.handler weak_static)
  in

  with_loopback_server ~env app @@ fun ~port ~net ~clock ->
  let client =
    Client.make ~net ~clock
      ~base_url:(Printf.sprintf "http://127.0.0.1:%d" port)
      ()
  in

  (* 1. Full GET of 220 KiB audio/ogg file *)
  let r_full = Result.get_ok (Client.get client "/audio/soundtrack.ogg") in
  Alcotest.(check int) "GET 200" Http.Status.ok r_full.status;
  Alcotest.(check (option string))
    "Content-Type audio/ogg" (Some "audio/ogg")
    (Http.Headers.get r_full.headers "Content-Type");
  Alcotest.(check (option string))
    "Accept-Ranges bytes" (Some "bytes")
    (Http.Headers.get r_full.headers "Accept-Ranges");
  Alcotest.(check (option string))
    "Cache-Control audio rule" (Some "public, max-age=86400")
    (Http.Headers.get r_full.headers "Cache-Control");
  Alcotest.(check string) "full body matches 220 KiB" ogg_bytes r_full.body;
  let etag =
    match Http.Headers.get r_full.headers "ETag" with
    | Some e -> e
    | None -> Alcotest.fail "Expected ETag header on 200 OK"
  in

  (* 2. HEAD returns metadata and full Content-Length with empty body *)
  let r_head = Result.get_ok (Client.head client "/audio/soundtrack.ogg") in
  Alcotest.(check int) "HEAD 200" Http.Status.ok r_head.status;
  Alcotest.(check (option string))
    "HEAD Content-Length"
    (Some (string_of_int total_len))
    (Http.Headers.get r_head.headers "Content-Length");
  Alcotest.(check (option string))
    "HEAD ETag matches" (Some etag)
    (Http.Headers.get r_head.headers "ETag");
  Alcotest.(check string) "HEAD empty body" "" r_head.body;

  (* 3. HEAD ignores Range per RFC 9110 §14.2 *)
  let r_head_range =
    Result.get_ok
      (Client.head client
         ~headers:[ ("Range", "bytes=0-9") ]
         "/audio/soundtrack.ogg")
  in
  Alcotest.(check int) "HEAD with Range 200" Http.Status.ok r_head_range.status;
  Alcotest.(check (option string))
    "HEAD with Range keeps full Content-Length"
    (Some (string_of_int total_len))
    (Http.Headers.get r_head_range.headers "Content-Length");

  (* 4. If-None-Match -> 304 Not Modified (even if Range is also present) *)
  let r_304 =
    Result.get_ok
      (Client.get client
         ~headers:[ ("If-None-Match", etag); ("Range", "bytes=0-15") ]
         "/audio/soundtrack.ogg")
  in
  Alcotest.(check int) "304 Not Modified" Http.Status.not_modified r_304.status;
  Alcotest.(check (option string))
    "304 keeps ETag" (Some etag)
    (Http.Headers.get r_304.headers "ETag");
  Alcotest.(check (option string))
    "304 keeps Cache-Control" (Some "public, max-age=86400")
    (Http.Headers.get r_304.headers "Cache-Control");
  Alcotest.(check string) "304 empty body" "" r_304.body;

  (* 5. Bounded 206 range *)
  let r_bounded =
    Result.get_ok
      (Client.get client
         ~headers:[ ("Range", "bytes=0-1023") ]
         "/audio/soundtrack.ogg")
  in
  Alcotest.(check int)
    "bounded 206" Http.Status.partial_content r_bounded.status;
  Alcotest.(check (option string))
    "bounded Content-Range"
    (Some (Printf.sprintf "bytes 0-1023/%d" total_len))
    (Http.Headers.get r_bounded.headers "Content-Range");
  Alcotest.(check (option string))
    "bounded Content-Length" (Some "1024")
    (Http.Headers.get r_bounded.headers "Content-Length");
  Alcotest.(check string)
    "bounded exact bytes"
    (String.sub ogg_bytes 0 1024)
    r_bounded.body;

  (* 6. Open-ended 206 range *)
  let open_start = 200_000 in
  let r_open =
    Result.get_ok
      (Client.get client
         ~headers:[ ("Range", Printf.sprintf "bytes=%d-" open_start) ]
         "/audio/soundtrack.ogg")
  in
  Alcotest.(check int) "open 206" Http.Status.partial_content r_open.status;
  Alcotest.(check (option string))
    "open Content-Range"
    (Some (Printf.sprintf "bytes %d-%d/%d" open_start (total_len - 1) total_len))
    (Http.Headers.get r_open.headers "Content-Range");
  Alcotest.(check string)
    "open exact bytes"
    (String.sub ogg_bytes open_start (total_len - open_start))
    r_open.body;

  (* 7. Suffix 206 range *)
  let r_suffix =
    Result.get_ok
      (Client.get client
         ~headers:[ ("Range", "bytes=-4096") ]
         "/audio/soundtrack.ogg")
  in
  Alcotest.(check int) "suffix 206" Http.Status.partial_content r_suffix.status;
  Alcotest.(check (option string))
    "suffix Content-Range"
    (Some
       (Printf.sprintf "bytes %d-%d/%d" (total_len - 4096) (total_len - 1)
          total_len))
    (Http.Headers.get r_suffix.headers "Content-Range");
  Alcotest.(check string)
    "suffix exact bytes"
    (String.sub ogg_bytes (total_len - 4096) 4096)
    r_suffix.body;

  (* 8. Clamped bounded 206 range *)
  let r_clamped =
    Result.get_ok
      (Client.get client
         ~headers:[ ("Range", "bytes=225000-999999") ]
         "/audio/soundtrack.ogg")
  in
  Alcotest.(check int)
    "clamped 206" Http.Status.partial_content r_clamped.status;
  Alcotest.(check (option string))
    "clamped Content-Range"
    (Some (Printf.sprintf "bytes 225000-%d/%d" (total_len - 1) total_len))
    (Http.Headers.get r_clamped.headers "Content-Range");
  Alcotest.(check string)
    "clamped exact bytes"
    (String.sub ogg_bytes 225_000 280)
    r_clamped.body;

  (* 9. 416 Range Not Satisfiable cases *)
  List.iter
    (fun (label, range_hdr) ->
      let r =
        Result.get_ok
          (Client.get client
             ~headers:[ ("Range", range_hdr) ]
             "/audio/soundtrack.ogg")
      in
      Alcotest.(check int)
        (label ^ " 416") Http.Status.range_not_satisfiable r.status;
      Alcotest.(check (option string))
        (label ^ " Content-Range")
        (Some (Printf.sprintf "bytes */%d" total_len))
        (Http.Headers.get r.headers "Content-Range");
      Alcotest.(check string) (label ^ " empty body") "" r.body)
    [
      ("past eof", Printf.sprintf "bytes=%d-" total_len);
      ("inverted", "bytes=100-50");
      ("zero suffix", "bytes=-0");
      ("malformed", "bytes=not-a-range");
    ];

  (* 10. Multi-range and unknown unit fall back to full 200 OK *)
  let r_multi =
    Result.get_ok
      (Client.get client
         ~headers:[ ("Range", "bytes=0-10, 20-30") ]
         "/fonts/ui.woff2")
  in
  Alcotest.(check int) "multi-range -> 200" Http.Status.ok r_multi.status;
  Alcotest.(check (option string))
    "woff2 MIME" (Some "font/woff2")
    (Http.Headers.get r_multi.headers "Content-Type");
  Alcotest.(check string) "multi-range full body" "wOF2_font_bytes" r_multi.body;

  let r_unit =
    Result.get_ok
      (Client.get client ~headers:[ ("Range", "items=0-5") ] "/fonts/ui.woff2")
  in
  Alcotest.(check int) "unknown unit -> 200" Http.Status.ok r_unit.status;
  Alcotest.(check string) "unknown unit full body" "wOF2_font_bytes" r_unit.body;

  (* 11. Strong ETag + If-Range honored on match, ignored on mismatch *)
  let r_strong = Result.get_ok (Client.get client "/strong/fonts/ui.woff2") in
  let strong_etag = Option.get (Http.Headers.get r_strong.headers "ETag") in
  let r_if_range_ok =
    Result.get_ok
      (Client.get client
         ~headers:[ ("Range", "bytes=0-3"); ("If-Range", strong_etag) ]
         "/strong/fonts/ui.woff2")
  in
  Alcotest.(check int)
    "If-Range match -> 206" Http.Status.partial_content r_if_range_ok.status;
  Alcotest.(check string) "If-Range match body" "wOF2" r_if_range_ok.body;

  let r_if_range_miss =
    Result.get_ok
      (Client.get client
         ~headers:[ ("Range", "bytes=0-3"); ("If-Range", "\"stale\"") ]
         "/strong/fonts/ui.woff2")
  in
  Alcotest.(check int)
    "If-Range mismatch -> 200" Http.Status.ok r_if_range_miss.status;
  Alcotest.(check string)
    "If-Range mismatch full body" "wOF2_font_bytes" r_if_range_miss.body;

  (* 12. Live HTTP traversal & symlink attempts return 404 *)
  let r_trav = Result.get_ok (Client.get client "/%2e%2e/outside/secret.txt") in
  Alcotest.(check int) "live traversal 404" Http.Status.not_found r_trav.status;
  let r_sym = Result.get_ok (Client.get client "/leak.txt") in
  Alcotest.(check int) "live symlink 404" Http.Status.not_found r_sym.status;

  (* 13. HTTP/1.1 keep-alive connection reuse: HEAD -> 206 -> 304 on one TCP socket *)
  Eio.Switch.run @@ fun conn_sw ->
  let sock =
    Eio.Net.connect ~sw:conn_sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  in
  let reqs =
    Printf.sprintf
      "HEAD /fonts/ui.woff2 HTTP/1.1\r\n\
       Host: localhost\r\n\
       Connection: keep-alive\r\n\
       \r\n\
       GET /fonts/ui.woff2 HTTP/1.1\r\n\
       Host: localhost\r\n\
       Range: bytes=0-3\r\n\
       Connection: keep-alive\r\n\
       \r\n\
       GET /fonts/ui.woff2 HTTP/1.1\r\n\
       Host: localhost\r\n\
       If-None-Match: *\r\n\
       Connection: close\r\n\
       \r\n"
  in
  Eio.Flow.copy_string reqs sock;
  let buf = Buffer.create 1024 in
  Eio.Flow.copy sock (Eio.Flow.buffer_sink buf);
  let wire = Buffer.contents buf in
  let has_sub sub =
    let sl = String.length sub in
    let wl = String.length wire in
    let rec loop i =
      if i + sl > wl then false
      else if String.sub wire i sl = sub then true
      else loop (i + 1)
    in
    loop 0
  in
  Alcotest.(check bool) "keep-alive HEAD 200" true (has_sub "HTTP/1.1 200 OK");
  Alcotest.(check bool)
    "keep-alive Range 206" true
    (has_sub "HTTP/1.1 206 Partial Content");
  Alcotest.(check bool) "keep-alive 206 body wOF2" true (has_sub "\r\n\r\nwOF2");
  Alcotest.(check bool)
    "keep-alive INM 304" true
    (has_sub "HTTP/1.1 304 Not Modified")

let () =
  Alcotest.run "Camavel_http.Static"
    [
      ( "unit",
        [
          Alcotest.test_case "MIME type map and overrides" `Quick
            test_mime_types;
          Alcotest.test_case "RFC 9110 Byte_range parser and resolver" `Quick
            test_byte_range_parser_and_resolver;
          Alcotest.test_case "ETag weak/strong, If-None-Match, If-Range" `Quick
            test_etag_matching;
          Alcotest.test_case "Traversal, symlink, and dotfile defense" `Quick
            test_traversal_symlink_and_dotfile_defense;
          Alcotest.test_case
            "Cache rules, ETag modes, url_prefix, methods, empty files" `Quick
            test_cache_rules_etag_modes_prefix_and_methods;
          Alcotest.test_case "64 KiB streaming chunks (full and partial)" `Quick
            test_streaming_64kib_chunks;
          Alcotest.test_case "Config and ETag validation" `Quick
            test_config_validation;
        ] );
      ( "http_integration",
        [
          Loopback_case.test_case
            "Loopback HTTP/1.1 GET, HEAD, ETag/304, 206 ranges, 416, \
             traversal, keep-alive"
            `Quick test_http_integration_ranges_etag_head_and_keepalive;
        ] );
    ]
