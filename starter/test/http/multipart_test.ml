(* MIT License. Streaming multipart_form-eio RSS bound, early 413 cap, malformed non-deadlock, and TCP RST cleanup tests. *)

module Http = Camavel_http
module Mp = Camavel_http.Multipart
module Sniff = Camavel_http.Mime_sniff

let boundary = "----CamavelMultipartTestBoundary987654321"
let content_type_hdr = "multipart/form-data; boundary=" ^ boundary

let read_vm_rss_kib () =
  try
    let ic = open_in "/proc/self/status" in
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () ->
        let rec loop () =
          match input_line ic with
          | line ->
              if String.starts_with ~prefix:"VmRSS:" line then
                let parts =
                  String.split_on_char ' ' line
                  |> List.filter (fun s -> String.trim s <> "")
                in
                match parts with
                | _ :: num :: _ -> (
                    match int_of_string_opt (String.trim num) with
                    | Some k -> k
                    | None -> 0)
                | _ -> 0
              else loop ()
          | exception End_of_file -> 0
        in
        loop ())
  with _ -> 0

let count_part_files dir_path =
  if not (Sys.file_exists dir_path) then 0
  else
    Sys.readdir dir_path |> Array.to_list
    |> List.filter (fun n -> Filename.check_suffix n ".part")
    |> List.length

let with_temp_dir stdenv prefix fn =
  let root_fs = Eio.Stdenv.fs stdenv in
  let path_str =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s_%d_%d" prefix (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1_000_000.0) mod 1_000_000))
  in
  let dir = Eio.Path.(root_fs / path_str) in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 dir;
  Fun.protect
    ~finally:(fun () -> try Eio.Path.rmtree ~missing_ok:true dir with _ -> ())
    (fun () -> fn ~path_str ~dir)

(* Virtual streaming multipart source that generates N bytes of valid PDF without allocating the whole upload in RAM. *)
module Streaming_pdf_multipart_source = struct
  type stage = Preamble | Pdf_header | Body | Epilogue | Done

  type t = {
    preamble : string;
    pdf_header : string;
    chunk : string;
    epilogue : string;
    mutable stage : stage;
    mutable offset : int;
    mutable body_remaining : int;
    bytes_read_counter : int ref;
  }

  let read_methods = []

  let blit_slice s pos dst =
    let avail = String.length s - pos in
    let n = min avail (Cstruct.length dst) in
    Cstruct.blit_from_string s pos dst 0 n;
    n

  let rec single_read t dst =
    match t.stage with
    | Done -> raise End_of_file
    | Preamble ->
        let n = blit_slice t.preamble t.offset dst in
        t.offset <- t.offset + n;
        t.bytes_read_counter := !(t.bytes_read_counter) + n;
        if t.offset >= String.length t.preamble then (
          t.stage <- Pdf_header;
          t.offset <- 0);
        n
    | Pdf_header ->
        let n = blit_slice t.pdf_header t.offset dst in
        t.offset <- t.offset + n;
        t.bytes_read_counter := !(t.bytes_read_counter) + n;
        if t.offset >= String.length t.pdf_header then (
          t.stage <- Body;
          t.offset <- 0);
        n
    | Body ->
        if t.body_remaining <= 0 then (
          t.stage <- Epilogue;
          t.offset <- 0;
          single_read t dst)
        else
          let clen = String.length t.chunk in
          let avail = min (clen - t.offset) t.body_remaining in
          let n = min avail (Cstruct.length dst) in
          Cstruct.blit_from_string t.chunk t.offset dst 0 n;
          t.offset <- (t.offset + n) mod clen;
          t.body_remaining <- t.body_remaining - n;
          t.bytes_read_counter := !(t.bytes_read_counter) + n;
          n
    | Epilogue ->
        let n = blit_slice t.epilogue t.offset dst in
        t.offset <- t.offset + n;
        t.bytes_read_counter := !(t.bytes_read_counter) + n;
        if t.offset >= String.length t.epilogue then t.stage <- Done;
        n
end

let streaming_pdf_ops =
  Eio.Flow.Pi.source (module Streaming_pdf_multipart_source)

let make_streaming_pdf_source ~total_file_bytes ~filename ~bytes_read_counter =
  let preamble =
    Printf.sprintf
      "--%s\r\n\
       Content-Disposition: form-data; name=\"visibility\"\r\n\
       \r\n\
       private\r\n\
       --%s\r\n\
       Content-Disposition: form-data; name=\"file\"; filename=\"%s\"\r\n\
       Content-Type: application/pdf\r\n\
       \r\n"
      boundary boundary filename
  in
  let pdf_header = "%PDF-1.7\n1 0 obj\n<< /Type /Catalog >>\nendobj\n" in
  let chunk = String.make 16384 'A' in
  let epilogue = Printf.sprintf "\r\n--%s--\r\n" boundary in
  let body_remaining = max 0 (total_file_bytes - String.length pdf_header) in
  (* Compute expected SHA-256 in constant RAM *)
  let sha = ref (Digestif.SHA256.init ()) in
  sha := Digestif.SHA256.feed_string !sha pdf_header;
  let rem = ref body_remaining in
  while !rem > 0 do
    let take = min !rem (String.length chunk) in
    sha := Digestif.SHA256.feed_string !sha (String.sub chunk 0 take);
    rem := !rem - take
  done;
  let expected_sha = Digestif.SHA256.(get !sha |> to_hex) in
  let src : Eio.Flow.source_ty Eio.Resource.t =
    Eio.Resource.T
      ( {
          Streaming_pdf_multipart_source.preamble;
          pdf_header;
          chunk;
          epilogue;
          stage = Preamble;
          offset = 0;
          body_remaining;
          bytes_read_counter;
        },
        streaming_pdf_ops )
  in
  (src, expected_sha)

let test_streaming_16mib_and_malformed () =
  Eio_main.run @@ fun stdenv ->
  with_temp_dir stdenv "camavel_mp_stream" @@ fun ~path_str ~dir ->
  let temp_dir = Eio.Path.(dir / ".tmp") in
  let temp_native = Filename.concat path_str ".tmp" in

  (* 1. 16 MiB streaming upload with bounded RSS delta < 8 MiB *)
  let size_16mib = 16 * 1024 * 1024 in
  let bytes_read = ref 0 in
  let src, expected_sha =
    make_streaming_pdf_source ~total_file_bytes:size_16mib
      ~filename:"spec-16mb.pdf" ~bytes_read_counter:bytes_read
  in
  Gc.full_major ();
  let rss_before = read_vm_rss_kib () in
  let limits : Mp.limits =
    {
      Mp.default_limits with
      max_file_bytes = Int64.of_int (size_16mib + 1024);
      max_total_bytes = size_16mib + 65_536;
    }
  in
  Eio.Switch.run (fun req_sw ->
      let req =
        Http.Request.make_stream ~meth:POST ~raw_target:"/upload"
          ~headers:(Http.Headers.of_list [ ("Content-Type", content_type_hdr) ])
          ~content_length:None ~client_addr:"127.0.0.1" ~sw:req_sw
          ~body_source:(fun () -> src)
      in
      let parsed =
        match Mp.parse_request ~limits ~temp_dir req with
        | Ok p -> p
        | Error err ->
            Alcotest.fail
              (Format.asprintf "16 MiB stream failed: %a" Mp.pp_error err)
      in
      let rss_after = read_vm_rss_kib () in
      let rss_delta_kib = max 0 (rss_after - rss_before) in
      Printf.printf
        "16 MiB streaming upload: rss_before=%d KiB rss_after=%d KiB \
         rss_delta=%d KiB\n\
         %!"
        rss_before rss_after rss_delta_kib;
      Alcotest.(check bool)
        (Printf.sprintf "rss_delta_kib < 8192 (got %d KiB)" rss_delta_kib)
        true (rss_delta_kib < 8192);
      Alcotest.(check (list (pair string string)))
        "visibility field parsed"
        [ ("visibility", "private") ]
        parsed.fields;
      match parsed.files with
      | [ f ] ->
          Alcotest.(check int64)
            "exact 16 MiB byte_size" (Int64.of_int size_16mib) f.byte_size;
          Alcotest.(check string)
            "exact incremental sha256_hex" expected_sha f.sha256_hex;
          Alcotest.(check string)
            "detected application/pdf" "application/pdf" f.mime_type;
          let native = Option.get (Eio.Path.native f.temp_path) in
          let perm = (Unix.stat native).Unix.st_perm land 0o777 in
          Alcotest.(check int) "staged .part mode is 0o600" 0o600 perm
      | other ->
          Alcotest.fail
            (Printf.sprintf "Expected 1 staged file, got %d" (List.length other)));
  (* Switch release automatically unlinked unpromoted .part file *)
  Alcotest.(check int)
    "0 .part files after request switch release" 0
    (count_part_files temp_native);

  (* 2. Malformed & truncated multipart streams return Error in < 100 ms without deadlocking *)
  let malformed_cases =
    [
      ( "truncated mid-body without closing boundary",
        Printf.sprintf
          "--%s\r\n\
           Content-Disposition: form-data; name=\"file\"; filename=\"cut.txt\"\r\n\
           \r\n\
           %s"
          boundary (String.make 2048 'x') );
      ( "truncated mid-header",
        Printf.sprintf "--%s\r\nContent-Disposition: form-data; name=\"f"
          boundary );
      ("garbage body without boundary", "not-a-multipart-payload-at-all");
      ( "inline closing boundary in part 1 with truncated part 2",
        Printf.sprintf
          "--%s\r\n\
           Content-Disposition: form-data; name=\"note\"\r\n\
           \r\n\
           fake marker inline --%s-- not on its own line\r\n\
           --%s\r\n\
           Content-Disposition: form-data; name=\"file\"; \
           filename=\"cut2.txt\"\r\n\
           \r\n\
           partial file payload without closing boundary"
          boundary boundary boundary );
    ]
  in
  List.iter
    (fun (label, body) ->
      Eio.Switch.run (fun req_sw ->
          let req =
            Http.Request.make_test ~sw:req_sw
              ~headers:[ ("Content-Type", content_type_hdr) ]
              ~body POST "/upload"
          in
          let t0 = Unix.gettimeofday () in
          let res = Mp.parse_request ~temp_dir req in
          let elapsed_ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
          Alcotest.(check bool)
            (Printf.sprintf "%s returned in < 100ms (%.2fms)" label elapsed_ms)
            true (elapsed_ms < 100.0);
          (match res with
          | Error (Mp.Malformed_multipart _) -> ()
          | Error err ->
              Alcotest.fail
                (Format.asprintf "%s: expected Malformed_multipart, got %a"
                   label Mp.pp_error err)
          | Ok _ -> Alcotest.fail (label ^ ": expected Error, got Ok"));
          Alcotest.(check int)
            (label ^ ": 0 leftover .part files")
            0
            (count_part_files temp_native)))
    malformed_cases

let make_multipart_body parts =
  let buf = Buffer.create 512 in
  List.iter
    (fun part ->
      Buffer.add_string buf ("--" ^ boundary ^ "\r\n");
      match part with
      | `Field (k, v) ->
          Buffer.add_string buf
            (Printf.sprintf
               "Content-Disposition: form-data; name=\"%s\"\r\n\r\n%s\r\n" k v)
      | `File (k, fname, ct, data) ->
          Buffer.add_string buf
            (Printf.sprintf
               "Content-Disposition: form-data; name=\"%s\"; filename=\"%s\"\r\n\
                Content-Type: %s\r\n\
                \r\n\
                %s\r\n"
               k fname ct data))
    parts;
  Buffer.add_string buf ("--" ^ boundary ^ "--\r\n");
  Buffer.contents buf

let read_http_response_raw fd =
  let buf = Buffer.create 512 in
  let tmp = Bytes.create 4096 in
  let rec loop () =
    match Unix.read fd tmp 0 4096 with
    | 0 -> Buffer.contents buf
    | n ->
        Buffer.add_subbytes buf tmp 0 n;
        loop ()
    | exception Unix.Unix_error (Unix.ECONNRESET, _, _) -> Buffer.contents buf
  in
  loop ()

let test_caps_early_413_and_tcp_rst_cleanup () =
  Eio_main.run @@ fun stdenv ->
  with_temp_dir stdenv "camavel_mp_caps" @@ fun ~path_str ~dir ->
  let temp_dir = Eio.Path.(dir / ".tmp") in
  let temp_native = Filename.concat path_str ".tmp" in

  (* 1. All 5 limit errors + MIME rejection leave 0 .part files *)
  let check_413 ~label ~limits body =
    Eio.Switch.run (fun req_sw ->
        let req =
          Http.Request.make_test ~sw:req_sw
            ~headers:[ ("Content-Type", content_type_hdr) ]
            ~body POST "/upload"
        in
        match Mp.parse_request ~limits ~temp_dir req with
        | Error err ->
            Alcotest.(check bool)
              (label ^ ": is_payload_too_large=true")
              true
              (Mp.is_payload_too_large err);
            Alcotest.(check int)
              (label ^ ": 0 .part files")
              0
              (count_part_files temp_native)
        | Ok _ -> Alcotest.fail (label ^ ": expected 413 error, got Ok"))
  in
  check_413 ~label:"max_files"
    ~limits:{ Mp.default_limits with max_files = 1 }
    (make_multipart_body
       [
         `File ("f1", "a.txt", "text/plain", "hello 1");
         `File ("f2", "b.txt", "text/plain", "hello 2");
       ]);
  check_413 ~label:"max_fields"
    ~limits:{ Mp.default_limits with max_fields = 1 }
    (make_multipart_body [ `Field ("a", "1"); `Field ("b", "2") ]);
  check_413 ~label:"max_field_bytes"
    ~limits:{ Mp.default_limits with max_field_bytes = 16 }
    (make_multipart_body [ `Field ("note", String.make 64 'x') ]);
  check_413 ~label:"max_file_bytes"
    ~limits:{ Mp.default_limits with max_file_bytes = 1024L }
    (make_multipart_body
       [ `File ("file", "big.txt", "text/plain", String.make 4096 'x') ]);
  check_413 ~label:"max_total_bytes"
    ~limits:{ Mp.default_limits with max_total_bytes = 512 }
    (make_multipart_body
       [ `File ("file", "over.txt", "text/plain", String.make 2048 'x') ]);

  (* Early abort before draining 64 MiB stream *)
  let bytes_read = ref 0 in
  let huge_src, _ =
    make_streaming_pdf_source
      ~total_file_bytes:(64 * 1024 * 1024)
      ~filename:"huge.pdf" ~bytes_read_counter:bytes_read
  in
  Eio.Switch.run (fun req_sw ->
      let req =
        Http.Request.make_stream ~meth:POST ~raw_target:"/upload"
          ~headers:(Http.Headers.of_list [ ("Content-Type", content_type_hdr) ])
          ~content_length:None ~client_addr:"127.0.0.1" ~sw:req_sw
          ~body_source:(fun () -> huge_src)
      in
      let limits =
        {
          Mp.default_limits with
          max_file_bytes = 262_144L;
          max_total_bytes = 524_288;
        }
      in
      match Mp.parse_request ~limits ~temp_dir req with
      | Error err when Mp.is_payload_too_large err ->
          Alcotest.(check bool)
            (Printf.sprintf "aborted before draining 64 MiB (read %d bytes)"
               !bytes_read)
            true (!bytes_read < 1_048_576);
          Alcotest.(check int)
            "0 .part files after early stream abort" 0
            (count_part_files temp_native)
      | _ -> Alcotest.fail "Expected early 413 on 64 MiB stream");

  (* MIME rejection leaves 0 .part files *)
  Eio.Switch.run (fun req_sw ->
      let body =
        make_multipart_body
          [
            `File
              ( "file",
                "innocent.png",
                "image/png",
                "<svg \
                 xmlns='http://www.w3.org/2000/svg'><script>alert(1)</script></svg>"
              );
          ]
      in
      let req =
        Http.Request.make_test ~sw:req_sw
          ~headers:[ ("Content-Type", content_type_hdr) ]
          ~body POST "/upload"
      in
      match Mp.parse_request ~temp_dir req with
      | Error
          (Mp.Mime_rejected { rejection = Sniff.Blocked_active_content _; _ })
        ->
          Alcotest.(check int)
            "0 .part files after SVG rejection" 0
            (count_part_files temp_native)
      | _ -> Alcotest.fail "Expected Mime_rejected(Blocked_active_content)");

  (* 2. Real TCP server: 413 Connection: close + 20 mid-upload TCP RST disconnects *)
  Eio.Switch.run (fun srv_sw ->
      let listen_sock =
        Eio.Net.listen stdenv#net ~sw:srv_sw ~backlog:64 ~reuse_addr:true
          (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
      in
      let port =
        match Eio.Net.listening_addr listen_sock with
        | `Tcp (_, p) -> p
        | _ -> Alcotest.fail "Expected TCP listening addr"
      in
      let stop_p, stop_u = Eio.Promise.create () in
      let srv_limits =
        {
          Mp.default_limits with
          max_file_bytes = 65_536L;
          max_total_bytes = 131_072;
        }
      in
      let handler req =
        match Mp.parse_request ~limits:srv_limits ~temp_dir req with
        | Ok parsed ->
            Mp.cleanup_all parsed;
            Http.Response.text Http.Status.ok "ok"
        | Error err when Mp.is_payload_too_large err ->
            Http.Response.text Http.Status.content_too_large
              (Mp.error_to_message err)
            |> Http.Response.with_header "Connection" "close"
        | Error err ->
            Http.Response.text Http.Status.bad_request (Mp.error_to_message err)
      in
      let eio_env =
        object
          method net =
            (stdenv#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t)

          method clock =
            (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t)
        end
      in
      ignore eio_env;
      Eio.Fiber.fork ~sw:srv_sw (fun () ->
          Http.Server.serve_socket ~sw:srv_sw ~clock:stdenv#clock
            ~config:{ Http.Server.Config.default with shutdown_drain_s = 0.05 }
            ~socket:listen_sock ~stop:stop_p handler);

      (* Check 413 Connection: close over real loopback TCP *)
      let oversized_body =
        make_multipart_body
          [
            `File
              ("file", "oversized.txt", "text/plain", String.make 100_000 'z');
          ]
      in
      let raw_413_req =
        Printf.sprintf
          "POST /upload HTTP/1.1\r\n\
           Host: 127.0.0.1:%d\r\n\
           Content-Type: %s\r\n\
           Content-Length: %d\r\n\
           \r\n\
           %s"
          port content_type_hdr
          (String.length oversized_body)
          oversized_body
      in
      let resp_raw =
        Eio_unix.run_in_systhread (fun () ->
            let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
            Fun.protect
              ~finally:(fun () -> try Unix.close fd with _ -> ())
              (fun () ->
                Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
                let rec write_all off len =
                  if len > 0 then
                    try
                      let n = Unix.write_substring fd raw_413_req off len in
                      write_all (off + n) (len - n)
                    with
                    | Unix.Unix_error ((Unix.EPIPE | Unix.ECONNRESET), _, _) ->
                      ()
                in
                write_all 0 (String.length raw_413_req);
                read_http_response_raw fd))
      in
      let resp_lower = String.lowercase_ascii resp_raw in
      Alcotest.(check bool)
        ("HTTP 413 response over TCP: " ^ resp_raw)
        true
        (String.starts_with ~prefix:"http/1.1 413" resp_lower);
      let contains_sub s sub =
        let sl = String.length s and nl = String.length sub in
        let rec scan i =
          if i + nl > sl then false
          else if String.sub s i nl = sub then true
          else scan (i + 1)
        in
        scan 0
      in
      Alcotest.(check bool)
        "Connection: close present on 413" true
        (contains_sub resp_lower "connection: close");

      (* 20 mid-upload client TCP RST disconnects *)
      let partial_prefix =
        Printf.sprintf
          "--%s\r\n\
           Content-Disposition: form-data; name=\"file\"; filename=\"rst.txt\"\r\n\
           Content-Type: text/plain\r\n\
           \r\n\
           %s"
          boundary (String.make 4096 'R')
      in
      let rst_req_hdr =
        Printf.sprintf
          "POST /upload HTTP/1.1\r\n\
           Host: 127.0.0.1:%d\r\n\
           Content-Type: %s\r\n\
           Content-Length: 50000\r\n\
           \r\n\
           %s"
          port content_type_hdr partial_prefix
      in
      Eio_unix.run_in_systhread (fun () ->
          for _ = 1 to 20 do
            let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
            Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
            ignore
              (Unix.write_substring fd rst_req_hdr 0
                 (String.length rst_req_hdr));
            (* Send immediate TCP RST via SO_LINGER = Some 0 *)
            Unix.setsockopt_optint fd Unix.SO_LINGER (Some 0);
            Unix.close fd
          done);
      Eio.Time.sleep stdenv#clock 0.15;
      Eio.Promise.resolve stop_u ());
  Alcotest.(check int)
    "0 leftover .part files after 20 mid-upload TCP RST disconnects" 0
    (count_part_files temp_native)

(* Source that emits an initial valid file part chunk, signals readiness, and then blocks awaiting cancellation. *)
module Blocking_cancel_source = struct
  type t = {
    prefix : string;
    mutable offset : int;
    on_started : unit Eio.Promise.u;
    mutable signalled : bool;
  }

  let read_methods = []

  let single_read t dst =
    if t.offset < String.length t.prefix then (
      let avail = String.length t.prefix - t.offset in
      let n = min avail (Cstruct.length dst) in
      Cstruct.blit_from_string t.prefix t.offset dst 0 n;
      t.offset <- t.offset + n;
      n)
    else (
      if not t.signalled then (
        t.signalled <- true;
        Eio.Promise.resolve t.on_started ());
      Eio.Fiber.await_cancel ())
end

let blocking_cancel_ops = Eio.Flow.Pi.source (module Blocking_cancel_source)

let test_mid_upload_cancel_propagates_and_cleans_up () =
  Eio_main.run @@ fun stdenv ->
  with_temp_dir stdenv "camavel_mp_cancel" @@ fun ~path_str ~dir ->
  let temp_dir = Eio.Path.(dir / ".tmp") in
  let temp_native = Filename.concat path_str ".tmp" in
  let started_p, started_u = Eio.Promise.create () in
  let prefix =
    Printf.sprintf
      "--%s\r\n\
       Content-Disposition: form-data; name=\"file\"; filename=\"cancel.txt\"\r\n\
       Content-Type: text/plain\r\n\
       \r\n\
       %s"
      boundary (String.make 4096 'C')
  in
  let src : Eio.Flow.source_ty Eio.Resource.t =
    Eio.Resource.T
      ( {
          Blocking_cancel_source.prefix;
          offset = 0;
          on_started = started_u;
          signalled = false;
        },
        blocking_cancel_ops )
  in
  let saw_cancelled = ref false in
  let saw_result = ref false in
  (try
     Eio.Switch.run (fun sw ->
         Eio.Fiber.fork ~sw (fun () ->
             let req =
               Http.Request.make_stream ~meth:POST ~raw_target:"/upload"
                 ~headers:
                   (Http.Headers.of_list [ ("Content-Type", content_type_hdr) ])
                 ~content_length:None ~client_addr:"127.0.0.1" ~sw
                 ~body_source:(fun () -> src)
             in
             try
               ignore (Mp.parse_request ~temp_dir req);
               saw_result := true
             with Eio.Cancel.Cancelled _ as exn ->
               saw_cancelled := true;
               raise exn);
         Eio.Promise.await started_p;
         Eio.Time.sleep stdenv#clock 0.02;
         Eio.Switch.fail sw Exit)
   with Exit -> ());
  Alcotest.(check bool)
    "mid-upload cancel did not return Ok/Error result" false !saw_result;
  Alcotest.(check bool)
    "mid-upload cancel propagated Eio.Cancel.Cancelled" true !saw_cancelled;
  Alcotest.(check int)
    "0 leftover .part files after mid-upload cancel" 0
    (count_part_files temp_native)

let () =
  Alcotest.run "multipart_test"
    [
      ( "Streaming_and_malformed",
        [
          Alcotest.test_case
            "16 MiB streaming SHA-256, RSS < 8 MiB, 0o600 mode, and malformed \
             non-deadlock"
            `Quick test_streaming_16mib_and_malformed;
        ] );
      ( "Caps_and_cleanup",
        [
          Alcotest.test_case
            "5-limit 413 caps, early stream abort, MIME cleanup, and 20 TCP \
             RST disconnects"
            `Quick test_caps_early_413_and_tcp_rst_cleanup;
          Alcotest.test_case
            "mid-upload Eio.Cancel propagates and leaves 0 .part files" `Quick
            test_mid_upload_cancel_propagates_and_cleans_up;
        ] );
    ]
