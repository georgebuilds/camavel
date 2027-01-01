(* MIT License. Unit, QCheck2 property, and in-process Eio mock server tests for camavel_driver_s3. *)

module Sigv4 = Camavel_driver_s3.Sigv4
module S3_xml = Camavel_driver_s3.S3_xml
module S3_driver = Camavel_driver_s3.S3_driver

let secret_exn s = Result.get_ok (Camavel.Secret.of_nonempty_token s)

let aws_ref_credentials : Sigv4.credentials =
  {
    access_key_id = "AKIAIOSFODNN7EXAMPLE";
    secret_access_key = secret_exn "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY";
    session_token = None;
    region = "us-east-1";
  }

let aws_ref_ts : Sigv4.timestamp =
  { amz_date = "20130524T000000Z"; date_stamp = "20130524" }

let contains_sub ~sub s =
  let slen = String.length s in
  let nlen = String.length sub in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > slen then false
      else if String.sub s i nlen = sub then true
      else loop (i + 1)
    in
    loop 0

(* ---- 1. Sigv4_vectors ---- *)

let test_v1_baseline_get () =
  let empty_sha = Sigv4.sha256_hex "" in
  Alcotest.(check string) "empty_sha256_hex" Sigv4.empty_sha256_hex empty_sha;
  let signed =
    Sigv4.sign_request ~credentials:aws_ref_credentials ~timestamp:aws_ref_ts
      ~http_method:"GET" ~raw_path:"/test.txt" ~query_params:[]
      ~headers:[ ("Host", "examplebucket.s3.amazonaws.com") ]
      ~payload:(Sigv4.Signed_sha256 Sigv4.empty_sha256_hex) ()
  in
  Alcotest.(check string)
    "V1 signature"
    "df548e2ce037944d03f3e68682813b093763996d597cf890ca3d9037fd231eb4"
    signed.signature_hex;
  (* Preserved compatibility helper *)
  let compat =
    S3_driver.sign_sigv4_authorization
      ~credentials:
        {
          S3_driver.access_key_id = "AKIAIOSFODNN7EXAMPLE";
          secret_access_key = "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY";
          region = "us-east-1";
        }
      ~amz_date:"20130524T000000Z" ~date_stamp:"20130524" ~http_method:"GET"
      ~canonical_uri:"/test.txt" ~payload_sha256_hex:Sigv4.empty_sha256_hex
      ~host:"examplebucket.s3.amazonaws.com"
  in
  Alcotest.(check string)
    "compat sign_sigv4_authorization matches V1" signed.authorization_header
    compat

let test_v2_ranged_get () =
  let signed =
    Sigv4.sign_request ~credentials:aws_ref_credentials ~timestamp:aws_ref_ts
      ~http_method:"GET" ~raw_path:"/test.txt" ~query_params:[]
      ~headers:
        [ ("Host", "examplebucket.s3.amazonaws.com"); ("Range", "bytes=0-9") ]
      ~payload:(Sigv4.Signed_sha256 Sigv4.empty_sha256_hex) ()
  in
  Alcotest.(check string)
    "V2 ranged GET signature"
    "f0e8bdb87c964420e857bd35b5d6ed310bd44f0170aba48dd91039c6036bdb41"
    signed.signature_hex

let test_v3_put_with_dollar () =
  let body_sha = Sigv4.sha256_hex "Welcome to Amazon S3." in
  let signed =
    Sigv4.sign_request ~credentials:aws_ref_credentials ~timestamp:aws_ref_ts
      ~http_method:"PUT" ~raw_path:"/test$file.text" ~query_params:[]
      ~headers:
        [
          ("Host", "examplebucket.s3.amazonaws.com");
          ("Date", "Fri, 24 May 2013 00:00:00 GMT");
          ("x-amz-storage-class", "REDUCED_REDUNDANCY");
        ]
      ~payload:(Sigv4.Signed_sha256 body_sha) ()
  in
  Alcotest.(check string)
    "V3 PUT with $ signature"
    "98ad721746da40c64f1a55b78f14c238d841ea1380cd77a1b5971af0ece108bd"
    signed.signature_hex

let test_v4_presigned_get () =
  let out =
    Result.get_ok
      (Sigv4.presign_request ~credentials:aws_ref_credentials
         ~timestamp:aws_ref_ts ~expires_in_s:86400 ~scheme:"https"
         ~host_header:"examplebucket.s3.amazonaws.com" ~http_method:"GET"
         ~raw_path:"/test.txt" ())
  in
  Alcotest.(check string)
    "V4 presigned GET signature"
    "aeeed9bbccd4d02ee5c0109b86d86835f995330da4c265957d157751f604d404"
    out.signature_hex

let test_v5_streaming_multichunk_put () =
  let signed =
    Sigv4.sign_request ~credentials:aws_ref_credentials ~timestamp:aws_ref_ts
      ~http_method:"PUT" ~raw_path:"/examplebucket/chunkObject.txt"
      ~query_params:[]
      ~headers:
        [
          ("Host", "s3.amazonaws.com");
          ("x-amz-storage-class", "REDUCED_REDUNDANCY");
          ("Content-Encoding", "aws-chunked");
          ("x-amz-decoded-content-length", "66560");
          ("Content-Length", "66824");
        ]
      ~payload:Sigv4.Streaming_aws4_hmac_sha256 ()
  in
  Alcotest.(check string)
    "V5 seed signature"
    "4f232c4386841ef735655705268965c44a0e4690baa4adea153f7db9fa80a0a9"
    signed.signature_hex;
  let signing_key =
    Sigv4.derive_signing_key
      ~secret_access_key:aws_ref_credentials.secret_access_key
      ~date_stamp:aws_ref_ts.date_stamp ~region:"us-east-1" ~service:"s3"
  in
  let scope =
    Sigv4.credential_scope ~date_stamp:aws_ref_ts.date_stamp ~region:"us-east-1"
      ~service:"s3"
  in
  let chunk1_sha = Sigv4.sha256_hex (String.make 65536 'a') in
  let sig1 =
    Sigv4.sign_chunk ~signing_key ~timestamp:aws_ref_ts ~scope
      ~previous_signature_hex:signed.signature_hex ~chunk_sha256_hex:chunk1_sha
  in
  Alcotest.(check string)
    "V5 chunk 1 signature"
    "ad80c730a21e5b8d04586a2213dd63b9a0e99e0e2307b0ade35a65485a288648" sig1;
  let chunk2_sha = Sigv4.sha256_hex (String.make 1024 'a') in
  let sig2 =
    Sigv4.sign_chunk ~signing_key ~timestamp:aws_ref_ts ~scope
      ~previous_signature_hex:sig1 ~chunk_sha256_hex:chunk2_sha
  in
  Alcotest.(check string)
    "V5 chunk 2 signature"
    "0055627c9e194cb4542bae2aa5492e3c1575bbb81b612b7d234b86a503ef5497" sig2;
  let sig3 =
    Sigv4.sign_chunk ~signing_key ~timestamp:aws_ref_ts ~scope
      ~previous_signature_hex:sig2 ~chunk_sha256_hex:Sigv4.empty_sha256_hex
  in
  Alcotest.(check string)
    "V5 trailer signature"
    "b6c6ea8a5354eaf15b3cb7646744f4275b71ea724fed81ceb9323e279d449df9" sig3

let test_qcheck_rfc3986_properties () =
  let prop_uri_encode =
    QCheck2.Test.make ~count:500 ~name:"uri_encode RFC 3986 output & roundtrip"
      QCheck2.Gen.(pair bool string)
      (fun (encode_slash, s) ->
        let enc = Sigv4.uri_encode ~encode_slash s in
        let len = String.length enc in
        let rec check_chars i =
          if i >= len then true
          else
            match enc.[i] with
            | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' ->
                check_chars (i + 1)
            | '/' when not encode_slash -> check_chars (i + 1)
            | '%' when i + 2 < len ->
                let is_upper_hex = function
                  | '0' .. '9' | 'A' .. 'F' -> true
                  | _ -> false
                in
                is_upper_hex enc.[i + 1]
                && is_upper_hex enc.[i + 2]
                && check_chars (i + 3)
            | _ -> false
        in
        check_chars 0 && String.equal (Uri.pct_decode enc) s)
  in
  let prop_query_sorted =
    QCheck2.Test.make ~count:300
      ~name:"canonical_query_string sorted and permutation-invariant"
      QCheck2.Gen.(list_size (int_range 0 8) (pair string_small string_small))
      (fun pairs ->
        let q1 = Sigv4.canonical_query_string pairs in
        let q2 = Sigv4.canonical_query_string (List.rev pairs) in
        String.equal q1 q2
        &&
        if q1 = "" then true
        else
          let items = String.split_on_char '&' q1 in
          let keys_vals =
            List.map
              (fun item ->
                match String.index_opt item '=' with
                | Some i ->
                    ( String.sub item 0 i,
                      String.sub item (i + 1) (String.length item - i - 1) )
                | None -> (item, ""))
              items
          in
          let rec sorted = function
            | [] | [ _ ] -> true
            | (k1, v1) :: ((k2, v2) :: _ as tl) ->
                let c = String.compare k1 k2 in
                (c < 0 || (c = 0 && String.compare v1 v2 <= 0)) && sorted tl
          in
          sorted keys_vals)
  in
  QCheck2.Test.check_exn prop_uri_encode;
  QCheck2.Test.check_exn prop_query_sorted

(* ---- 2. Endpoint_and_config ---- *)

let test_endpoint_resolution_and_config_redaction () =
  let raw_secret = "super-secret-s3-key-do-not-print" in
  let raw_tok = "session-token-secret-999" in
  let sk = secret_exn raw_secret in
  let tok = secret_exn raw_tok in
  (* AWS S3 virtual-hosted default *)
  let aws_cfg =
    Result.get_ok
      (S3_driver.Config.make ~bucket:"my-prod-bucket" ~region:"us-west-2"
         ~access_key_id:"AKIA_TEST" ~secret_access_key:sk ~session_token:tok
         ~key_prefix:"prod/uploads" ())
  in
  let aws_target =
    Result.get_ok (S3_driver.resolve_target aws_cfg ~key:"a/b/file.pdf")
  in
  Alcotest.(check string) "aws scheme" "https" aws_target.scheme;
  Alcotest.(check string)
    "aws virtual-hosted host" "my-prod-bucket.s3.us-west-2.amazonaws.com"
    aws_target.host_header;
  Alcotest.(check string)
    "aws raw_path with prefix" "/prod/uploads/a/b/file.pdf" aws_target.raw_path;
  (* Cloudflare R2 with region="auto" *)
  let r2_cfg =
    Result.get_ok
      (S3_driver.Config.cloudflare_r2 ~account_id:"acct12345" ~bucket:"assets"
         ~access_key_id:"R2KEY" ~secret_access_key:sk ())
  in
  Alcotest.(check string) "R2 region is auto" "auto" r2_cfg.region;
  let r2_target =
    Result.get_ok (S3_driver.resolve_target r2_cfg ~key:"img/logo.png")
  in
  Alcotest.(check string)
    "R2 host_header" "acct12345.r2.cloudflarestorage.com" r2_target.host_header;
  Alcotest.(check string)
    "R2 path-style path" "/assets/img/logo.png" r2_target.raw_path;
  (* MinIO path-style with non-default port preserved *)
  let minio_cfg =
    Result.get_ok
      (S3_driver.Config.minio ~endpoint:"http://127.0.0.1:9000"
         ~bucket:"local-dev" ~access_key_id:"minioadmin" ~secret_access_key:sk
         ())
  in
  let minio_target =
    Result.get_ok (S3_driver.resolve_target minio_cfg ~key:"docs/a.txt")
  in
  Alcotest.(check string) "MinIO scheme" "http" minio_target.scheme;
  Alcotest.(check string)
    "MinIO preserves :9000 in Host" "127.0.0.1:9000" minio_target.host_header;
  Alcotest.(check string)
    "MinIO path_style raw_path" "/local-dev/docs/a.txt" minio_target.raw_path;
  (* Redaction in Config.pp and Sigv4.pp_credentials *)
  let printed_cfg = Format.asprintf "%a" S3_driver.Config.pp aws_cfg in
  Alcotest.(check bool)
    "Config.pp prints <REDACTED>" true
    (contains_sub ~sub:"<REDACTED>" printed_cfg);
  Alcotest.(check bool)
    "Config.pp does not leak secret_access_key" false
    (contains_sub ~sub:raw_secret printed_cfg);
  Alcotest.(check bool)
    "Config.pp does not leak session_token" false
    (contains_sub ~sub:raw_tok printed_cfg);
  let printed_cred =
    Format.asprintf "%a" Sigv4.pp_credentials
      {
        Sigv4.access_key_id = "AKIA_TEST";
        secret_access_key = sk;
        session_token = Some tok;
        region = "us-east-1";
      }
  in
  Alcotest.(check bool)
    "pp_credentials does not leak secret" false
    (contains_sub ~sub:raw_secret printed_cred);
  Alcotest.(check bool)
    "pp_credentials does not leak session_token" false
    (contains_sub ~sub:raw_tok printed_cred);
  (* Config.decode applicative validation *)
  let good_src =
    Camavel.Config.Source.of_assoc
      [
        ("S3_BUCKET", "app-bucket");
        ("S3_REGION", "auto");
        ("AWS_ACCESS_KEY_ID", "AKIA123");
        ("AWS_SECRET_ACCESS_KEY", raw_secret);
        ("S3_ENDPOINT", "http://127.0.0.1:9000");
        ("S3_ADDRESSING_STYLE", "path_style");
        ("S3_KEY_PREFIX", "tenant-a");
        ("S3_MAX_PUT_BYTES", "52428800");
        ("S3_REQUEST_TIMEOUT_S", "12.5");
      ]
  in
  let decoded = Result.get_ok (S3_driver.Config.decode good_src) in
  Alcotest.(check string) "decoded bucket" "app-bucket" decoded.bucket;
  Alcotest.(check string) "decoded region" "auto" decoded.region;
  Alcotest.(check int64)
    "decoded max_put_bytes" 52_428_800L decoded.max_put_bytes;
  let bad_src =
    Camavel.Config.Source.of_assoc
      [
        ("S3_ADDRESSING_STYLE", "invalid_style");
        ("S3_MAX_PUT_BYTES", "-10");
        ("S3_REQUEST_TIMEOUT_S", "0");
      ]
  in
  match S3_driver.Config.decode bad_src with
  | Ok _ -> Alcotest.fail "Expected Config.decode to fail on invalid source"
  | Error issues ->
      Alcotest.(check bool)
        "accumulates multiple boot issues" true
        (List.length issues >= 5)

(* ---- 3. Streaming_put_get ---- *)

let read_vm_rss_kib () =
  if Sys.file_exists "/proc/self/status" then
    let ic = open_in "/proc/self/status" in
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () ->
        let rec loop () =
          match input_line ic with
          | line ->
              if String.starts_with ~prefix:"VmRSS:" line then
                let parts =
                  String.split_on_char ' '
                    (String.trim (String.sub line 6 (String.length line - 6)))
                  |> List.filter (fun s -> s <> "")
                in
                match parts with
                | num :: _ -> Option.value (int_of_string_opt num) ~default:0
                | [] -> 0
              else loop ()
          | exception End_of_file -> 0
        in
        loop ())
  else (
    (* On macOS/BSD where /proc/self/status is absent and Darwin MADV_FREE
       defers OS RSS reclamation, measure exact compacted OCaml live heap. *)
    Gc.compact ();
    let st = Gc.stat () in
    st.live_words * (Sys.word_size / 8) / 1024)

(* Deterministic pattern generator streaming N bytes without allocating N bytes in heap. *)
module Pattern_source = struct
  type t = { total : int; mutable sent : int; block : bytes }

  let create total =
    let block =
      Bytes.init 65_536 (fun i -> Char.chr (((i * 31) + 17) land 0xff))
    in
    { total; sent = 0; block }

  let single_read t dst =
    let rem = t.total - t.sent in
    if rem <= 0 then raise End_of_file;
    let chunk_len = min (min rem (Cstruct.length dst)) (Bytes.length t.block) in
    Cstruct.blit_from_bytes t.block 0 dst 0 chunk_len;
    t.sent <- t.sent + chunk_len;
    chunk_len

  let read_methods = []
end

let make_pattern_source =
  let ops = Eio.Flow.Pi.source (module Pattern_source) in
  fun total -> Eio.Resource.T (Pattern_source.create total, ops)

let expected_pattern_sha256 total =
  let block =
    Bytes.init 65_536 (fun i -> Char.chr (((i * 31) + 17) land 0xff))
  in
  let ctx = ref (Digestif.SHA256.init ()) in
  let rec loop rem =
    if rem <= 0 then ()
    else
      let n = min rem (Bytes.length block) in
      ctx := Digestif.SHA256.feed_bytes !ctx ~off:0 ~len:n block;
      loop (rem - n)
  in
  loop total;
  Digestif.SHA256.(get !ctx |> to_hex)

let test_streaming_16mib_put_get_and_quota () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let fs = Eio.Stdenv.fs stdenv in
  let net = Eio.Stdenv.net stdenv in
  let clock = Eio.Stdenv.clock stdenv in
  let scratch_path_str =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel-s3-scratch-%d-%d" (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1000.0) mod 100000))
  in
  let scratch_dir = Eio.Path.(fs / scratch_path_str) in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 scratch_dir;
  Fun.protect
    ~finally:(fun () ->
      try Eio.Path.rmtree ~missing_ok:true scratch_dir with _ -> ())
    (fun () ->
      S3_mock_server.with_server ~sw ~net ~clock
        ~credentials:aws_ref_credentials ~bucket:"media-bucket" (fun mock ->
          let cfg =
            Result.get_ok
              (S3_driver.Config.minio
                 ~endpoint:(Uri.to_string (S3_mock_server.endpoint_uri mock))
                 ~bucket:"media-bucket" ~region:"us-east-1"
                 ~access_key_id:aws_ref_credentials.access_key_id
                 ~secret_access_key:aws_ref_credentials.secret_access_key ())
          in
          let drv =
            S3_driver.make ~config:cfg ~net ~fs ~clock ~scratch_dir ()
          in
          let size_16mib = 16 * 1024 * 1024 in
          let expected_sha = expected_pattern_sha256 size_16mib in
          (* Warm up minor heap and measure baseline RSS *)
          Gc.full_major ();
          let rss_before = read_vm_rss_kib () in
          let meta =
            Result.get_ok
              (S3_driver.put_stream drv ~key:"streams/blob16.bin"
                 ~content_type:"application/octet-stream"
                 (make_pattern_source size_16mib))
          in
          Alcotest.(check int64)
            "16 MiB size_bytes" (Int64.of_int size_16mib) meta.size_bytes;
          Alcotest.(check string)
            "16 MiB put sha256" expected_sha meta.sha256_hex;
          (* Verify recorded PUT used fixed-length Content-Length and NOT Transfer-Encoding: chunked *)
          let reqs = S3_mock_server.recorded_requests mock in
          Alcotest.(check int)
            "1 recorded request after PUT" 1 (List.length reqs);
          let put_req = List.hd reqs in
          Alcotest.(check string) "method PUT" "PUT" put_req.http_method;
          Alcotest.(check (option int64))
            "exact fixed Content-Length"
            (Some (Int64.of_int size_16mib))
            put_req.content_length;
          Alcotest.(check (option string))
            "no Transfer-Encoding: chunked" None put_req.transfer_encoding;
          (* Stream back via get_stream *)
          let got_size, got_sha =
            Result.get_ok
              (S3_driver.get_stream drv ~key:"streams/blob16.bin"
                 (fun flow _meta ->
                   let ctx = ref (Digestif.SHA256.init ()) in
                   let total = ref 0L in
                   let buf = Cstruct.create 65_536 in
                   let rec loop () =
                     match Eio.Flow.single_read flow buf with
                     | n ->
                         let slice = Cstruct.sub buf 0 n in
                         ctx :=
                           Digestif.SHA256.feed_bigstring !ctx
                             (Cstruct.to_bigarray slice);
                         total := Int64.add !total (Int64.of_int n);
                         loop ()
                     | exception End_of_file -> ()
                   in
                   loop ();
                   (!total, Digestif.SHA256.(get !ctx |> to_hex))))
          in
          Gc.full_major ();
          let rss_after = read_vm_rss_kib () in
          let rss_delta_kib = max 0 (rss_after - rss_before) in
          Alcotest.(check int64)
            "16 MiB get_stream size" (Int64.of_int size_16mib) got_size;
          Alcotest.(check string)
            "16 MiB get_stream sha256" expected_sha got_sha;
          Alcotest.(check bool)
            (Printf.sprintf "rss_delta_kib (%d) < 8192" rss_delta_kib)
            true (rss_delta_kib < 8192);
          (* Zero residual scratch files *)
          let leftover = Eio.Path.read_dir scratch_dir in
          Alcotest.(check int)
            "0 residual scratch files" 0 (List.length leftover);
          (* Quota overflow aborts before opening socket *)
          let req_count_before =
            List.length (S3_mock_server.recorded_requests mock)
          in
          (match
             S3_driver.put_stream drv ~key:"streams/too-big.bin"
               ~content_type:"application/octet-stream" ~max_bytes:1024L
               (make_pattern_source 4096)
           with
          | Error (`Quota_exceeded 1024L) -> ()
          | Error err ->
              Alcotest.fail
                (Format.asprintf "Expected Quota_exceeded 1024, got %a"
                   Camavel.Storage.pp_error err)
          | Ok _ -> Alcotest.fail "Expected Quota_exceeded");
          let req_count_after =
            List.length (S3_mock_server.recorded_requests mock)
          in
          Alcotest.(check int)
            "no S3 socket opened on local quota overflow" req_count_before
            req_count_after;
          Alcotest.(check int)
            "0 residual scratch files after quota overflow" 0
            (List.length (Eio.Path.read_dir scratch_dir))))

(* ---- 4. Head_delete_errors ---- *)

let test_head_delete_staged_and_errors () =
  (* Pure S3_xml checks *)
  let xml_body =
    "<?xml version=\"1.0\"?><Error><Code>NoSuchKey</Code><Message>Key \
     &lt;a&gt; &amp; &quot;b&quot; not \
     found</Message><Resource>/b/k</Resource><RequestId>REQ123</RequestId></Error>"
  in
  let parsed = Option.get (S3_xml.parse_error_xml ~max_bytes:16_384 xml_body) in
  Alcotest.(check string) "xml code" "NoSuchKey" parsed.code;
  Alcotest.(check string)
    "xml unescaped message" "Key <a> & \"b\" not found" parsed.message;
  Alcotest.(check (option string)) "xml resource" (Some "/b/k") parsed.resource;
  Alcotest.(check (option string))
    "xml request_id" (Some "REQ123") parsed.request_id;
  Alcotest.(check bool)
    "non-error XML returns None" true
    (Option.is_none
       (S3_xml.parse_error_xml ~max_bytes:16_384 "<html>502</html>"));
  Alcotest.(check bool)
    "truncated before Code returns None" true
    (Option.is_none (S3_xml.parse_error_xml ~max_bytes:20 xml_body));

  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let fs = Eio.Stdenv.fs stdenv in
  let net = Eio.Stdenv.net stdenv in
  let clock = Eio.Stdenv.clock stdenv in
  S3_mock_server.with_server ~sw ~net ~clock ~credentials:aws_ref_credentials
    ~bucket:"app-uploads" (fun mock ->
      let cfg =
        Result.get_ok
          (S3_driver.Config.minio
             ~endpoint:(Uri.to_string (S3_mock_server.endpoint_uri mock))
             ~bucket:"app-uploads" ~region:"us-east-1"
             ~access_key_id:aws_ref_credentials.access_key_id
             ~secret_access_key:aws_ref_credentials.secret_access_key ())
      in
      let drv = S3_driver.make ~config:cfg ~net ~fs ~clock () in
      let storage = S3_driver.to_storage drv in
      (* Missing object: head -> None, exists -> false, get -> Not_found, delete -> Ok () *)
      Alcotest.(check bool)
        "head missing is None" true
        (Result.get_ok (S3_driver.head_object drv ~key:"missing/doc.txt") = None);
      Alcotest.(check bool)
        "exists missing is false" false
        (Result.get_ok (storage.exists ~key:"missing/doc.txt"));
      (match storage.get ~key:"missing/doc.txt" with
      | Error (`Not_found "missing/doc.txt") -> ()
      | _ -> Alcotest.fail "Expected Not_found for missing object");
      Alcotest.(check (result unit reject))
        "idempotent delete missing returns Ok ()" (Ok ())
        (S3_driver.delete_object drv ~key:"missing/doc.txt");
      (* Traversal key rejected before network *)
      (match
         storage.put ~key:"../etc/passwd" ~content_type:"text/plain" "x"
       with
      | Error (`Invalid_key _) -> ()
      | _ -> Alcotest.fail "Expected Invalid_key for traversal path");
      (* Put, head, exists, get, delete *)
      let payload = "Quarterly report payload" in
      let put_meta =
        Result.get_ok
          (S3_driver.put drv ~key:"reports/q4.txt" ~content_type:"text/plain"
             payload)
      in
      let head_meta =
        Option.get
          (Result.get_ok (S3_driver.head_object drv ~key:"reports/q4.txt"))
      in
      Alcotest.(check int64)
        "head size" put_meta.size_bytes head_meta.size_bytes;
      Alcotest.(check string)
        "head sha256" put_meta.sha256_hex head_meta.sha256_hex;
      Alcotest.(check bool)
        "exists true" true
        (Result.get_ok (storage.exists ~key:"reports/q4.txt"));
      let got_data, _ = Result.get_ok (storage.get ~key:"reports/q4.txt") in
      Alcotest.(check string) "get payload" payload got_data;
      Alcotest.(check (result unit reject))
        "delete existing" (Ok ())
        (storage.delete ~key:"reports/q4.txt");
      Alcotest.(check bool)
        "exists false after delete" false
        (Result.get_ok (storage.exists ~key:"reports/q4.txt"));
      (* Camavel.Storage.store_staged promotion *)
      let stage_dir_str =
        Filename.concat
          (Filename.get_temp_dir_name ())
          (Printf.sprintf "camavel-s3-staged-%d" (Unix.getpid ()))
      in
      let stage_dir = Eio.Path.(fs / stage_dir_str) in
      Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 stage_dir;
      Fun.protect
        ~finally:(fun () ->
          try Eio.Path.rmtree ~missing_ok:true stage_dir with _ -> ())
        (fun () ->
          let staged_body = "Verified staged upload bytes" in
          let staged_path = Eio.Path.(stage_dir / "upload.part") in
          Eio.Path.save ~create:(`Or_truncate 0o600) staged_path staged_body;
          let cleaned = ref false in
          let staged : Camavel_http.Multipart.staged_file =
            {
              field_name = "attachment";
              original_filename = "notes.txt";
              client_content_type = Some "text/plain";
              detected_mime = Camavel_http.Mime_sniff.Text_plain;
              mime_type = "text/plain";
              byte_size = Int64.of_int (String.length staged_body);
              sha256_hex = Sigv4.sha256_hex staged_body;
              temp_path = staged_path;
              mark_promoted = (fun () -> ());
              cleanup =
                (fun () ->
                  cleaned := true;
                  try Eio.Path.unlink ~missing_ok:true staged_path
                  with _ -> ());
            }
          in
          let key, meta =
            Result.get_ok
              (Camavel.Storage.store_staged storage ~namespace:"attachments"
                 staged)
          in
          Alcotest.(check bool) "staged cleanup invoked" true !cleaned;
          Alcotest.(check string)
            "promoted sha256 matches" staged.sha256_hex meta.sha256_hex;
          let fetched, _ =
            Result.get_ok (storage.get ~key:(Camavel.Storage.Key.to_string key))
          in
          Alcotest.(check string) "fetched promoted object" staged_body fetched);
      (* 403 SignatureDoesNotMatch translated to Io_error without secret leakage *)
      S3_mock_server.fail_next_status mock ~status:403
        ~s3_code:"SignatureDoesNotMatch" ~message:"Signature mismatch simulated";
      match
        S3_driver.put drv ~key:"err/sig.txt" ~content_type:"text/plain" "x"
      with
      | Error (`Io_error msg) ->
          Alcotest.(check bool)
            "error mentions SignatureDoesNotMatch" true
            (contains_sub ~sub:"SignatureDoesNotMatch" msg);
          Alcotest.(check bool)
            "error does not leak secret_access_key" false
            (contains_sub
               ~sub:
                 (Camavel.Secret.expose_for_crypto
                    aws_ref_credentials.secret_access_key)
               msg)
      | _ -> Alcotest.fail "Expected Io_error for 403 SignatureDoesNotMatch")

(* ---- 5. Presigned_urls ---- *)

let test_presigned_urls_live_and_expiry () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let fs = Eio.Stdenv.fs stdenv in
  let net = Eio.Stdenv.net stdenv in
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_796_550_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  S3_mock_server.with_server ~sw ~net ~clock ~credentials:aws_ref_credentials
    ~bucket:"presign-bucket" (fun mock ->
      let cfg =
        Result.get_ok
          (S3_driver.Config.minio
             ~endpoint:(Uri.to_string (S3_mock_server.endpoint_uri mock))
             ~bucket:"presign-bucket" ~region:"us-east-1"
             ~access_key_id:aws_ref_credentials.access_key_id
             ~secret_access_key:aws_ref_credentials.secret_access_key ())
      in
      let drv = S3_driver.make ~config:cfg ~net ~fs ~clock () in
      let storage = S3_driver.to_storage drv in
      (* TTL bounds [1, 604800] *)
      List.iter
        (fun bad_ttl ->
          match
            S3_driver.presign_get drv ~key:"docs/a.pdf" ~expires_in_s:bad_ttl ()
          with
          | Error (`Invalid_presign_ttl n) when n = bad_ttl -> ()
          | _ ->
              Alcotest.fail
                (Printf.sprintf "Expected Invalid_presign_ttl for %d" bad_ttl))
        [ -1; 0; 604_801 ];
      (* Presigned PUT via Storage.Driver.presign with Content-Type bound *)
      let put_url =
        Result.get_ok
          (Camavel.Storage.Driver.presign storage ~key:"docs/report.pdf"
             ~http_method:`PUT ~expires_in_s:300 ~content_type:"application/pdf"
             ())
      in
      Alcotest.(check bool)
        "Content-Type in required_headers" true
        (List.assoc_opt "Content-Type" put_url.required_headers
        = Some "application/pdf");
      let client = Cohttp_eio.Client.make ~https:None net in
      (* Live presigned PUT succeeds with exact Content-Type *)
      let pdf_bytes = "%PDF-1.7\nhello presigned put\n" in
      let resp_put, _ =
        Cohttp_eio.Client.put client ~sw
          ~headers:(Http.Header.of_list [ ("Content-Type", "application/pdf") ])
          ~body:(Cohttp_eio.Body.of_string pdf_bytes)
          (Uri.of_string put_url.url)
      in
      Alcotest.(check int)
        "presigned PUT 200 OK" 200
        (Http.Status.to_int (Http.Response.status resp_put));
      (* Tampered Content-Type on presigned PUT returns 403 *)
      let resp_bad_ct, _ =
        Cohttp_eio.Client.put client ~sw
          ~headers:(Http.Header.of_list [ ("Content-Type", "text/html") ])
          ~body:(Cohttp_eio.Body.of_string pdf_bytes)
          (Uri.of_string put_url.url)
      in
      Alcotest.(check int)
        "tampered Content-Type returns 403" 403
        (Http.Status.to_int (Http.Response.status resp_bad_ct));
      (* Live presigned GET succeeds *)
      let get_url =
        Result.get_ok
          (S3_driver.presign_get drv ~key:"docs/report.pdf" ~expires_in_s:300
             ~response_content_disposition:"attachment; filename=\"report.pdf\""
             ())
      in
      let resp_get, body_get =
        Cohttp_eio.Client.get client ~sw (Uri.of_string get_url.url)
      in
      Alcotest.(check int)
        "presigned GET 200 OK" 200
        (Http.Status.to_int (Http.Response.status resp_get));
      let got_str =
        Eio.Buf_read.(parse_exn take_all) body_get ~max_size:10_000
      in
      Alcotest.(check string) "presigned GET body" pdf_bytes got_str;
      (* Tampered signature returns 403 *)
      let tampered_url =
        let n = String.length get_url.url in
        let last = if get_url.url.[n - 1] = '0' then "1" else "0" in
        String.sub get_url.url 0 (n - 1) ^ last
      in
      let resp_tampered, _ =
        Cohttp_eio.Client.get client ~sw (Uri.of_string tampered_url)
      in
      Alcotest.(check int)
        "tampered presigned signature returns 403" 403
        (Http.Status.to_int (Http.Response.status resp_tampered));
      (* Advancing mock clock past expires_in_s returns 403 *)
      Eio_mock.Clock.set_time mock_clock 1_796_550_305.0;
      let resp_expired, _ =
        Cohttp_eio.Client.get client ~sw (Uri.of_string get_url.url)
      in
      Alcotest.(check int)
        "expired presigned GET returns 403" 403
        (Http.Status.to_int (Http.Response.status resp_expired)))

let test_put_stream_mkdirs_returns_io_error () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let fs = Eio.Stdenv.fs env in
  let clock = Eio.Stdenv.clock env in
  let tmp_file =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_s3_not_a_dir_%d" (Unix.getpid ()))
  in
  Out_channel.with_open_bin tmp_file (fun oc -> output_string oc "blocker");
  Fun.protect
    ~finally:(fun () -> try Unix.unlink tmp_file with Unix.Unix_error _ -> ())
    (fun () ->
      S3_mock_server.with_server ~sw ~net ~clock
        ~credentials:aws_ref_credentials ~bucket:"err-bucket" (fun mock ->
          let cfg =
            Result.get_ok
              (S3_driver.Config.minio
                 ~endpoint:(Uri.to_string (S3_mock_server.endpoint_uri mock))
                 ~bucket:"err-bucket" ~region:"us-east-1"
                 ~access_key_id:aws_ref_credentials.access_key_id
                 ~secret_access_key:aws_ref_credentials.secret_access_key ())
          in
          let bad_scratch = Eio.Path.(fs / tmp_file / "nested") in
          let drv =
            S3_driver.make ~config:cfg ~net ~fs ~clock ~scratch_dir:bad_scratch
              ()
          in
          let storage = S3_driver.to_storage drv in
          let src =
            (Eio.Flow.string_source "payload"
              :> Eio.Flow.source_ty Eio.Resource.t)
          in
          match
            storage.put_stream ~key:"docs/fail.txt" ~content_type:"text/plain"
              src
          with
          | Error (`Io_error _) -> ()
          | Ok _ ->
              Alcotest.fail
                "expected Io_error when scratch_dir cannot be created"
          | Error err ->
              Alcotest.failf "expected Io_error, got %a"
                Camavel.Storage.pp_error err))

let test_safe_reader_flow_and_bounded_body_eof () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let fs = Eio.Stdenv.fs env in
  let clock = Eio.Stdenv.clock env in
  let with_raw_response ?(timeout = 30.) response_fn f =
    Eio.Switch.run (fun srv_sw ->
        let listen_sock =
          Eio.Net.listen net ~sw:srv_sw ~reuse_addr:true ~backlog:8
            (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
        in
        let port =
          match Eio.Net.listening_addr listen_sock with
          | `Tcp (_, p) -> p
          | `Unix _ -> Alcotest.fail "expected TCP socket"
        in
        let done_p, done_u = Eio.Promise.create () in
        Eio.Fiber.fork_daemon ~sw:srv_sw (fun () ->
            let conn, _ = Eio.Net.accept ~sw:srv_sw listen_sock in
            let reader = Eio.Buf_read.of_flow ~max_size:65_536 conn in
            let rec drain_headers () =
              let line = Eio.Buf_read.line reader in
              if String.length line > 0 && line <> "\r" then drain_headers ()
            in
            drain_headers ();
            response_fn conn;
            (* Keep TCP socket open until client finishes reading to prove EOF
               does not rely on peer close or loop past Final_chunk. *)
            Eio.Promise.await done_p;
            (try Eio.Flow.close conn with _ -> ());
            `Stop_daemon);
        let cfg =
          Result.get_ok
            (S3_driver.Config.minio
               ~endpoint:(Printf.sprintf "http://127.0.0.1:%d" port)
               ~bucket:"reader-bucket" ~region:"us-east-1"
               ~access_key_id:aws_ref_credentials.access_key_id
               ~secret_access_key:aws_ref_credentials.secret_access_key ())
        in
        let drv =
          S3_driver.make
            ~config:{ cfg with request_timeout_s = timeout }
            ~net ~fs ~clock ()
        in
        Fun.protect
          ~finally:(fun () -> Eio.Promise.resolve done_u ())
          (fun () -> f drv))
  in
  let read_all_small ~chunk_size flow =
    let buf = Buffer.create 32 in
    let cs = Cstruct.create chunk_size in
    let rec loop () =
      match Eio.Flow.single_read flow cs with
      | n ->
          Buffer.add_string buf (Cstruct.to_string ~len:n cs);
          loop ()
      | exception End_of_file -> Buffer.contents buf
    in
    loop ()
  in
  with_raw_response
    (fun conn ->
      Eio.Flow.copy_string "HTTP/1.1 200 OK\r\nContent-Length: 12\r\n\r\nshort"
        conn;
      Eio.Flow.shutdown conn `Send)
    (fun drv ->
      match S3_driver.get drv ~key:"short.txt" with
      | Error (`Io_error _) -> ()
      | _ -> Alcotest.fail "short download succeeded");
  with_raw_response ~timeout:0.1
    (fun conn ->
      Eio.Flow.copy_string "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" conn)
    (fun drv ->
      Alcotest.(check string)
        "slow consumer" "ok"
        (Result.get_ok
           (S3_driver.get_stream drv ~key:"slow.txt" (fun flow _ ->
                Eio.Time.sleep clock 0.2;
                read_all_small ~chunk_size:1 flow))));
  (* 1. Fixed Content-Length single Final_chunk drained with 4-byte reads on keep-alive *)
  with_raw_response
    (fun conn ->
      Eio.Flow.copy_string
        "HTTP/1.1 200 OK\r\n\
         Content-Type: text/plain\r\n\
         Content-Length: 11\r\n\
         \r\n\
         hello world"
        conn)
    (fun drv ->
      let got =
        Result.get_ok
          (S3_driver.get_stream drv ~key:"fixed.txt" (fun flow _meta ->
               read_all_small ~chunk_size:4 flow))
      in
      Alcotest.(check string) "fixed Final_chunk body" "hello world" got);

  (* 2. Chunked Transfer-Encoding (multiple chunks + 0 terminator) with 3-byte reads *)
  with_raw_response
    (fun conn ->
      Eio.Flow.copy_string
        "HTTP/1.1 200 OK\r\n\
         Content-Type: text/plain\r\n\
         Transfer-Encoding: chunked\r\n\
         \r\n\
         5\r\n\
         hello\r\n\
         6\r\n\
        \ world\r\n\
         0\r\n\
         \r\n"
        conn)
    (fun drv ->
      let got =
        Result.get_ok
          (S3_driver.get_stream drv ~key:"chunked.txt" (fun flow _meta ->
               read_all_small ~chunk_size:3 flow))
      in
      Alcotest.(check string) "chunked body" "hello world" got);

  (* 3. Zero-length Content-Length: 0 transitions cleanly to End_of_file *)
  with_raw_response
    (fun conn ->
      Eio.Flow.copy_string
        "HTTP/1.1 200 OK\r\n\
         Content-Type: text/plain\r\n\
         Content-Length: 0\r\n\
         \r\n"
        conn)
    (fun drv ->
      let got =
        Result.get_ok
          (S3_driver.get_stream drv ~key:"empty.txt" (fun flow _meta ->
               read_all_small ~chunk_size:4 flow))
      in
      Alcotest.(check string) "empty fixed body" "" got);

  (* 4. 500 error with Content-Length XML stops cleanly on Final_chunk in read_bounded_body *)
  let err_xml =
    "<Error><Code>InternalError</Code><Message>boom</Message></Error>"
  in
  with_raw_response
    (fun conn ->
      Eio.Flow.copy_string
        (Printf.sprintf
           "HTTP/1.1 500 Internal Server Error\r\n\
            Content-Type: application/xml\r\n\
            Content-Length: %d\r\n\
            \r\n\
            %s"
           (String.length err_xml) err_xml)
        conn)
    (fun drv ->
      match S3_driver.get drv ~key:"err.txt" with
      | Error (`Io_error msg) ->
          Alcotest.(check bool)
            "error body decoded without hanging on keep-alive" true
            (String.length msg > 0)
      | _ -> Alcotest.fail "expected Io_error on 500 response")

let () =
  Alcotest.run "camavel_driver_s3"
    [
      ( "Sigv4_vectors",
        [
          Alcotest.test_case "V1 baseline GET + compat helper" `Quick
            test_v1_baseline_get;
          Alcotest.test_case "V2 ranged GET" `Quick test_v2_ranged_get;
          Alcotest.test_case "V3 PUT with $ in key" `Quick
            test_v3_put_with_dollar;
          Alcotest.test_case "V4 presigned GET URL" `Quick test_v4_presigned_get;
          Alcotest.test_case "V5 multi-chunk STREAMING-AWS4-HMAC-SHA256-PAYLOAD"
            `Quick test_v5_streaming_multichunk_put;
          Alcotest.test_case "QCheck2 RFC 3986 URI & query canonicalization"
            `Quick test_qcheck_rfc3986_properties;
        ] );
      ( "Endpoint_and_config",
        [
          Alcotest.test_case
            "AWS virtual-hosted, R2 auto, MinIO path-style :port, Config \
             decode & Secret redaction"
            `Quick test_endpoint_resolution_and_config_redaction;
        ] );
      ( "Streaming_put_get",
        [
          Loopback_case.test_case
            "16 MiB fixed-length streaming PUT/GET, RSS < 8 MiB, 0 scratch \
             files, quota overflow"
            `Quick test_streaming_16mib_put_get_and_quota;
          Loopback_case.test_case
            "put_stream returns Error Io_error when scratch_dir mkdirs fails"
            `Quick test_put_stream_mkdirs_returns_io_error;
          Loopback_case.test_case
            "Safe_reader_flow and read_bounded_body EOF transitions on \
             keep-alive sockets"
            `Quick test_safe_reader_flow_and_bounded_body_eof;
        ] );
      ( "Head_delete_errors",
        [
          Loopback_case.test_case
            "HEAD, exists, idempotent DELETE, store_staged, S3_xml, 404/403 \
             error mapping"
            `Quick test_head_delete_staged_and_errors;
        ] );
      ( "Presigned_urls",
        [
          Loopback_case.test_case
            "TTL bounds, signed Content-Type PUT, live GET/PUT, tamper & \
             mock-clock expiry 403"
            `Quick test_presigned_urls_live_and_expiry;
        ] );
    ]
