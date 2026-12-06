(* MIT License. In-process Eio S3 SigV4 verification mock server. *)

module Sigv4 = Camavel_driver_s3.Sigv4

type recorded_request = {
  http_method : string;
  raw_path : string;
  raw_query : string option;
  headers : (string * string) list;
  transfer_encoding : string option;
  content_length : int64 option;
  auth_mode : [ `Header_sigv4 | `Presigned_query ];
}

type stored_object = {
  file_path : string;
  size_bytes : int64;
  content_type : string;
  sha256_hex : string;
  etag : string;
}

type injected_fault = { status : int; s3_code : string; message : string }

type t = {
  port : int;
  credentials : Sigv4.credentials;
  bucket : string;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  store_dir : string;
  mutex : Mutex.t;
  objects : (string, stored_object) Hashtbl.t;
  mutable recorded_rev : recorded_request list;
  mutable next_fault : injected_fault option;
  mutable file_seq : int;
}

let with_lock t f =
  Mutex.lock t.mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.mutex) f

let xml_escape s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (function
      | '&' -> Buffer.add_string buf "&amp;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | '"' -> Buffer.add_string buf "&quot;"
      | '\'' -> Buffer.add_string buf "&apos;"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let respond_xml ~status ~code ~message ~resource () =
  let body =
    Printf.sprintf
      "<?xml version=\"1.0\" \
       encoding=\"UTF-8\"?><Error><Code>%s</Code><Message>%s</Message><Resource>%s</Resource><RequestId>req-mock-%d</RequestId></Error>"
      (xml_escape code) (xml_escape message) (xml_escape resource)
      (Http.Status.to_int status)
  in
  let headers =
    Http.Header.of_list
      [ ("content-type", "application/xml"); ("connection", "close") ]
  in
  Cohttp_eio.Server.respond_string ~headers ~status ~body ()

let parse_iso_amz_date s =
  if String.length s <> 16 || s.[8] <> 'T' || s.[15] <> 'Z' then None
  else
    let sub i n = int_of_string_opt (String.sub s i n) in
    match (sub 0 4, sub 4 2, sub 6 2, sub 9 2, sub 11 2, sub 13 2) with
    | Some y, Some m, Some d, Some hh, Some mm, Some ss ->
        Ptime.of_date_time ((y, m, d), ((hh, mm, ss), 0))
        |> Option.map Ptime.to_float_s
    | _ -> None

let split_raw_target target =
  match String.index_opt target '?' with
  | None -> (target, None)
  | Some idx ->
      let path = String.sub target 0 idx in
      let query =
        String.sub target (idx + 1) (String.length target - idx - 1)
      in
      (path, Some query)

let percent_decode s = Uri.pct_decode s

let parse_raw_query = function
  | None | Some "" -> []
  | Some q ->
      String.split_on_char '&' q
      |> List.filter_map (fun pair ->
          if pair = "" then None
          else
            match String.index_opt pair '=' with
            | None -> Some (percent_decode pair, "")
            | Some idx ->
                let k = String.sub pair 0 idx in
                let v =
                  String.sub pair (idx + 1) (String.length pair - idx - 1)
                in
                Some (percent_decode k, percent_decode v))

let parse_auth_header value =
  let prefix = "AWS4-HMAC-SHA256 " in
  if not (String.starts_with ~prefix value) then None
  else
    let rest =
      String.sub value (String.length prefix)
        (String.length value - String.length prefix)
    in
    let parts =
      String.split_on_char ',' rest
      |> List.map String.trim
      |> List.filter_map (fun kv ->
          match String.index_opt kv '=' with
          | None -> None
          | Some idx ->
              Some
                ( String.trim (String.sub kv 0 idx),
                  String.trim
                    (String.sub kv (idx + 1) (String.length kv - idx - 1)) ))
    in
    match
      ( List.assoc_opt "Credential" parts,
        List.assoc_opt "SignedHeaders" parts,
        List.assoc_opt "Signature" parts )
    with
    | Some cred, Some sh, Some sig_hex -> Some (cred, sh, sig_hex)
    | _ -> None

let pick_signed_headers ~signed_header_names req_headers =
  let wanted = String.split_on_char ';' signed_header_names in
  let lower_req =
    List.map
      (fun (k, v) -> (String.lowercase_ascii (String.trim k), v))
      req_headers
  in
  List.concat_map
    (fun name ->
      let matches = List.filter (fun (k, _) -> String.equal k name) lower_req in
      match matches with [] -> [ (name, "") ] | xs -> xs)
    wanted

let verify_header_sigv4 t ~http_method ~raw_path ~query_params ~headers
    ~auth_value =
  match parse_auth_header auth_value with
  | None -> Error ("InvalidArgument", "Malformed Authorization header")
  | Some (credential_str, signed_header_names, provided_sig) -> (
      match String.split_on_char '/' credential_str with
      | [ ak; date_stamp; region; service; "aws4_request" ] -> (
          if not (String.equal ak t.credentials.access_key_id) then
            Error ("InvalidAccessKeyId", "Unknown access key id")
          else if
            not
              (String.equal region t.credentials.region
              && String.equal service "s3")
          then Error ("SignatureDoesNotMatch", "Credential scope mismatch")
          else
            let lower_headers =
              List.map
                (fun (k, v) -> (String.lowercase_ascii (String.trim k), v))
                headers
            in
            match
              ( List.assoc_opt "x-amz-date" lower_headers,
                List.assoc_opt "x-amz-content-sha256" lower_headers )
            with
            | Some amz_date, Some payload_str ->
                let selected_headers =
                  pick_signed_headers ~signed_header_names headers
                in
                let canonical_headers, canonical_sh =
                  Sigv4.canonicalize_headers selected_headers
                in
                let canonical_uri = if raw_path = "" then "/" else raw_path in
                let canonical_query =
                  Sigv4.canonical_query_string query_params
                in
                let canonical_request =
                  String.concat "\n"
                    [
                      http_method;
                      canonical_uri;
                      canonical_query;
                      canonical_headers;
                      canonical_sh;
                      payload_str;
                    ]
                in
                let scope =
                  Sigv4.credential_scope ~date_stamp ~region ~service
                in
                let string_to_sign =
                  String.concat "\n"
                    [
                      "AWS4-HMAC-SHA256";
                      amz_date;
                      scope;
                      Sigv4.sha256_hex canonical_request;
                    ]
                in
                let signing_key =
                  Sigv4.derive_signing_key
                    ~secret_access_key:t.credentials.secret_access_key
                    ~date_stamp ~region ~service
                in
                let expected_sig =
                  Sigv4.hmac_sha256_hex ~key:signing_key string_to_sign
                in
                if Eqaf.equal expected_sig provided_sig then Ok payload_str
                else
                  Error
                    ( "SignatureDoesNotMatch",
                      "The request signature we calculated does not match the \
                       signature you provided." )
            | _ ->
                Error
                  ( "AccessDenied",
                    "Missing x-amz-date or x-amz-content-sha256 header" ))
      | _ -> Error ("AuthorizationHeaderMalformed", "Invalid Credential field"))

let verify_presigned_query t ~http_method ~raw_path ~query_params ~headers =
  let find k = List.assoc_opt k query_params in
  match
    ( find "X-Amz-Algorithm",
      find "X-Amz-Credential",
      find "X-Amz-Date",
      find "X-Amz-Expires",
      find "X-Amz-SignedHeaders",
      find "X-Amz-Signature" )
  with
  | ( Some "AWS4-HMAC-SHA256",
      Some cred_str,
      Some amz_date,
      Some expires_str,
      Some signed_header_names,
      Some provided_sig ) -> (
      match
        ( String.split_on_char '/' cred_str,
          int_of_string_opt expires_str,
          parse_iso_amz_date amz_date )
      with
      | ( [ ak; date_stamp; region; service; "aws4_request" ],
          Some expires_s,
          Some signed_at_s ) ->
          let now_s = Eio.Time.now t.clock in
          if not (String.equal ak t.credentials.access_key_id) then
            Error ("InvalidAccessKeyId", "Unknown access key id")
          else if expires_s < 1 || expires_s > 604_800 then
            Error ("AuthorizationQueryParametersError", "Invalid X-Amz-Expires")
          else if now_s > signed_at_s +. float_of_int expires_s then
            Error ("AccessDenied", "Request has expired")
          else if
            not
              (String.equal region t.credentials.region
              && String.equal service "s3")
          then Error ("SignatureDoesNotMatch", "Credential scope mismatch")
          else
            let query_without_sig =
              List.filter
                (fun (k, _) -> not (String.equal k "X-Amz-Signature"))
                query_params
            in
            let selected_headers =
              pick_signed_headers ~signed_header_names headers
            in
            let canonical_headers, canonical_sh =
              Sigv4.canonicalize_headers selected_headers
            in
            let canonical_uri = if raw_path = "" then "/" else raw_path in
            let canonical_query =
              Sigv4.canonical_query_string query_without_sig
            in
            let canonical_request =
              String.concat "\n"
                [
                  http_method;
                  canonical_uri;
                  canonical_query;
                  canonical_headers;
                  canonical_sh;
                  "UNSIGNED-PAYLOAD";
                ]
            in
            let scope = Sigv4.credential_scope ~date_stamp ~region ~service in
            let string_to_sign =
              String.concat "\n"
                [
                  "AWS4-HMAC-SHA256";
                  amz_date;
                  scope;
                  Sigv4.sha256_hex canonical_request;
                ]
            in
            let signing_key =
              Sigv4.derive_signing_key
                ~secret_access_key:t.credentials.secret_access_key ~date_stamp
                ~region ~service
            in
            let expected_sig =
              Sigv4.hmac_sha256_hex ~key:signing_key string_to_sign
            in
            if Eqaf.equal expected_sig provided_sig then Ok "UNSIGNED-PAYLOAD"
            else
              Error
                ( "SignatureDoesNotMatch",
                  "Presigned request signature did not match" )
      | _ -> Error ("AuthorizationQueryParametersError", "Malformed query auth")
      )
  | _ -> Error ("AccessDenied", "Missing required SigV4 query parameters")

let extract_object_key t ~raw_path =
  let decoded = percent_decode raw_path in
  let trimmed =
    if String.starts_with ~prefix:"/" decoded then
      String.sub decoded 1 (String.length decoded - 1)
    else decoded
  in
  let bucket_prefix = t.bucket ^ "/" in
  if String.starts_with ~prefix:bucket_prefix trimmed then
    Some
      (String.sub trimmed
         (String.length bucket_prefix)
         (String.length trimmed - String.length bucket_prefix))
  else Some trimmed

(* Streaming file source for GET responses so 16 MiB objects do not inflate RSS. *)
module File_stream_source = struct
  type t = { ic : in_channel; mutable closed : bool }

  let create path =
    let ic = open_in_bin path in
    let s = { ic; closed = false } in
    Gc.finalise
      (fun x ->
        if not x.closed then (
          x.closed <- true;
          close_in_noerr x.ic))
      s;
    s

  let close t =
    if not t.closed then (
      t.closed <- true;
      close_in_noerr t.ic)

  let single_read t dst =
    if t.closed then raise End_of_file;
    let len = min (Cstruct.length dst) 65_536 in
    let bytes = Bytes.create len in
    let n = input t.ic bytes 0 len in
    if n = 0 then (
      close t;
      raise End_of_file)
    else (
      Cstruct.blit_from_bytes bytes 0 dst 0 n;
      n)

  let read_methods = []
end

let file_flow_source =
  let ops = Eio.Flow.Pi.source (module File_stream_source) in
  fun path -> Eio.Resource.T (File_stream_source.create path, ops)

let drain_body_to_file ~file_path body =
  let oc = open_out_bin file_path in
  let ctx = ref (Digestif.SHA256.init ()) in
  let total = ref 0L in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      let buf = Cstruct.create 65_536 in
      let rec loop () =
        match Eio.Flow.single_read body buf with
        | n ->
            let slice = Cstruct.sub buf 0 n in
            ctx :=
              Digestif.SHA256.feed_bigstring !ctx (Cstruct.to_bigarray slice);
            output_string oc (Cstruct.to_string ~len:n buf);
            total := Int64.add !total (Int64.of_int n);
            loop ()
        | exception End_of_file -> ()
      in
      loop ());
  (!total, Digestif.SHA256.(get !ctx |> to_hex))

let drain_body_discard body =
  let buf = Cstruct.create 65_536 in
  let rec loop () =
    match Eio.Flow.single_read body buf with
    | _ -> loop ()
    | exception End_of_file -> ()
  in
  loop ()

let next_object_file t =
  with_lock t (fun () ->
      t.file_seq <- t.file_seq + 1;
      Filename.concat t.store_dir (Printf.sprintf "obj_%06d.bin" t.file_seq))

let handle_request t _conn req body =
  let http_method = Http.Method.to_string (Http.Request.meth req) in
  let raw_target = Http.Request.resource req in
  let raw_path, raw_query = split_raw_target raw_target in
  let query_params = parse_raw_query raw_query in
  let req_headers_h = Http.Request.headers req in
  let headers = Http.Header.to_list req_headers_h in
  let transfer_encoding = Http.Header.get req_headers_h "transfer-encoding" in
  let content_length =
    Http.Header.get req_headers_h "content-length"
    |> Option.map (fun s -> Int64.of_string_opt (String.trim s))
    |> Option.join
  in
  let is_presigned =
    List.exists (fun (k, _) -> String.equal k "X-Amz-Signature") query_params
  in
  let auth_mode = if is_presigned then `Presigned_query else `Header_sigv4 in
  with_lock t (fun () ->
      t.recorded_rev <-
        {
          http_method;
          raw_path;
          raw_query;
          headers;
          transfer_encoding;
          content_length;
          auth_mode;
        }
        :: t.recorded_rev);
  let fault =
    with_lock t (fun () ->
        let f = t.next_fault in
        t.next_fault <- None;
        f)
  in
  match fault with
  | Some f ->
      drain_body_discard body;
      let status = Http.Status.of_int f.status in
      respond_xml ~status ~code:f.s3_code ~message:f.message ~resource:raw_path
        ()
  | None -> (
      let auth_res =
        if is_presigned then
          verify_presigned_query t ~http_method ~raw_path ~query_params ~headers
        else
          match Http.Header.get req_headers_h "authorization" with
          | None -> Error ("AccessDenied", "Missing Authorization header")
          | Some auth_val ->
              verify_header_sigv4 t ~http_method ~raw_path ~query_params
                ~headers ~auth_value:auth_val
      in
      match auth_res with
      | Error (code, message) ->
          drain_body_discard body;
          respond_xml ~status:`Forbidden ~code ~message ~resource:raw_path ()
      | Ok payload_claim -> (
          let key = Option.value (extract_object_key t ~raw_path) ~default:"" in
          match http_method with
          | "PUT" ->
              let is_aws_chunked =
                String.equal payload_claim "STREAMING-AWS4-HMAC-SHA256-PAYLOAD"
              in
              let is_raw_chunked =
                match transfer_encoding with
                | Some te ->
                    String.lowercase_ascii te = "chunked" && not is_aws_chunked
                | None -> false
              in
              if
                is_raw_chunked
                || (Option.is_none content_length && not is_aws_chunked)
              then (
                drain_body_discard body;
                respond_xml ~status:`Length_required
                  ~code:"MissingContentLength"
                  ~message:
                    "You must provide the Content-Length HTTP header on PUT."
                  ~resource:raw_path ())
              else
                let file_path = next_object_file t in
                let size_bytes, actual_sha =
                  drain_body_to_file ~file_path body
                in
                let sha_ok =
                  String.equal payload_claim "UNSIGNED-PAYLOAD"
                  || is_aws_chunked
                  || Eqaf.equal payload_claim actual_sha
                in
                if not sha_ok then (
                  (try Unix.unlink file_path with _ -> ());
                  respond_xml ~status:`Bad_request
                    ~code:"XAmzContentSHA256Mismatch"
                    ~message:"The provided x-amz-content-sha256 did not match"
                    ~resource:raw_path ())
                else
                  let content_type =
                    Option.value
                      (Http.Header.get req_headers_h "content-type")
                      ~default:"application/octet-stream"
                  in
                  let meta_sha =
                    Option.value
                      (Http.Header.get req_headers_h "x-amz-meta-sha256")
                      ~default:actual_sha
                  in
                  let etag = Printf.sprintf "\"%s\"" actual_sha in
                  let obj =
                    {
                      file_path;
                      size_bytes;
                      content_type;
                      sha256_hex = meta_sha;
                      etag;
                    }
                  in
                  with_lock t (fun () ->
                      (match Hashtbl.find_opt t.objects key with
                      | Some prev -> (
                          try Unix.unlink prev.file_path with _ -> ())
                      | None -> ());
                      Hashtbl.replace t.objects key obj);
                  let resp_headers =
                    Http.Header.of_list
                      [ ("etag", etag); ("connection", "close") ]
                  in
                  Cohttp_eio.Server.respond_string ~headers:resp_headers
                    ~status:`OK ~body:"" ()
          | "GET" -> (
              drain_body_discard body;
              match with_lock t (fun () -> Hashtbl.find_opt t.objects key) with
              | None ->
                  respond_xml ~status:`Not_found ~code:"NoSuchKey"
                    ~message:"The specified key does not exist."
                    ~resource:raw_path ()
              | Some obj ->
                  let resp_headers =
                    Http.Header.of_list
                      ([
                         ("content-type", obj.content_type);
                         ("content-length", Int64.to_string obj.size_bytes);
                         ("etag", obj.etag);
                         ("x-amz-meta-sha256", obj.sha256_hex);
                         ("connection", "close");
                       ]
                      @
                      match
                        List.assoc_opt "response-content-disposition"
                          query_params
                      with
                      | Some d -> [ ("content-disposition", d) ]
                      | None -> [])
                  in
                  Cohttp_eio.Server.respond ~headers:resp_headers ~status:`OK
                    ~body:(file_flow_source obj.file_path)
                    ())
          | "HEAD" -> (
              drain_body_discard body;
              match with_lock t (fun () -> Hashtbl.find_opt t.objects key) with
              | None ->
                  Cohttp_eio.Server.respond_string
                    ~headers:(Http.Header.of_list [ ("connection", "close") ])
                    ~status:`Not_found ~body:"" ()
              | Some obj ->
                  let resp_headers =
                    Http.Header.of_list
                      [
                        ("content-type", obj.content_type);
                        ("content-length", Int64.to_string obj.size_bytes);
                        ("etag", obj.etag);
                        ("x-amz-meta-sha256", obj.sha256_hex);
                        ("connection", "close");
                      ]
                  in
                  Cohttp_eio.Server.respond_string ~headers:resp_headers
                    ~status:`OK ~body:"" ())
          | "DELETE" ->
              drain_body_discard body;
              with_lock t (fun () ->
                  match Hashtbl.find_opt t.objects key with
                  | Some prev ->
                      (try Unix.unlink prev.file_path with _ -> ());
                      Hashtbl.remove t.objects key
                  | None -> ());
              Cohttp_eio.Server.respond_string
                ~headers:(Http.Header.of_list [ ("connection", "close") ])
                ~status:`No_content ~body:"" ()
          | other ->
              drain_body_discard body;
              respond_xml ~status:`Method_not_allowed ~code:"MethodNotAllowed"
                ~message:("Unsupported HTTP method: " ^ other)
                ~resource:raw_path ()))

let cleanup_dir dir =
  try
    let entries = Sys.readdir dir in
    Array.iter
      (fun name -> try Unix.unlink (Filename.concat dir name) with _ -> ())
      entries;
    Unix.rmdir dir
  with _ -> ()

let with_server ~sw ~net ~clock ~credentials ~bucket fn =
  let store_dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel-s3-mock-%d-%d" (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1_000_000.0) mod 1_000_000))
  in
  Unix.mkdir store_dir 0o700;
  Fun.protect
    ~finally:(fun () -> cleanup_dir store_dir)
    (fun () ->
      let _ = sw in
      Eio.Switch.run @@ fun server_sw ->
      let socket =
        Eio.Net.listen net ~sw:server_sw ~reuse_addr:true ~backlog:64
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
          credentials;
          bucket;
          clock;
          store_dir;
          mutex = Mutex.create ();
          objects = Hashtbl.create 16;
          recorded_rev = [];
          next_fault = None;
          file_seq = 0;
        }
      in
      let server = Cohttp_eio.Server.make ~callback:(handle_request state) () in
      Eio.Fiber.fork_daemon ~sw:server_sw (fun () ->
          Cohttp_eio.Server.run ~on_error:(fun _ -> ()) socket server);
      fn state)

let endpoint_uri t = Uri.of_string (Printf.sprintf "http://127.0.0.1:%d" t.port)
let port t = t.port
let recorded_requests t = with_lock t (fun () -> List.rev t.recorded_rev)

let fail_next_status t ~status ~s3_code ~message =
  with_lock t (fun () -> t.next_fault <- Some { status; s3_code; message })
