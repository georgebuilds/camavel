(* MIT License. Isolated S3-compatible object storage driver (AWS S3, Cloudflare R2, MinIO). *)

module Req_io = Cohttp.Request.Private.Make (Cohttp_eio.Private.IO)
module Resp_io = Cohttp.Response.Private.Make (Cohttp_eio.Private.IO)

type addressing_style = Virtual_hosted | Path_style

type https_wrapper =
  Uri.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

let issue ~key ~code message =
  Error [ { Camavel.Config.Boot_error.key; code; message } ]

let has_ctl_or_ws s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c <= 0x20 || c >= 0x7f then true else loop (i + 1)
  in
  loop 0

let is_valid_bucket b =
  let len = String.length b in
  if len < 3 || len > 63 then false
  else
    let rec loop i =
      if i >= len then true
      else
        match b.[i] with
        | 'a' .. 'z' | '0' .. '9' | '-' | '.' -> loop (i + 1)
        | _ -> false
    in
    b.[0] <> '-'
    && b.[0] <> '.'
    && b.[len - 1] <> '-'
    && b.[len - 1] <> '.'
    && loop 0

let is_valid_region r =
  let len = String.length r in
  if len = 0 || len > 64 then false
  else
    let rec loop i =
      if i >= len then true
      else
        match r.[i] with
        | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> loop (i + 1)
        | _ -> false
    in
    loop 0

let validate_endpoint_uri ~key u =
  match (Uri.scheme u, Uri.host u) with
  | Some sch, Some host when host <> "" ->
      let sch_l = String.lowercase_ascii sch in
      if sch_l <> "http" && sch_l <> "https" then
        issue ~key ~code:"invalid_endpoint_scheme"
          (Printf.sprintf "%s must use http:// or https://" key)
      else if Option.is_some (Uri.user u) || Option.is_some (Uri.password u)
      then
        issue ~key ~code:"endpoint_userinfo_forbidden"
          (Printf.sprintf "%s must not contain embedded userinfo" key)
      else if Uri.query u <> [] || Option.is_some (Uri.fragment u) then
        issue ~key ~code:"invalid_endpoint"
          (Printf.sprintf "%s must not contain query parameters or fragments"
             key)
      else Ok u
  | _ ->
      issue ~key ~code:"invalid_endpoint"
        (Printf.sprintf "%s must be a valid http:// or https:// endpoint URI"
           key)

module Config = struct
  type t = {
    bucket : string;
    region : string;
    access_key_id : string;
    secret_access_key : Camavel.Secret.t;
    session_token : Camavel.Secret.t option;
    endpoint : Uri.t option;
    addressing_style : addressing_style;
    key_prefix : string option;
    max_put_bytes : int64;
    request_timeout_s : float;
  }

  let default_max_put_bytes = 104_857_600L
  let default_request_timeout_s = 30.0

  let make ~bucket ~region ~access_key_id ~secret_access_key ?session_token
      ?endpoint ?(addressing_style = Virtual_hosted) ?key_prefix
      ?(max_put_bytes = default_max_put_bytes)
      ?(request_timeout_s = default_request_timeout_s) () =
    let open Camavel.Config.Source.Syntax in
    let bucket_trimmed = String.trim bucket in
    let bucket_res =
      if bucket_trimmed = "" then
        issue ~key:"S3_BUCKET" ~code:"empty" "S3_BUCKET cannot be empty"
      else if not (is_valid_bucket bucket_trimmed) then
        issue ~key:"S3_BUCKET" ~code:"invalid_bucket"
          (Printf.sprintf
             "S3_BUCKET must be 3..63 lowercase DNS characters (got %S)"
             bucket_trimmed)
      else Ok bucket_trimmed
    in
    let region_trimmed = String.trim region in
    let region_res =
      if not (is_valid_region region_trimmed) then
        issue ~key:"S3_REGION" ~code:"invalid_region"
          (Printf.sprintf "S3_REGION must match [a-zA-Z0-9_-]+ (got %S)"
             region_trimmed)
      else Ok region_trimmed
    in
    let ak_trimmed = String.trim access_key_id in
    let ak_res =
      if ak_trimmed = "" || has_ctl_or_ws ak_trimmed then
        issue ~key:"AWS_ACCESS_KEY_ID" ~code:"invalid_access_key_id"
          "AWS_ACCESS_KEY_ID must be non-empty and free of whitespace or \
           control characters"
      else Ok ak_trimmed
    in
    let endpoint_res =
      match endpoint with
      | None -> Ok None
      | Some u ->
          Result.map
            (fun valid -> Some valid)
            (validate_endpoint_uri ~key:"S3_ENDPOINT" u)
    in
    let prefix_res =
      match key_prefix with
      | None -> Ok None
      | Some raw -> (
          let trimmed = String.trim raw in
          if trimmed = "" then Ok None
          else
            match Camavel.Storage.validate_key trimmed with
            | Ok valid -> Ok (Some valid)
            | Error (`Invalid_key _) ->
                issue ~key:"S3_KEY_PREFIX" ~code:"invalid_key_prefix"
                  (Printf.sprintf
                     "S3_KEY_PREFIX must be a valid storage key prefix (got %S)"
                     trimmed))
    in
    let max_put_res =
      if Int64.compare max_put_bytes 0L <= 0 then
        issue ~key:"S3_MAX_PUT_BYTES" ~code:"invalid_positive_int64"
          "S3_MAX_PUT_BYTES must be greater than zero"
      else Ok max_put_bytes
    in
    let timeout_res =
      if (not (Float.is_finite request_timeout_s)) || request_timeout_s <= 0.0
      then
        issue ~key:"S3_REQUEST_TIMEOUT_S" ~code:"invalid_positive_float"
          "S3_REQUEST_TIMEOUT_S must be a finite positive number"
      else Ok request_timeout_s
    in
    let+ bucket = bucket_res
    and+ region = region_res
    and+ access_key_id = ak_res
    and+ endpoint = endpoint_res
    and+ key_prefix = prefix_res
    and+ max_put_bytes = max_put_res
    and+ request_timeout_s = timeout_res in
    {
      bucket;
      region;
      access_key_id;
      secret_access_key;
      session_token;
      endpoint;
      addressing_style;
      key_prefix;
      max_put_bytes;
      request_timeout_s;
    }

  let cloudflare_r2 ~account_id ~bucket ~access_key_id ~secret_access_key
      ?(addressing_style = Path_style) ?key_prefix () =
    let acct = String.trim account_id in
    if not (is_valid_region acct) then
      issue ~key:"S3_ENDPOINT" ~code:"invalid_r2_account_id"
        (Printf.sprintf "Cloudflare R2 account_id is invalid: %S" acct)
    else
      let endpoint =
        Uri.of_string
          (Printf.sprintf "https://%s.r2.cloudflarestorage.com" acct)
      in
      make ~bucket ~region:"auto" ~access_key_id ~secret_access_key ~endpoint
        ~addressing_style ?key_prefix ()

  let minio ~endpoint ~bucket ?(region = "us-east-1") ~access_key_id
      ~secret_access_key ?key_prefix () =
    let trimmed = String.trim endpoint in
    if trimmed = "" || has_ctl_or_ws trimmed then
      issue ~key:"S3_ENDPOINT" ~code:"invalid_endpoint"
        "MinIO endpoint must be a valid http:// or https:// URL"
    else
      make ~bucket ~region ~access_key_id ~secret_access_key
        ~endpoint:(Uri.of_string trimmed) ~addressing_style:Path_style
        ?key_prefix ()

  let decode src =
    let open Camavel.Config.Source.Syntax in
    let require_nonempty = Camavel.Config.Source.require_nonempty in
    let optional_nonempty = Camavel.Config.Source.optional_nonempty in
    let bucket_res = require_nonempty src ~key:"S3_BUCKET" in
    let region_res =
      match optional_nonempty src ~key:"S3_REGION" with
      | None -> Ok "us-east-1"
      | Some r -> Ok r
    in
    let ak_res = require_nonempty src ~key:"AWS_ACCESS_KEY_ID" in
    let sk_res =
      match require_nonempty src ~key:"AWS_SECRET_ACCESS_KEY" with
      | Error _ as e -> e
      | Ok raw -> (
          match Camavel.Secret.of_nonempty_token raw with
          | Ok s -> Ok s
          | Error `Empty ->
              issue ~key:"AWS_SECRET_ACCESS_KEY" ~code:"empty"
                "AWS_SECRET_ACCESS_KEY cannot be empty")
    in
    let session_token_res =
      match optional_nonempty src ~key:"AWS_SESSION_TOKEN" with
      | None -> Ok None
      | Some raw -> (
          match Camavel.Secret.of_nonempty_token raw with
          | Ok s -> Ok (Some s)
          | Error `Empty -> Ok None)
    in
    let endpoint_res =
      match optional_nonempty src ~key:"S3_ENDPOINT" with
      | None -> Ok None
      | Some raw ->
          if has_ctl_or_ws raw then
            issue ~key:"S3_ENDPOINT" ~code:"invalid_endpoint"
              "S3_ENDPOINT contains invalid characters"
          else
            Result.map
              (fun u -> Some u)
              (validate_endpoint_uri ~key:"S3_ENDPOINT" (Uri.of_string raw))
    in
    let style_res =
      match optional_nonempty src ~key:"S3_ADDRESSING_STYLE" with
      | None -> Ok Virtual_hosted
      | Some raw -> (
          match String.lowercase_ascii raw with
          | "virtual_hosted" | "virtual-hosted" -> Ok Virtual_hosted
          | "path_style" | "path-style" -> Ok Path_style
          | other ->
              issue ~key:"S3_ADDRESSING_STYLE" ~code:"invalid_addressing_style"
                (Printf.sprintf
                   "S3_ADDRESSING_STYLE must be virtual_hosted or path_style \
                    (got %S)"
                   other))
    in
    let key_prefix = optional_nonempty src ~key:"S3_KEY_PREFIX" in
    let max_put_res =
      match optional_nonempty src ~key:"S3_MAX_PUT_BYTES" with
      | None -> Ok default_max_put_bytes
      | Some raw -> (
          match Int64.of_string_opt raw with
          | Some n when Int64.compare n 0L > 0 -> Ok n
          | _ ->
              issue ~key:"S3_MAX_PUT_BYTES" ~code:"invalid_positive_int64"
                (Printf.sprintf
                   "S3_MAX_PUT_BYTES must be a positive integer (got %S)" raw))
    in
    let timeout_res =
      match optional_nonempty src ~key:"S3_REQUEST_TIMEOUT_S" with
      | None -> Ok default_request_timeout_s
      | Some raw -> (
          match float_of_string_opt raw with
          | Some f when Float.is_finite f && f > 0.0 -> Ok f
          | _ ->
              issue ~key:"S3_REQUEST_TIMEOUT_S" ~code:"invalid_positive_float"
                (Printf.sprintf
                   "S3_REQUEST_TIMEOUT_S must be a positive finite number (got \
                    %S)"
                   raw))
    in
    let decoded =
      let+ bucket = bucket_res
      and+ region = region_res
      and+ access_key_id = ak_res
      and+ secret_access_key = sk_res
      and+ session_token = session_token_res
      and+ endpoint = endpoint_res
      and+ addressing_style = style_res
      and+ max_put_bytes = max_put_res
      and+ request_timeout_s = timeout_res in
      ( bucket,
        region,
        access_key_id,
        secret_access_key,
        session_token,
        endpoint,
        addressing_style,
        max_put_bytes,
        request_timeout_s )
    in
    match decoded with
    | Error _ as e -> e
    | Ok
        ( bucket,
          region,
          access_key_id,
          secret_access_key,
          session_token,
          endpoint,
          addressing_style,
          max_put_bytes,
          request_timeout_s ) ->
        make ~bucket ~region ~access_key_id ~secret_access_key ?session_token
          ?endpoint ~addressing_style ?key_prefix ~max_put_bytes
          ~request_timeout_s ()

  let pp_addressing_style fmt = function
    | Virtual_hosted -> Format.pp_print_string fmt "virtual_hosted"
    | Path_style -> Format.pp_print_string fmt "path_style"

  let pp fmt cfg =
    Format.fprintf fmt
      "{ bucket = %S; region = %S; access_key_id = %S; secret_access_key = %a; \
       session_token = %a; endpoint = %a; addressing_style = %a; key_prefix = \
       %a; max_put_bytes = %Ld; request_timeout_s = %.2f }"
      cfg.bucket cfg.region cfg.access_key_id Camavel.Secret.pp
      cfg.secret_access_key
      (Format.pp_print_option
         ~none:(fun f () -> Format.pp_print_string f "None")
         (fun f s -> Format.fprintf f "Some %a" Camavel.Secret.pp s))
      cfg.session_token
      (Format.pp_print_option
         ~none:(fun f () -> Format.pp_print_string f "None")
         (fun f u -> Format.fprintf f "Some %S" (Uri.to_string u)))
      cfg.endpoint pp_addressing_style cfg.addressing_style
      (Format.pp_print_option
         ~none:(fun f () -> Format.pp_print_string f "None")
         (fun f p -> Format.fprintf f "Some %S" p))
      cfg.key_prefix cfg.max_put_bytes cfg.request_timeout_s
end

type resolved_target = {
  uri : Uri.t;
  scheme : string;
  host_header : string;
  raw_path : string;
}

let strip_trailing_slashes s =
  let rec loop n =
    if n > 0 && s.[n - 1] = '/' then loop (n - 1) else String.sub s 0 n
  in
  loop (String.length s)

let resolve_target (config : Config.t) ~key =
  match Camavel.Storage.validate_key key with
  | Error (`Invalid_key k) -> Error (`Invalid_key k)
  | Ok valid_key -> (
      let full_key =
        match config.key_prefix with
        | None -> valid_key
        | Some pref -> pref ^ "/" ^ valid_key
      in
      let base_uri =
        match config.endpoint with
        | Some u -> u
        | None ->
            Uri.of_string
              (Printf.sprintf "https://s3.%s.amazonaws.com" config.region)
      in
      match (Uri.scheme base_uri, Uri.host base_uri) with
      | Some sch, Some base_host when base_host <> "" ->
          let scheme = String.lowercase_ascii sch in
          let base_host_l = String.lowercase_ascii base_host in
          let port_suffix =
            match Uri.port base_uri with
            | None -> ""
            | Some 80 when scheme = "http" -> ""
            | Some 443 when scheme = "https" -> ""
            | Some p -> Printf.sprintf ":%d" p
          in
          let base_path = strip_trailing_slashes (Uri.path base_uri) in
          let eff_host, raw_path =
            match config.addressing_style with
            | Virtual_hosted ->
                (config.bucket ^ "." ^ base_host_l, base_path ^ "/" ^ full_key)
            | Path_style ->
                (base_host_l, base_path ^ "/" ^ config.bucket ^ "/" ^ full_key)
          in
          let host_header = eff_host ^ port_suffix in
          let canonical_path = Sigv4.canonical_uri_of_path raw_path in
          let uri =
            Uri.of_string
              (Printf.sprintf "%s://%s%s" scheme host_header canonical_path)
          in
          Ok { uri; scheme; host_header; raw_path }
      | _ -> Error (`Io_error "S3 endpoint URI is missing scheme or host"))

type t = {
  config : Config.t;
  net : [ `Generic ] Eio.Net.ty Eio.Resource.t;
  fs : Eio.Fs.dir_ty Eio.Path.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  https : https_wrapper option;
  scratch_dir : Eio.Fs.dir_ty Eio.Path.t option;
}

let make ~config ~net ~fs ~clock ?https ?scratch_dir () =
  {
    config;
    net :> [ `Generic ] Eio.Net.ty Eio.Resource.t;
    fs;
    clock;
    https;
    scratch_dir;
  }

let credentials_of_config (cfg : Config.t) : Sigv4.credentials =
  {
    access_key_id = cfg.access_key_id;
    secret_access_key = cfg.secret_access_key;
    session_token = cfg.session_token;
    region = cfg.region;
  }

let current_timestamp t =
  match Sigv4.timestamp_of_epoch_s (Eio.Time.now t.clock) with
  | Ok ts -> Ok ts
  | Error msg -> Error (`Io_error msg)

let connect_socket ~sw t (uri : Uri.t) =
  let scheme =
    Uri.scheme uri |> Option.value ~default:"http" |> String.lowercase_ascii
  in
  let host = Uri.host_with_default ~default:"localhost" uri in
  let service =
    match Uri.port uri with
    | Some p -> string_of_int p
    | None -> if scheme = "https" then "443" else "80"
  in
  match Eio.Net.getaddrinfo_stream ~service t.net host with
  | [] ->
      Error
        (`Io_error (Printf.sprintf "S3 DNS resolution failed for host %S" host))
  | addr :: _ -> (
      let raw_conn =
        (Eio.Net.connect ~sw t.net addr
          :> [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t)
      in
      match scheme with
      | "http" -> Ok raw_conn
      | "https" -> (
          match t.https with
          | None ->
              Error
                (`Io_error
                   "S3 HTTPS endpoint requires an explicit ~https TLS wrapper")
          | Some wrap -> Ok (wrap uri raw_conn))
      | other ->
          Error
            (`Io_error (Printf.sprintf "Unsupported S3 URI scheme %S" other)))

(* Fixed Eio.Flow.source wrapper over Cohttp response body reader
   (correctly blits from [pos] when [output_length < available]). *)
module Safe_reader_flow = struct
  type t = {
    read_chunk : unit -> Cohttp.Transfer.chunk;
    mutable buffered : (string * int) option;
    mutable eof : bool;
  }

  let create read_chunk = { read_chunk; buffered = None; eof = false }

  let single_read t dst =
    let dst_len = Cstruct.length dst in
    let send buf pos =
      let avail = String.length buf - pos in
      if dst_len >= avail then (
        Cstruct.blit_from_string buf pos dst 0 avail;
        t.buffered <- None;
        avail)
      else (
        Cstruct.blit_from_string buf pos dst 0 dst_len;
        t.buffered <- Some (buf, pos + dst_len);
        dst_len)
    in
    let rec next () =
      match t.buffered with
      | Some (buf, pos) -> send buf pos
      | None -> (
          if t.eof then raise End_of_file
          else
            match t.read_chunk () with
            | Cohttp.Transfer.Done ->
                t.eof <- true;
                raise End_of_file
            | Cohttp.Transfer.Chunk data ->
                if String.length data = 0 then next () else send data 0
            | Cohttp.Transfer.Final_chunk data ->
                t.eof <- true;
                if String.length data = 0 then raise End_of_file
                else send data 0)
    in
    next ()

  let read_methods = []
end

let max_response_buf_size = 1024 * 1024

let flow_of_body_reader =
  let handler = Eio.Flow.Pi.source (module Safe_reader_flow) in
  fun ~clock ~timeout ~size reader ->
    let remaining = ref size in
    let read () =
      let chunk =
        Eio.Time.with_timeout_exn clock timeout (fun () ->
            Resp_io.read_body_chunk reader)
      in
      let n =
        match chunk with
        | Cohttp.Transfer.Done -> 0
        | Chunk s | Final_chunk s -> String.length s
      in
      remaining := Int64.sub !remaining (Int64.of_int n);
      (match chunk with
      | (Cohttp.Transfer.Done | Final_chunk _) when !remaining > 0L ->
          failwith "Incomplete S3 response"
      | _ -> ());
      chunk
    in
    Eio.Resource.T (Safe_reader_flow.create read, handler)

let read_bounded_body ~max_bytes resp input =
  match Cohttp.Response.has_body resp with
  | `No -> ""
  | `Yes | `Unknown ->
      let reader = Resp_io.make_body_reader resp input in
      let buf = Buffer.create 512 in
      let rec loop remaining =
        if remaining <= 0 then ()
        else
          match Resp_io.read_body_chunk reader with
          | Cohttp.Transfer.Done -> ()
          | Cohttp.Transfer.Chunk s ->
              let take = min remaining (String.length s) in
              Buffer.add_substring buf s 0 take;
              loop (remaining - take)
          | Cohttp.Transfer.Final_chunk s ->
              let take = min remaining (String.length s) in
              Buffer.add_substring buf s 0 take
      in
      loop max_bytes;
      Buffer.contents buf

let format_s3_error ~op ~status_code ~body =
  match S3_xml.parse_error_xml ~max_bytes:16_384 body with
  | Some env ->
      let req_part =
        match env.request_id with
        | Some rid -> Printf.sprintf ", request_id=%s" rid
        | None -> ""
      in
      let msg_part =
        if env.message = "" then "" else Printf.sprintf ": %s" env.message
      in
      Printf.sprintf "S3 %s failed (%d %s%s)%s" op status_code env.code req_part
        msg_part
  | None -> Printf.sprintf "S3 %s failed (HTTP %d)" op status_code

let is_entity_too_large ~status_code ~body =
  if status_code = 413 then true
  else if status_code = 400 then
    match S3_xml.parse_error_xml ~max_bytes:16_384 body with
    | Some env -> String.equal env.code "EntityTooLarge"
    | None -> false
  else false

let headers_of_list pairs =
  let h = Http.Header.init () in
  let h = List.fold_left (fun acc (k, v) -> Http.Header.add acc k v) h pairs in
  Http.Header.add_unless_exists h "connection" "close"

let decode_meta_from_headers ~clock ~key headers =
  let size_bytes =
    match Http.Header.get headers "content-length" with
    | Some s -> Option.value (Int64.of_string_opt (String.trim s)) ~default:0L
    | None -> 0L
  in
  let content_type =
    match Http.Header.get headers "content-type" with
    | Some ct when String.trim ct <> "" -> String.trim ct
    | _ -> "application/octet-stream"
  in
  let sha256_hex =
    match Http.Header.get headers "x-amz-meta-sha256" with
    | Some h when String.trim h <> "" -> String.trim h
    | _ -> ""
  in
  {
    Camavel.Storage.key;
    size_bytes;
    content_type;
    sha256_hex;
    updated_at_s = Eio.Time.now clock;
  }

let with_io ~op f =
  try f () with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn ->
      Error
        (`Io_error
           (Printf.sprintf "S3 %s I/O error: %s" op (Printexc.to_string exn)))

let with_timeout_io t ~op f =
  with_io ~op (fun () ->
      match
        Eio.Time.with_timeout t.clock t.config.request_timeout_s (fun () ->
            Ok (f ()))
      with
      | Ok res -> res
      | Error `Timeout ->
          Error
            (`Io_error
               (Printf.sprintf "S3 %s timed out after %.1fs" op
                  t.config.request_timeout_s)))

let random_scratch_name () =
  let k = Camavel.Storage.Key.generate () |> Camavel.Storage.Key.to_string in
  let safe = String.map (fun c -> if c = '/' then '-' else c) k in
  Printf.sprintf ".camavel-s3-put-%d-%s.part" (Unix.getpid ()) safe

let resolve_scratch_dir t =
  match t.scratch_dir with
  | Some d -> d
  | None -> Eio.Path.(t.fs / Filename.get_temp_dir_name ())

let send_fixed_put t ~target ~signed ~byte_size ~write_body =
  with_timeout_io t ~op:"PUT" (fun () ->
      Eio.Switch.run @@ fun sw ->
      match connect_socket ~sw t target.uri with
      | Error _ as e -> e
      | Ok conn -> (
          let headers = headers_of_list signed.Sigv4.headers_to_send in
          let req =
            Cohttp.Request.make_for_client ~headers ~chunked:false
              ~body_length:byte_size `PUT target.uri
          in
          let resp_p, resp_r = Eio.Promise.create () in
          let write_err = ref None in
          Eio.Buf_write.with_flow conn (fun output ->
              Eio.Fiber.first
                (fun () ->
                  Eio.Fiber.both
                    (fun () ->
                      try
                        Req_io.write ~flush:true write_body req output;
                        Eio.Buf_write.flush output
                      with
                      | Eio.Cancel.Cancelled _ as exn -> raise exn
                      | exn ->
                          if Option.is_none (Eio.Promise.peek resp_p) then
                            write_err := Some exn)
                    (fun () ->
                      let input =
                        Eio.Buf_read.of_flow ~max_size:max_response_buf_size
                          conn
                      in
                      let res =
                        match Resp_io.read input with
                        | `Ok resp ->
                            let code =
                              Http.Status.to_int (Http.Response.status resp)
                            in
                            let body =
                              read_bounded_body ~max_bytes:16_384 resp input
                            in
                            Ok (code, body)
                        | `Eof ->
                            Error
                              (`Io_error
                                 "S3 PUT connection closed before response")
                        | `Invalid reason ->
                            Error
                              (`Io_error
                                 (Printf.sprintf
                                    "S3 PUT invalid HTTP response: %s" reason))
                      in
                      Eio.Promise.resolve resp_r res))
                (fun () ->
                  let _ = Eio.Promise.await resp_p in
                  ()));
          match Eio.Promise.peek resp_p with
          | Some res -> res
          | None -> (
              match !write_err with
              | Some exn ->
                  Error
                    (`Io_error
                       (Printf.sprintf "S3 PUT write error: %s"
                          (Printexc.to_string exn)))
              | None -> Error (`Io_error "S3 PUT did not receive a response"))))

let put_stream t ~key ~content_type ?max_bytes source =
  let limit = Option.value max_bytes ~default:t.config.max_put_bytes in
  match resolve_target t.config ~key with
  | Error _ as err -> err
  | Ok target ->
      let valid_key = Result.get_ok (Camavel.Storage.validate_key key) in
      let scratch_dir = resolve_scratch_dir t in
      let tmp_path = Eio.Path.(scratch_dir / random_scratch_name ()) in
      let cleanup () =
        Eio.Cancel.protect (fun () ->
            try Eio.Path.unlink ~missing_ok:true tmp_path with _ -> ())
      in
      Fun.protect ~finally:cleanup (fun () ->
          let stage_res =
            try
              Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 scratch_dir;
              let ctx = ref (Digestif.SHA256.init ()) in
              let total = ref 0L in
              let exceeded = ref None in
              Eio.Path.with_open_out ~follow:false ~create:(`Exclusive 0o600)
                tmp_path (fun sink ->
                  let buf = Cstruct.create 65_536 in
                  let rec loop () =
                    match Eio.Flow.single_read source buf with
                    | n ->
                        let next_total = Int64.add !total (Int64.of_int n) in
                        if Int64.compare next_total limit > 0 then
                          exceeded := Some limit
                        else
                          let chunk = Cstruct.sub buf 0 n in
                          ctx :=
                            Digestif.SHA256.feed_bigstring !ctx
                              (Cstruct.to_bigarray chunk);
                          Eio.Flow.write sink [ chunk ];
                          total := next_total;
                          loop ()
                    | exception End_of_file -> ()
                  in
                  loop ());
              match !exceeded with
              | Some lim -> Error (`Quota_exceeded lim)
              | None ->
                  let sha256_hex = Digestif.SHA256.(get !ctx |> to_hex) in
                  Ok (!total, sha256_hex)
            with
            | Eio.Cancel.Cancelled _ as exn -> raise exn
            | exn ->
                Error
                  (`Io_error
                     (Printf.sprintf "S3 staging error: %s"
                        (Printexc.to_string exn)))
          in
          match stage_res with
          | Error _ as err -> err
          | Ok (byte_size, sha256_hex) -> (
              match current_timestamp t with
              | Error _ as err -> err
              | Ok timestamp -> (
                  let signed =
                    Sigv4.sign_request
                      ~credentials:(credentials_of_config t.config)
                      ~timestamp ~http_method:"PUT" ~raw_path:target.raw_path
                      ~query_params:[]
                      ~headers:
                        [
                          ("Host", target.host_header);
                          ("Content-Type", content_type);
                          ("Content-Length", Int64.to_string byte_size);
                          ("x-amz-meta-sha256", sha256_hex);
                        ]
                      ~payload:(Sigv4.Signed_sha256 sha256_hex) ()
                  in
                  let write_body writer =
                    Eio.Path.with_open_in ~follow:false tmp_path
                      (fun file_flow ->
                        let buf = Cstruct.create 65_536 in
                        let rec loop () =
                          match Eio.Flow.single_read file_flow buf with
                          | n ->
                              Req_io.write_body writer
                                (Cstruct.to_string ~len:n buf);
                              loop ()
                          | exception End_of_file -> ()
                        in
                        loop ())
                  in
                  match
                    send_fixed_put t ~target ~signed ~byte_size ~write_body
                  with
                  | Error _ as err -> err
                  | Ok (code, _body) when code = 200 || code = 201 || code = 204
                    ->
                      Ok
                        {
                          Camavel.Storage.key = valid_key;
                          size_bytes = byte_size;
                          content_type;
                          sha256_hex;
                          updated_at_s = Eio.Time.now t.clock;
                        }
                  | Ok (status_code, body) ->
                      if is_entity_too_large ~status_code ~body then
                        Error (`Quota_exceeded limit)
                      else
                        Error
                          (`Io_error
                             (format_s3_error ~op:"PUT" ~status_code ~body)))))

let put t ~key ~content_type data =
  let src = Eio.Flow.string_source data in
  put_stream t ~key ~content_type (src :> Eio.Flow.source_ty Eio.Resource.t)

let send_empty_body_request ~sw t ~op ~meth ~target ~signed =
  match connect_socket ~sw t target.uri with
  | Error _ as err -> err
  | Ok conn -> (
      let headers = headers_of_list signed.Sigv4.headers_to_send in
      let req =
        Cohttp.Request.make_for_client ~headers ~chunked:false ~body_length:0L
          meth target.uri
      in
      Eio.Buf_write.with_flow conn (fun output ->
          Req_io.write ~flush:true (fun _ -> ()) req output;
          Eio.Buf_write.flush output);
      let input = Eio.Buf_read.of_flow ~max_size:max_response_buf_size conn in
      match Resp_io.read input with
      | `Ok resp -> Ok (resp, input)
      | `Eof ->
          Error
            (`Io_error
               (Printf.sprintf "S3 %s connection closed before response" op))
      | `Invalid reason ->
          Error
            (`Io_error
               (Printf.sprintf "S3 %s invalid HTTP response: %s" op reason)))

let get_stream t ~key consumer =
  match resolve_target t.config ~key with
  | Error _ as err -> err
  | Ok target -> (
      let valid_key = Result.get_ok (Camavel.Storage.validate_key key) in
      match current_timestamp t with
      | Error _ as err -> err
      | Ok timestamp -> (
          let signed =
            Sigv4.sign_request
              ~credentials:(credentials_of_config t.config)
              ~timestamp ~http_method:"GET" ~raw_path:target.raw_path
              ~query_params:[]
              ~headers:[ ("Host", target.host_header) ]
              ~payload:(Sigv4.Signed_sha256 Sigv4.empty_sha256_hex) ()
          in
          Eio.Switch.run @@ fun sw ->
          match
            with_timeout_io t ~op:"GET" (fun () ->
                match
                  send_empty_body_request ~sw t ~op:"GET" ~meth:`GET ~target
                    ~signed
                with
                | Error _ as err -> err
                | Ok (resp, input) ->
                    let status_code =
                      Http.Status.to_int (Http.Response.status resp)
                    in
                    if status_code = 200 then
                      let meta =
                        decode_meta_from_headers ~clock:t.clock ~key:valid_key
                          (Http.Response.headers resp)
                      in
                      let flow =
                        match Cohttp.Response.has_body resp with
                        | `No ->
                            (Eio.Flow.string_source ""
                              :> Eio.Flow.source_ty Eio.Resource.t)
                        | `Yes | `Unknown ->
                            flow_of_body_reader ~clock:t.clock
                              ~timeout:t.config.request_timeout_s
                              ~size:meta.size_bytes
                              (Resp_io.make_body_reader resp input)
                      in
                      Ok (fun () -> Ok (consumer flow meta))
                    else if status_code = 404 then Error (`Not_found valid_key)
                    else
                      let body =
                        read_bounded_body ~max_bytes:16_384 resp input
                      in
                      Error
                        (`Io_error
                           (format_s3_error ~op:"GET" ~status_code ~body)))
          with
          | Error _ as e -> e
          | Ok consume -> with_io ~op:"GET" consume))

let get t ~key =
  get_stream t ~key (fun flow meta ->
      let buf = Buffer.create 4096 in
      let chunk = Cstruct.create 65_536 in
      let ctx = ref (Digestif.SHA256.init ()) in
      let total = ref 0L in
      let rec loop () =
        match Eio.Flow.single_read flow chunk with
        | n ->
            let slice = Cstruct.sub chunk 0 n in
            ctx :=
              Digestif.SHA256.feed_bigstring !ctx (Cstruct.to_bigarray slice);
            Buffer.add_string buf (Cstruct.to_string ~len:n chunk);
            total := Int64.add !total (Int64.of_int n);
            loop ()
        | exception End_of_file -> ()
      in
      loop ();
      let sha256_hex = Digestif.SHA256.(get !ctx |> to_hex) in
      if
        meta.sha256_hex <> ""
        && String.lowercase_ascii meta.sha256_hex <> sha256_hex
      then failwith "S3 response checksum mismatch";
      let size_bytes =
        if Int64.compare meta.size_bytes 0L > 0 then meta.size_bytes else !total
      in
      (Buffer.contents buf, { meta with sha256_hex; size_bytes }))

let head_object t ~key =
  match resolve_target t.config ~key with
  | Error _ as err -> err
  | Ok target -> (
      let valid_key = Result.get_ok (Camavel.Storage.validate_key key) in
      match current_timestamp t with
      | Error _ as err -> err
      | Ok timestamp ->
          let signed =
            Sigv4.sign_request
              ~credentials:(credentials_of_config t.config)
              ~timestamp ~http_method:"HEAD" ~raw_path:target.raw_path
              ~query_params:[]
              ~headers:[ ("Host", target.host_header) ]
              ~payload:(Sigv4.Signed_sha256 Sigv4.empty_sha256_hex) ()
          in
          with_timeout_io t ~op:"HEAD" (fun () ->
              Eio.Switch.run @@ fun sw ->
              match
                send_empty_body_request ~sw t ~op:"HEAD" ~meth:`HEAD ~target
                  ~signed
              with
              | Error _ as err -> err
              | Ok (resp, _input) ->
                  let status_code =
                    Http.Status.to_int (Http.Response.status resp)
                  in
                  if status_code = 200 then
                    Ok
                      (Some
                         (decode_meta_from_headers ~clock:t.clock ~key:valid_key
                            (Http.Response.headers resp)))
                  else if status_code = 404 then Ok None
                  else
                    Error
                      (`Io_error
                         (Printf.sprintf "S3 HEAD failed (HTTP %d)" status_code)))
      )

let delete_object t ~key =
  match resolve_target t.config ~key with
  | Error _ as err -> err
  | Ok target -> (
      match current_timestamp t with
      | Error _ as err -> err
      | Ok timestamp ->
          let signed =
            Sigv4.sign_request
              ~credentials:(credentials_of_config t.config)
              ~timestamp ~http_method:"DELETE" ~raw_path:target.raw_path
              ~query_params:[]
              ~headers:[ ("Host", target.host_header) ]
              ~payload:(Sigv4.Signed_sha256 Sigv4.empty_sha256_hex) ()
          in
          with_timeout_io t ~op:"DELETE" (fun () ->
              Eio.Switch.run @@ fun sw ->
              match
                send_empty_body_request ~sw t ~op:"DELETE" ~meth:`DELETE ~target
                  ~signed
              with
              | Error _ as err -> err
              | Ok (resp, input) ->
                  let status_code =
                    Http.Status.to_int (Http.Response.status resp)
                  in
                  if status_code = 204 || status_code = 200 || status_code = 404
                  then Ok ()
                  else
                    let body = read_bounded_body ~max_bytes:16_384 resp input in
                    Error
                      (`Io_error
                         (format_s3_error ~op:"DELETE" ~status_code ~body))))

let presign_get t ~key ~expires_in_s ?response_content_disposition () =
  match resolve_target t.config ~key with
  | Error e -> Error (e :> Camavel.Storage.presign_error)
  | Ok target -> (
      let now_s = Eio.Time.now t.clock in
      match Sigv4.timestamp_of_epoch_s now_s with
      | Error msg -> Error (`Io_error msg)
      | Ok timestamp -> (
          let extra_query =
            match response_content_disposition with
            | Some disp -> [ ("response-content-disposition", disp) ]
            | None -> []
          in
          match
            Sigv4.presign_request
              ~credentials:(credentials_of_config t.config)
              ~timestamp ~expires_in_s ~scheme:target.scheme
              ~host_header:target.host_header ~http_method:"GET"
              ~raw_path:target.raw_path ~extra_query ()
          with
          | Error (`Invalid_presign_ttl ttl) -> Error (`Invalid_presign_ttl ttl)
          | Ok out ->
              Ok
                {
                  Camavel.Storage.url = out.url;
                  http_method = `GET;
                  expires_at_s = now_s +. float_of_int expires_in_s;
                  required_headers = out.required_headers;
                }))

let presign_put t ~key ~expires_in_s ?content_type () =
  match resolve_target t.config ~key with
  | Error e -> Error (e :> Camavel.Storage.presign_error)
  | Ok target -> (
      let now_s = Eio.Time.now t.clock in
      match Sigv4.timestamp_of_epoch_s now_s with
      | Error msg -> Error (`Io_error msg)
      | Ok timestamp -> (
          let signed_headers =
            match content_type with
            | Some ct -> [ ("Content-Type", ct) ]
            | None -> []
          in
          match
            Sigv4.presign_request
              ~credentials:(credentials_of_config t.config)
              ~timestamp ~expires_in_s ~scheme:target.scheme
              ~host_header:target.host_header ~http_method:"PUT"
              ~raw_path:target.raw_path ~signed_headers ()
          with
          | Error (`Invalid_presign_ttl ttl) -> Error (`Invalid_presign_ttl ttl)
          | Ok out ->
              Ok
                {
                  Camavel.Storage.url = out.url;
                  http_method = `PUT;
                  expires_at_s = now_s +. float_of_int expires_in_s;
                  required_headers = out.required_headers;
                }))

let driver_name = "s3"

let to_storage drv =
  let exists ~key =
    match head_object drv ~key with
    | Ok (Some _) -> Ok true
    | Ok None -> Ok false
    | Error _ as err -> err
  in
  let presign ~key ~http_method ~expires_in_s ?content_type () =
    match http_method with
    | `GET -> presign_get drv ~key ~expires_in_s ()
    | `PUT -> presign_put drv ~key ~expires_in_s ?content_type ()
  in
  Camavel.Storage.Driver.make ~driver_name
    ~put:(fun ~key ~content_type data -> put drv ~key ~content_type data)
    ~put_stream:(fun ~key ~content_type ?max_bytes src ->
      put_stream drv ~key ~content_type ?max_bytes src)
    ~get:(fun ~key -> get drv ~key)
    ~with_stream:(fun ~key fn -> get_stream drv ~key fn)
    ~exists
    ~delete:(fun ~key -> delete_object drv ~key)
    ~presign ()

(* Preserved compatibility helpers *)
type credentials = {
  access_key_id : string;
  secret_access_key : string;
  region : string;
}

let sha256_hex = Sigv4.sha256_hex

let sign_sigv4_authorization ~credentials ~amz_date ~date_stamp ~http_method
    ~canonical_uri ~payload_sha256_hex ~host =
  let secret_access_key =
    match Camavel.Secret.of_nonempty_token credentials.secret_access_key with
    | Ok s -> s
    | Error `Empty -> invalid_arg "secret_access_key cannot be empty"
  in
  let creds : Sigv4.credentials =
    {
      access_key_id = credentials.access_key_id;
      secret_access_key;
      session_token = None;
      region = credentials.region;
    }
  in
  let signed =
    Sigv4.sign_request ~credentials:creds
      ~timestamp:{ Sigv4.amz_date; date_stamp }
      ~http_method ~raw_path:canonical_uri ~query_params:[]
      ~headers:[ ("Host", host) ]
      ~payload:(Sigv4.Signed_sha256 payload_sha256_hex) ()
  in
  signed.authorization_header
