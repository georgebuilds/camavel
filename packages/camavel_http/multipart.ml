(* MIT License. Bounded-memory streaming multipart/form-data parser over multipart_form-eio. *)

type limits = {
  max_files : int;
  max_fields : int;
  max_field_bytes : int;
  max_file_bytes : int64;
  max_total_bytes : int;
  allowed_mimes : Mime_sniff.verified_mime list;
  max_image_width : int;
  max_image_height : int;
}

let default_limits =
  {
    max_files = 5;
    max_fields = 32;
    max_field_bytes = 16_384;
    max_file_bytes = 10_485_760L;
    max_total_bytes = 11_534_336;
    allowed_mimes = Mime_sniff.default_allowlist;
    max_image_width = Mime_sniff.default_max_image_width;
    max_image_height = Mime_sniff.default_max_image_height;
  }

type staged_file = {
  field_name : string;
  original_filename : string;
  client_content_type : string option;
  detected_mime : Mime_sniff.verified_mime;
  mime_type : string;
  byte_size : int64;
  sha256_hex : string;
  temp_path : Eio.Fs.dir_ty Eio.Path.t;
  mark_promoted : unit -> unit;
  cleanup : unit -> unit;
}

type parsed = { fields : (string * string) list; files : staged_file list }

type error =
  | Missing_or_invalid_content_type of string
  | Malformed_multipart of string
  | Too_many_files of { max_files : int }
  | Too_many_fields of { max_fields : int }
  | Field_too_large of { field_name : string; max_field_bytes : int }
  | File_too_large of { field_name : string; max_file_bytes : int64 }
  | Total_bytes_exceeded of { max_total_bytes : int }
  | Mime_rejected of {
      field_name : string;
      original_filename : string;
      rejection : Mime_sniff.rejection;
    }
  | Storage_io_error of string

let is_payload_too_large = function
  | Too_many_files _ | Too_many_fields _ | Field_too_large _ | File_too_large _
  | Total_bytes_exceeded _ ->
      true
  | Missing_or_invalid_content_type _ | Malformed_multipart _ | Mime_rejected _
  | Storage_io_error _ ->
      false

let error_to_code = function
  | Missing_or_invalid_content_type _ -> "invalid_content_type"
  | Malformed_multipart _ -> "malformed_multipart"
  | Too_many_files _ -> "too_many_files"
  | Too_many_fields _ -> "too_many_fields"
  | Field_too_large _ -> "field_too_large"
  | File_too_large _ -> "file_too_large"
  | Total_bytes_exceeded _ -> "total_bytes_exceeded"
  | Mime_rejected _ -> "mime_rejected"
  | Storage_io_error _ -> "storage_io_error"

let error_to_message = function
  | Missing_or_invalid_content_type msg -> msg
  | Malformed_multipart msg -> "Malformed multipart upload: " ^ msg
  | Too_many_files { max_files } ->
      Printf.sprintf "Too many uploaded files (maximum %d allowed)." max_files
  | Too_many_fields { max_fields } ->
      Printf.sprintf "Too many form fields (maximum %d allowed)." max_fields
  | Field_too_large { field_name; max_field_bytes } ->
      Printf.sprintf
        "Form field %S exceeds the maximum allowed size of %d bytes." field_name
        max_field_bytes
  | File_too_large { max_file_bytes; _ } ->
      Printf.sprintf
        "Uploaded file exceeds the maximum allowed size of %Ld bytes."
        max_file_bytes
  | Total_bytes_exceeded { max_total_bytes } ->
      Printf.sprintf "Upload body exceeds the maximum allowed size of %d bytes."
        max_total_bytes
  | Mime_rejected { rejection; _ } ->
      Mime_sniff.rejection_to_user_message rejection
  | Storage_io_error msg -> "Storage staging failed: " ^ msg

let pp_error fmt err =
  Format.fprintf fmt "%s: %s" (error_to_code err) (error_to_message err)

let ensure_rng = Rng_init.ensure

let generate_uuid_v4 () =
  ensure_rng ();
  let raw = Mirage_crypto_rng.generate 16 in
  let b = Bytes.of_string raw in
  let b6 = Char.code (Bytes.get b 6) in
  let b8 = Char.code (Bytes.get b 8) in
  Bytes.set b 6 (Char.chr (b6 land 0x0f lor 0x40));
  Bytes.set b 8 (Char.chr (b8 land 0x3f lor 0x80));
  let byte i = Char.code (Bytes.get b i) in
  Printf.sprintf
    "%02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x"
    (byte 0) (byte 1) (byte 2) (byte 3) (byte 4) (byte 5) (byte 6) (byte 7)
    (byte 8) (byte 9) (byte 10) (byte 11) (byte 12) (byte 13) (byte 14)
    (byte 15)

let subtype_string = function `Iana_token s | `Ietf_token s | `X_token s -> s

let parse_multipart_content_type req =
  match Request.header req "Content-Type" with
  | None ->
      Error
        (Missing_or_invalid_content_type
           "Missing Content-Type header; expected multipart/form-data.")
  | Some raw -> (
      let trimmed = String.trim raw in
      match Multipart_form.Content_type.of_string (trimmed ^ "\r\n") with
      | Error (`Msg msg) ->
          Error
            (Missing_or_invalid_content_type
               ("Invalid Content-Type header: " ^ msg))
      | Ok ct -> (
          match ct.ty with
          | `Multipart
            when String.equal
                   (String.lowercase_ascii (subtype_string ct.subty))
                   "form-data" -> (
              let boundary =
                List.find_map
                  (fun (k, v) ->
                    if String.equal (String.lowercase_ascii k) "boundary" then
                      match v with
                      | Multipart_form.Content_type.Parameters.String s
                      | Multipart_form.Content_type.Parameters.Token s
                        when String.length (String.trim s) > 0 ->
                          Some s
                      | _ -> None
                    else None)
                  ct.parameters
              in
              match boundary with
              | Some b -> Ok (ct, b)
              | None ->
                  Error
                    (Missing_or_invalid_content_type
                       "Missing boundary parameter in multipart/form-data \
                        Content-Type."))
          | _ ->
              Error
                (Missing_or_invalid_content_type
                   "Expected Content-Type multipart/form-data.")))

let cleanup_all parsed = List.iter (fun f -> f.cleanup ()) parsed.files

exception Abort_parse

let unlink_quietly path =
  try Eio.Path.unlink ~missing_ok:true path with _ -> ()

module Closing_boundary_source = struct
  type t = {
    inner : Eio.Flow.source_ty Eio.Resource.t;
    keep_len : int;
    tail_ref : string ref;
    total_read_ref : int ref;
  }

  let read_methods = []

  let single_read t dst =
    let n = Eio.Flow.single_read t.inner dst in
    if n > 0 then (
      t.total_read_ref := !(t.total_read_ref) + n;
      let chunk = Cstruct.to_string ~len:n dst in
      let combined = !(t.tail_ref) ^ chunk in
      let clen = String.length combined in
      t.tail_ref :=
        if clen <= t.keep_len then combined
        else String.sub combined (clen - t.keep_len) t.keep_len);
    n
end

let closing_boundary_ops = Eio.Flow.Pi.source (module Closing_boundary_source)

let trim_trailing_epilogue_ws s =
  let i = ref (String.length s - 1) in
  while
    !i >= 0 && match s.[!i] with ' ' | '\t' | '\r' | '\n' -> true | _ -> false
  do
    decr i
  done;
  if !i < 0 then "" else String.sub s 0 (!i + 1)

let has_closing_boundary_at_end ~boundary ~tail ~total_read =
  let marker = "--" ^ boundary ^ "--" in
  let trimmed = trim_trailing_epilogue_ws tail in
  String.ends_with ~suffix:("\r\n" ^ marker) trimmed
  || String.ends_with ~suffix:("\n" ^ marker) trimmed
  || (total_read <= String.length tail && String.equal trimmed marker)

let track_closing_boundary ~boundary src =
  let tail_ref = ref "" in
  let total_read_ref = ref 0 in
  let keep_len = String.length boundary + 128 in
  let wrapped : Eio.Flow.source_ty Eio.Resource.t =
    Eio.Resource.T
      ( {
          Closing_boundary_source.inner = src;
          keep_len;
          tail_ref;
          total_read_ref;
        },
        closing_boundary_ops )
  in
  let saw_closing () =
    has_closing_boundary_at_end ~boundary ~tail:!tail_ref
      ~total_read:!total_read_ref
  in
  (wrapped, saw_closing)

let parse_request ?(limits = default_limits) ~temp_dir req =
  match parse_multipart_content_type req with
  | Error _ as err -> err
  | Ok (ct, boundary) -> (
      match Request.body_stream ~max_bytes:limits.max_total_bytes req with
      | exception Request.Payload_too_large { max_bytes; _ } ->
          Error (Total_bytes_exceeded { max_total_bytes = max_bytes })
      | raw_src -> (
          let src, saw_closing = track_closing_boundary ~boundary raw_src in
          let fields = ref [] in
          let files = ref [] in
          let active_temp : Eio.Fs.dir_ty Eio.Path.t option ref = ref None in
          let file_count = ref 0 in
          let field_count = ref 0 in
          let result_err : error option ref = ref None in
          let transport_exn : exn option ref = ref None in
          let fail_with err =
            if Option.is_none !result_err then result_err := Some err;
            raise Abort_parse
          in
          let cleanup_staged () =
            Eio.Cancel.protect (fun () ->
                (match !active_temp with
                | Some p ->
                    active_temp := None;
                    unlink_quietly p
                | None -> ());
                List.iter (fun f -> f.cleanup ()) !files)
          in
          let ensure_temp_dir () =
            try Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 temp_dir with
            | Eio.Cancel.Cancelled _ as exn -> raise exn
            | exn ->
                fail_with
                  (Storage_io_error
                     ("Unable to create staging directory: "
                    ^ Printexc.to_string exn))
          in
          let consume_field ~field_name chunk_stream =
            incr field_count;
            if !field_count > limits.max_fields then
              fail_with (Too_many_fields { max_fields = limits.max_fields });
            let buf = Buffer.create 128 in
            let rec drain () =
              match Eio.Stream.take chunk_stream with
              | None -> fields := (field_name, Buffer.contents buf) :: !fields
              | Some chunk ->
                  let next_len = Buffer.length buf + String.length chunk in
                  if next_len > limits.max_field_bytes then
                    fail_with
                      (Field_too_large
                         {
                           field_name;
                           max_field_bytes = limits.max_field_bytes;
                         });
                  Buffer.add_string buf chunk;
                  drain ()
            in
            drain ()
          in
          let stage_file ~field_name ~raw_filename ~client_content_type
              chunk_stream first =
            incr file_count;
            if !file_count > limits.max_files then
              fail_with (Too_many_files { max_files = limits.max_files });
            let original_filename =
              Content_disposition.sanitize_filename raw_filename
            in
            let sniff_buf = Buffer.create Mime_sniff.max_sniff_bytes in
            let sha_ctx = ref (Digestif.SHA256.init ()) in
            let byte_size = ref 0L in
            let detected_mime_ref = ref None in
            let image_header_buf =
              Buffer.create Mime_sniff.max_image_header_bytes
            in
            let image_dimensions_verified = ref false in
            let temp_path_ref = ref None in
            let reject_image rejection =
              fail_with
                (Mime_rejected { field_name; original_filename; rejection })
            in
            let verify_image_dimensions ~is_complete =
              match (!detected_mime_ref, !image_dimensions_verified) with
              | Some (Mime_sniff.Png | Mime_sniff.Jpeg | Mime_sniff.Webp), false
                -> (
                  let header = Buffer.contents image_header_buf in
                  match
                    Mime_sniff.image_dimensions
                      ~max_width:limits.max_image_width
                      ~max_height:limits.max_image_height header
                  with
                  | Ok _ -> image_dimensions_verified := true
                  | Error (Mime_sniff.Image_dimensions_exceeded _ as rejection)
                    ->
                      reject_image rejection
                  | Error rejection
                    when is_complete
                         || Buffer.length image_header_buf
                            >= Mime_sniff.max_image_header_bytes ->
                      reject_image rejection
                  | Error _ -> ())
              | _ -> ()
            in
            let is_image = function
              | Mime_sniff.Png | Mime_sniff.Jpeg | Mime_sniff.Webp -> true
              | Mime_sniff.Pdf | Mime_sniff.Text_plain -> false
            in
            let append_image_header chunk =
              match !detected_mime_ref with
              | Some detected when is_image detected ->
                  let remaining =
                    Mime_sniff.max_image_header_bytes
                    - Buffer.length image_header_buf
                  in
                  if remaining > 0 then
                    Buffer.add_substring image_header_buf chunk 0
                      (min remaining (String.length chunk));
                  verify_image_dimensions ~is_complete:false
              | _ -> ()
            in
            let detect_mime detected prefix =
              detected_mime_ref := Some detected;
              if is_image detected then (
                Buffer.add_string image_header_buf prefix;
                verify_image_dimensions ~is_complete:false)
            in
            Eio.Switch.run (fun part_sw ->
                let sink_ref = ref None in
                let open_staging_file () =
                  ensure_temp_dir ();
                  let part_name = generate_uuid_v4 () ^ ".part" in
                  let path = Eio.Path.(temp_dir / part_name) in
                  try
                    let sink =
                      Eio.Path.open_out ~sw:part_sw ~create:(`Exclusive 0o600)
                        path
                    in
                    active_temp := Some path;
                    temp_path_ref := Some path;
                    sink_ref := Some sink;
                    sink
                  with
                  | Eio.Cancel.Cancelled _ as exn -> raise exn
                  | exn ->
                      fail_with
                        (Storage_io_error
                           ("Unable to open staging file: "
                          ^ Printexc.to_string exn))
                in
                let write_chunk sink s =
                  if String.length s > 0 then (
                    sha_ctx := Digestif.SHA256.feed_string !sha_ctx s;
                    try Eio.Flow.copy_string s sink with
                    | Eio.Cancel.Cancelled _ as exn -> raise exn
                    | exn ->
                        fail_with
                          (Storage_io_error
                             ("Unable to write staging file: "
                            ^ Printexc.to_string exn)))
                in
                let rec drain chunk =
                  match chunk with
                  | None -> (
                      match !sink_ref with
                      | Some _ -> ()
                      | None -> (
                          let prefix = Buffer.contents sniff_buf in
                          match
                            Mime_sniff.sniff ~allowlist:limits.allowed_mimes
                              ~is_complete:true prefix
                          with
                          | Error rejection ->
                              fail_with
                                (Mime_rejected
                                   { field_name; original_filename; rejection })
                          | Ok detected ->
                              detect_mime detected prefix;
                              let sink = open_staging_file () in
                              write_chunk sink prefix))
                  | Some chunk ->
                      let clen = String.length chunk in
                      let next_size =
                        Int64.add !byte_size (Int64.of_int clen)
                      in
                      if Int64.compare next_size limits.max_file_bytes > 0 then
                        fail_with
                          (File_too_large
                             {
                               field_name;
                               max_file_bytes = limits.max_file_bytes;
                             });
                      byte_size := next_size;
                      (match !sink_ref with
                      | Some sink ->
                          append_image_header chunk;
                          write_chunk sink chunk
                      | None ->
                          let needed =
                            Mime_sniff.max_sniff_bytes - Buffer.length sniff_buf
                          in
                          if clen < needed then
                            Buffer.add_string sniff_buf chunk
                          else (
                            Buffer.add_substring sniff_buf chunk 0 needed;
                            let prefix = Buffer.contents sniff_buf in
                            match
                              Mime_sniff.sniff ~allowlist:limits.allowed_mimes
                                ~is_complete:false prefix
                            with
                            | Error rejection ->
                                fail_with
                                  (Mime_rejected
                                     {
                                       field_name;
                                       original_filename;
                                       rejection;
                                     })
                            | Ok detected ->
                                detect_mime detected prefix;
                                let sink = open_staging_file () in
                                write_chunk sink prefix;
                                if clen > needed then (
                                  let remaining =
                                    String.sub chunk needed (clen - needed)
                                  in
                                  append_image_header remaining;
                                  write_chunk sink remaining)));
                      drain (Eio.Stream.take chunk_stream)
                in
                drain first);
            verify_image_dimensions ~is_complete:true;
            match (!detected_mime_ref, !temp_path_ref) with
            | Some detected_mime, Some temp_path ->
                active_temp := None;
                let promoted = Atomic.make false in
                let cleaned = Atomic.make false in
                let mark_promoted () = Atomic.set promoted true in
                let cleanup () =
                  if
                    Atomic.compare_and_set cleaned false true
                    && not (Atomic.get promoted)
                  then unlink_quietly temp_path
                in
                let staged =
                  {
                    field_name;
                    original_filename;
                    client_content_type;
                    detected_mime;
                    mime_type = Mime_sniff.to_mime_string detected_mime;
                    byte_size = !byte_size;
                    sha256_hex = Digestif.SHA256.(get !sha_ctx |> to_hex);
                    temp_path;
                    mark_promoted;
                    cleanup;
                  }
                in
                files := staged :: !files
            | _ -> fail_with (Malformed_multipart "Incomplete file part")
          in
          let consume_file ~field_name ~raw_filename ~client_content_type
              chunk_stream =
            let first =
              let rec read () =
                match Eio.Stream.take chunk_stream with
                | Some "" -> read ()
                | chunk -> chunk
              in
              read ()
            in
            if first = None && raw_filename = "" then ()
            else
              stage_file ~field_name ~raw_filename ~client_content_type
                chunk_stream first
          in
          let run_parse () =
            Eio.Switch.run (fun parse_sw ->
                let th, parts =
                  Multipart_form_eio.stream ~sw:parse_sw ~bounds:16
                    ~buffer_size:16_384
                    ~identify:(fun _ -> ())
                    src ct
                in
                let watcher () =
                  match Eio.Promise.await th with
                  | Ok (Ok _tree) -> ()
                  | Ok (Error (`Msg msg)) -> fail_with (Malformed_multipart msg)
                  | Error (Request.Payload_too_large { max_bytes; _ }) ->
                      fail_with
                        (Total_bytes_exceeded { max_total_bytes = max_bytes })
                  | Error (Eio.Cancel.Cancelled _ as exn) -> raise exn
                  | Error (Eio.Io (Eio.Net.E (Connection_reset _), _) as exn) ->
                      transport_exn := Some exn;
                      raise Abort_parse
                  | Error exn ->
                      fail_with (Malformed_multipart (Printexc.to_string exn))
                in
                let consumer () =
                  let rec loop () =
                    match Eio.Stream.take parts with
                    | None -> ()
                    | Some ((), hdr, chunk_stream) ->
                        let cd =
                          Multipart_form.Header.content_disposition hdr
                        in
                        let field_name =
                          match cd with
                          | Some d ->
                              Option.value ~default:""
                                (Multipart_form.Content_disposition.name d)
                          | None -> ""
                        in
                        let filename_opt =
                          match cd with
                          | Some d ->
                              Multipart_form.Content_disposition.filename d
                          | None -> None
                        in
                        (match filename_opt with
                        | Some raw_filename ->
                            let client_content_type =
                              if
                                Multipart_form.Header.exists
                                  Multipart_form.Field_name.content_type hdr
                              then
                                Some
                                  (String.trim
                                     (Multipart_form.Content_type.to_string
                                        (Multipart_form.Header.content_type hdr)))
                              else None
                            in
                            consume_file ~field_name ~raw_filename
                              ~client_content_type chunk_stream
                        | None -> consume_field ~field_name chunk_stream);
                        loop ()
                  in
                  loop ()
                in
                Eio.Fiber.both watcher consumer)
          in
          match run_parse () with
          | () ->
              if not (saw_closing ()) then (
                cleanup_staged ();
                Error
                  (Malformed_multipart
                     "Truncated multipart stream: missing closing boundary."))
              else
                let parsed =
                  { fields = List.rev !fields; files = List.rev !files }
                in
                (try
                   let req_sw = Request.sw req in
                   Eio.Switch.on_release req_sw (fun () -> cleanup_all parsed)
                 with Invalid_argument _ -> ());
                Ok parsed
          | exception Abort_parse -> (
              cleanup_staged ();
              match (!transport_exn, !result_err) with
              | Some exn, _ -> raise exn
              | None, Some err -> Error err
              | None, None ->
                  Error (Malformed_multipart "Multipart parsing aborted"))
          | exception Eio.Exn.Multiple exns
            when List.for_all (fun (e, _) -> e = Abort_parse) exns -> (
              cleanup_staged ();
              match (!transport_exn, !result_err) with
              | Some exn, _ -> raise exn
              | None, Some err -> Error err
              | None, None ->
                  Error (Malformed_multipart "Multipart parsing aborted"))
          | exception exn ->
              cleanup_staged ();
              raise exn))
