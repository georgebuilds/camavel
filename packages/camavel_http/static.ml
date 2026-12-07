(* MIT License. Confined streaming static file server with ETag, 304,
   configurable Cache-Control rules, and RFC 9110 single byte ranges. *)

let default_chunk_size = 65_536
let default_cache_control = "public, max-age=0, must-revalidate"

let has_unsafe_header_chars s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c = 0x00 || c = 0x0d || c = 0x0a || c = 0x7f || (c < 0x20 && c <> 0x09)
      then true
      else loop (i + 1)
  in
  loop 0

let validate_header_value ~label value =
  if has_unsafe_header_chars value then
    invalid_arg
      (Printf.sprintf "Camavel_http.Static: unsafe control characters in %s"
         label)

let normalize_ext raw =
  let trimmed = String.lowercase_ascii (String.trim raw) in
  if String.length trimmed = 0 then ""
  else if trimmed.[0] = '.' then trimmed
  else "." ^ trimmed

let builtin_mime_types : (string, string) Hashtbl.t =
  let tbl = Hashtbl.create 64 in
  List.iter
    (fun (ext, ct) -> Hashtbl.replace tbl ext ct)
    [
      (* Web documents, scripts, styles, and data *)
      (".html", "text/html; charset=utf-8");
      (".htm", "text/html; charset=utf-8");
      (".css", "text/css; charset=utf-8");
      (".js", "text/javascript; charset=utf-8");
      (".mjs", "text/javascript; charset=utf-8");
      (".cjs", "text/javascript; charset=utf-8");
      (".json", "application/json; charset=utf-8");
      (".map", "application/json; charset=utf-8");
      (".webmanifest", "application/manifest+json; charset=utf-8");
      (".wasm", "application/wasm");
      (".xml", "application/xml; charset=utf-8");
      (".txt", "text/plain; charset=utf-8");
      (".md", "text/markdown; charset=utf-8");
      (".csv", "text/csv; charset=utf-8");
      (".vtt", "text/vtt; charset=utf-8");
      (".ics", "text/calendar; charset=utf-8");
      (".pdf", "application/pdf");
      (* Images *)
      (".png", "image/png");
      (".jpg", "image/jpeg");
      (".jpeg", "image/jpeg");
      (".gif", "image/gif");
      (".webp", "image/webp");
      (".avif", "image/avif");
      (".svg", "image/svg+xml");
      (".ico", "image/x-icon");
      (".bmp", "image/bmp");
      (* Fonts *)
      (".woff2", "font/woff2");
      (".woff", "font/woff");
      (".ttf", "font/ttf");
      (".otf", "font/otf");
      (".eot", "application/vnd.ms-fontobject");
      (* Audio *)
      (".ogg", "audio/ogg");
      (".oga", "audio/ogg");
      (".opus", "audio/ogg");
      (".mp3", "audio/mpeg");
      (".wav", "audio/wav");
      (".flac", "audio/flac");
      (".m4a", "audio/mp4");
      (".aac", "audio/aac");
      (".weba", "audio/webm");
      (".mid", "audio/midi");
      (".midi", "audio/midi");
      (* Video *)
      (".mp4", "video/mp4");
      (".m4v", "video/mp4");
      (".webm", "video/webm");
      (".ogv", "video/ogg");
      (".mov", "video/quicktime");
    ];
  tbl

let extension_of_path path =
  let base =
    match String.rindex_opt path '/' with
    | Some idx -> String.sub path (idx + 1) (String.length path - idx - 1)
    | None -> path
  in
  match String.rindex_opt base '.' with
  | Some idx when idx > 0 ->
      Some
        (String.lowercase_ascii
           (String.sub base idx (String.length base - idx)))
  | _ -> None

let mime_type_of_path ?(extra = []) path =
  match extension_of_path path with
  | None -> "application/octet-stream"
  | Some ext -> (
      let override =
        List.find_map
          (fun (k, v) ->
            if String.equal (normalize_ext k) ext then Some v else None)
          extra
      in
      match override with
      | Some ct -> ct
      | None -> (
          match Hashtbl.find_opt builtin_mime_types ext with
          | Some ct -> ct
          | None -> "application/octet-stream"))

module Etag = struct
  type mode = Weak | Strong | Disabled

  let make_weak ~size ~mtime ?ino () =
    let mtime_us = Int64.of_float (mtime *. 1_000_000.0) in
    match ino with
    | Some inode -> Printf.sprintf "W/\"%Lx-%Lx-%Lx\"" size mtime_us inode
    | None -> Printf.sprintf "W/\"%Lx-%Lx\"" size mtime_us

  let make_strong_sha256 hex =
    let trimmed = String.trim hex in
    validate_header_value ~label:"ETag" trimmed;
    Printf.sprintf "\"%s\"" trimmed

  let opaque_tag_of_raw raw =
    let s = String.trim raw in
    let len = String.length s in
    if
      len >= 4 && s.[0] = 'W' && s.[1] = '/' && s.[2] = '"' && s.[len - 1] = '"'
    then Some (String.sub s 2 (len - 2))
    else if len >= 2 && s.[0] = '"' && s.[len - 1] = '"' then Some s
    else None

  let split_etag_list s =
    let len = String.length s in
    let buf = Buffer.create 32 in
    let acc = ref [] in
    let flush () =
      let tok = String.trim (Buffer.contents buf) in
      Buffer.clear buf;
      if String.length tok > 0 then acc := tok :: !acc
    in
    let rec loop i in_quotes escaped =
      if i >= len then flush ()
      else
        let c = s.[i] in
        if in_quotes then (
          Buffer.add_char buf c;
          if escaped then loop (i + 1) true false
          else if c = '\\' then loop (i + 1) true true
          else if c = '"' then loop (i + 1) false false
          else loop (i + 1) true false)
        else if c = ',' then (
          flush ();
          loop (i + 1) false false)
        else if c = '"' then (
          Buffer.add_char buf c;
          loop (i + 1) true false)
        else (
          Buffer.add_char buf c;
          loop (i + 1) false false)
    in
    loop 0 false false;
    List.rev !acc

  let matches_if_none_match ~header_value ~etag =
    match opaque_tag_of_raw etag with
    | None -> false
    | Some target_opaque ->
        let tokens = split_etag_list header_value in
        List.exists
          (fun tok ->
            if String.equal tok "*" then true
            else
              match opaque_tag_of_raw tok with
              | Some cand -> String.equal cand target_opaque
              | None -> false)
          tokens

  let is_strong_etag raw =
    let s = String.trim raw in
    let len = String.length s in
    len >= 2 && s.[0] = '"' && s.[len - 1] = '"'

  let matches_if_range ~header_value ~etag =
    let trimmed_hdr = String.trim header_value in
    let trimmed_etag = String.trim etag in
    is_strong_etag trimmed_hdr
    && is_strong_etag trimmed_etag
    && String.equal trimmed_hdr trimmed_etag
end

module Byte_range = struct
  type spec =
    | Bounded of { start : int64; end_ : int64 }
    | From of int64
    | Suffix of int64

  type resolved = { start : int64; end_ : int64; total : int64 }

  let is_all_ascii_digits s =
    let len = String.length s in
    if len = 0 then false
    else
      let rec loop i =
        if i >= len then true
        else
          let c = s.[i] in
          if c >= '0' && c <= '9' then loop (i + 1) else false
      in
      loop 0

  let parse_uint64_digits s =
    if not (is_all_ascii_digits s) then None
    else
      match Int64.of_string_opt s with
      | Some n when Int64.compare n 0L >= 0 -> Some n
      | _ -> None

  let parse_single raw =
    let trimmed = String.trim raw in
    match String.index_opt trimmed '=' with
    | None -> `Unsatisfiable
    | Some eq_idx -> (
        let unit_str =
          String.lowercase_ascii (String.trim (String.sub trimmed 0 eq_idx))
        in
        if not (String.equal unit_str "bytes") then `Ignore
        else
          let rest =
            String.trim
              (String.sub trimmed (eq_idx + 1)
                 (String.length trimmed - eq_idx - 1))
          in
          if String.contains rest ',' then `Ignore
          else
            match String.index_opt rest '-' with
            | None -> `Unsatisfiable
            | Some dash_idx -> (
                let left = String.sub rest 0 dash_idx in
                let right =
                  String.sub rest (dash_idx + 1)
                    (String.length rest - dash_idx - 1)
                in
                match (left, right) with
                | "", "" -> `Unsatisfiable
                | "", suf_str -> (
                    match parse_uint64_digits suf_str with
                    | Some suf when Int64.compare suf 0L > 0 ->
                        `Range (Suffix suf)
                    | _ -> `Unsatisfiable)
                | start_str, "" -> (
                    match parse_uint64_digits start_str with
                    | Some start -> `Range (From start)
                    | None -> `Unsatisfiable)
                | start_str, end_str -> (
                    match
                      ( parse_uint64_digits start_str,
                        parse_uint64_digits end_str )
                    with
                    | Some start, Some end_ when Int64.compare start end_ <= 0
                      ->
                        `Range (Bounded { start; end_ })
                    | _ -> `Unsatisfiable)))

  let resolve ~total spec =
    if Int64.compare total 0L <= 0 then Error `Unsatisfiable
    else
      let last = Int64.sub total 1L in
      match spec with
      | Bounded { start; end_ } ->
          if
            Int64.compare start 0L < 0
            || Int64.compare end_ start < 0
            || Int64.compare start total >= 0
          then Error `Unsatisfiable
          else Ok { start; end_ = min end_ last; total }
      | From start ->
          if Int64.compare start 0L < 0 || Int64.compare start total >= 0 then
            Error `Unsatisfiable
          else Ok { start; end_ = last; total }
      | Suffix suf ->
          if Int64.compare suf 0L <= 0 then Error `Unsatisfiable
          else if Int64.compare suf total >= 0 then
            Ok { start = 0L; end_ = last; total }
          else Ok { start = Int64.sub total suf; end_ = last; total }

  let content_range_header r =
    Printf.sprintf "bytes %Ld-%Ld/%Ld" r.start r.end_ r.total

  let unsatisfiable_content_range ~total = Printf.sprintf "bytes */%Ld" total
end

module Cache_rule = struct
  type t = {
    matches : rel_path:string -> content_type:string -> bool;
    value : string;
  }

  let strip_leading_slash s =
    let len = String.length s in
    let rec loop i =
      if i < len && s.[i] = '/' then loop (i + 1) else String.sub s i (len - i)
    in
    loop 0

  let prefix raw_prefix value =
    validate_header_value ~label:"Cache-Control" value;
    let p = strip_leading_slash (String.trim raw_prefix) in
    {
      matches =
        (fun ~rel_path ~content_type:_ ->
          if String.length p = 0 then true
          else String.starts_with ~prefix:p rel_path);
      value;
    }

  let extension raw_ext value =
    validate_header_value ~label:"Cache-Control" value;
    let norm = normalize_ext raw_ext in
    {
      matches =
        (fun ~rel_path ~content_type:_ ->
          match extension_of_path rel_path with
          | Some ext -> String.equal ext norm
          | None -> false);
      value;
    }

  let content_type_prefix raw_prefix value =
    validate_header_value ~label:"Cache-Control" value;
    let p = String.lowercase_ascii (String.trim raw_prefix) in
    {
      matches =
        (fun ~rel_path:_ ~content_type ->
          String.starts_with ~prefix:p (String.lowercase_ascii content_type));
      value;
    }

  let custom matches value =
    validate_header_value ~label:"Cache-Control" value;
    { matches; value }
end

module Config = struct
  type t = {
    fs : Eio.Fs.dir_ty Eio.Path.t;
    root : string;
    url_prefix : string;
    etag : Etag.mode;
    cache_rules : Cache_rule.t list;
    default_cache_control : string option;
    mime_types : (string * string) list;
    deny_dotfiles : bool;
    deny_path : string -> bool;
    chunk_size : int;
  }

  let normalize_url_prefix raw =
    let trimmed = String.trim raw in
    if String.length trimmed = 0 || String.equal trimmed "/" then "/"
    else
      let with_leading = if trimmed.[0] = '/' then trimmed else "/" ^ trimmed in
      let rec strip_trailing s =
        let len = String.length s in
        if len > 1 && s.[len - 1] = '/' then
          strip_trailing (String.sub s 0 (len - 1))
        else s
      in
      strip_trailing with_leading

  let make ~fs ~root ?(url_prefix = "/") ?(etag = Etag.Weak) ?(cache_rules = [])
      ?(default_cache_control = Some default_cache_control) ?(mime_types = [])
      ?(deny_dotfiles = true) ?(deny_path = fun _ -> false)
      ?(chunk_size = default_chunk_size) () =
    let trimmed_root = String.trim root in
    if String.length trimmed_root = 0 || String.contains trimmed_root '\x00'
    then
      invalid_arg
        "Camavel_http.Static.Config.make: root must be a non-empty path \
         without NUL bytes";
    if chunk_size <= 0 then
      invalid_arg "Camavel_http.Static.Config.make: chunk_size must be positive";
    Option.iter
      (validate_header_value ~label:"default_cache_control")
      default_cache_control;
    List.iter
      (fun (r : Cache_rule.t) ->
        validate_header_value ~label:"cache_rules" r.value)
      cache_rules;
    let normalized_mimes =
      List.map
        (fun (ext, ct) ->
          validate_header_value ~label:"mime_types" ct;
          (normalize_ext ext, ct))
        mime_types
    in
    {
      fs :> Eio.Fs.dir_ty Eio.Path.t;
      root = trimmed_root;
      url_prefix = normalize_url_prefix url_prefix;
      etag;
      cache_rules;
      default_cache_control;
      mime_types = normalized_mimes;
      deny_dotfiles;
      deny_path;
      chunk_size;
    }
end

type t = Config.t

let create cfg = cfg

let make ~fs ~root ?url_prefix ?etag ?cache_rules ?default_cache_control
    ?mime_types ?deny_dotfiles ?deny_path ?chunk_size () =
  create
    (Config.make ~fs ~root ?url_prefix ?etag ?cache_rules ?default_cache_control
       ?mime_types ?deny_dotfiles ?deny_path ?chunk_size ())

let hex_digit_val = function
  | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
  | 'a' .. 'f' as c -> Some (10 + Char.code c - Char.code 'a')
  | 'A' .. 'F' as c -> Some (10 + Char.code c - Char.code 'A')
  | _ -> None

let pct_decode_segment s =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len then Some (Buffer.contents buf)
    else
      match s.[i] with
      | '%' -> (
          if i + 2 >= len then None
          else
            match (hex_digit_val s.[i + 1], hex_digit_val s.[i + 2]) with
            | Some hi, Some lo ->
                let byte = (hi lsl 4) lor lo in
                Buffer.add_char buf (Char.chr byte);
                loop (i + 3)
            | _ -> None)
      | c ->
          Buffer.add_char buf c;
          loop (i + 1)
  in
  loop 0

let has_forbidden_segment_chars s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = s.[i] in
      let code = Char.code c in
      if c = '/' || c = '\\' || code < 0x20 || code = 0x7f then true
      else loop (i + 1)
  in
  loop 0

let raw_path_of_request req =
  if String.length (Request.mount_prefix req) > 0 then Request.path req
  else
    let raw = Request.raw_target req in
    let len = String.length raw in
    let cutoff =
      let rec find i =
        if i >= len then len
        else if raw.[i] = '?' || raw.[i] = '#' then i
        else find (i + 1)
      in
      find 0
    in
    if cutoff = 0 then "/" else String.sub raw 0 cutoff

type path_resolution =
  | Outside_prefix
  | Directory_miss
  | Rejected_404
  | Safe_segments of { segments : string list; rel_path : string }

let strip_prefix_from_path ~url_prefix raw_path =
  if String.equal url_prefix "/" then
    if String.length raw_path > 0 && raw_path.[0] = '/' then
      Some (String.sub raw_path 1 (String.length raw_path - 1))
    else None
  else if String.equal raw_path url_prefix then Some ""
  else
    let with_slash = url_prefix ^ "/" in
    if String.starts_with ~prefix:with_slash raw_path then
      let plen = String.length with_slash in
      Some (String.sub raw_path plen (String.length raw_path - plen))
    else None

let resolve_request_path (cfg : Config.t) req =
  let raw_path = raw_path_of_request req in
  match strip_prefix_from_path ~url_prefix:cfg.url_prefix raw_path with
  | None -> Outside_prefix
  | Some "" -> Directory_miss
  | Some remainder ->
      let has_raw_ctl_or_bs =
        let len = String.length remainder in
        let rec loop i =
          if i >= len then false
          else
            let c = remainder.[i] in
            let code = Char.code c in
            if c = '\\' || code < 0x20 || code = 0x7f then true else loop (i + 1)
        in
        loop 0
      in
      if has_raw_ctl_or_bs then Rejected_404
      else
        let raw_segs = String.split_on_char '/' remainder in
        let rec decode_all acc = function
          | [] ->
              let segments = List.rev acc in
              let rel_path = String.concat "/" segments in
              if cfg.deny_path rel_path then Rejected_404
              else Safe_segments { segments; rel_path }
          | [ "" ] when acc <> [] ->
              (* Trailing slash on an otherwise safe path denotes a directory. *)
              Directory_miss
          | "" :: _ -> Rejected_404
          | raw_seg :: rest -> (
              match pct_decode_segment raw_seg with
              | None -> Rejected_404
              | Some seg ->
                  if
                    String.length seg = 0
                    || String.equal seg "." || String.equal seg ".."
                    || has_forbidden_segment_chars seg
                  then Rejected_404
                  else if cfg.deny_dotfiles && seg.[0] = '.' then Rejected_404
                  else decode_all (seg :: acc) rest)
        in
        decode_all [] raw_segs

type file_info = { size : int64; etag : string option }
type inspect_result = Found of file_info | Missing | Rejected

let sha256_of_file ~chunk_size (file : Eio.File.ro_ty Eio.Resource.t) =
  let ctx = ref (Digestif.SHA256.init ()) in
  let buf = Cstruct.create chunk_size in
  let rec loop () =
    match Eio.Flow.single_read file buf with
    | n ->
        if n > 0 then (
          let sub = Cstruct.sub buf 0 n in
          ctx := Digestif.SHA256.feed_bigstring !ctx (Cstruct.to_bigarray sub);
          loop ())
        else ()
    | exception End_of_file -> ()
  in
  loop ();
  Digestif.SHA256.(get !ctx |> to_hex)

let stat_open_regular_file (file : Eio.File.ro_ty Eio.Resource.t) =
  let eio_st = Eio.File.stat file in
  if eio_st.kind <> `Regular_file then None
  else
    match Eio_unix.Resource.fd_opt file with
    | Some fd ->
        let ust =
          Eio_unix.Fd.use_exn "camavel.static.fstat" fd Unix.LargeFile.fstat
        in
        if ust.Unix.LargeFile.st_kind <> Unix.S_REG then None
        else Some (ust.Unix.LargeFile.st_size, eio_st.mtime, eio_st.ino)
    | None -> None

let walk_confined_nofollow confined_root segments =
  let rec loop dir = function
    | [] -> `Missing
    | [ leaf ] -> (
        let target = Eio.Path.(dir / leaf) in
        match Eio.Path.kind ~follow:false target with
        | `Regular_file -> `Regular target
        | `Symbolic_link -> `Rejected
        | `Directory | `Not_found -> `Missing
        | _ -> `Rejected)
    | seg :: rest -> (
        let next = Eio.Path.(dir / seg) in
        match Eio.Path.kind ~follow:false next with
        | `Directory -> loop next rest
        | `Symbolic_link -> `Rejected
        | `Not_found -> `Missing
        | _ -> `Missing)
  in
  loop confined_root segments

let inspect_confined_file (cfg : Config.t) segments =
  let root_path = Eio.Path.(cfg.fs / cfg.root) in
  try
    match Eio.Path.kind ~follow:true root_path with
    | `Directory ->
        Eio.Path.with_subtree root_path (fun confined_root ->
            match walk_confined_nofollow confined_root segments with
            | `Missing -> Missing
            | `Rejected -> Rejected
            | `Regular target ->
                Eio.Path.with_open_in ~follow:false target (fun file ->
                    match stat_open_regular_file file with
                    | None -> Rejected
                    | Some (size, mtime, ino) ->
                        let etag =
                          match cfg.etag with
                          | Etag.Disabled -> None
                          | Etag.Weak ->
                              Some (Etag.make_weak ~size ~mtime ~ino ())
                          | Etag.Strong ->
                              let hex =
                                sha256_of_file ~chunk_size:cfg.chunk_size file
                              in
                              Some (Etag.make_strong_sha256 hex)
                        in
                        Found { size; etag }))
    | _ -> Missing
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | Eio.Io (Eio.Fs.E (Not_found _), _) -> Missing
  | Eio.Io (Eio.Fs.E (Permission_denied _), _) -> Rejected
  | Eio.Io (Eio.Fs.E _, _) -> Rejected

let seek_file (file : Eio.File.ro_ty Eio.Resource.t) offset =
  if Int64.compare offset 0L <= 0 then ()
  else
    match Eio_unix.Resource.fd_opt file with
    | Some fd ->
        Eio_unix.Fd.use_exn "camavel.static.lseek" fd (fun ufd ->
            let landed = Unix.LargeFile.lseek ufd offset Unix.SEEK_SET in
            if Int64.compare landed offset <> 0 then
              failwith "Camavel_http.Static: short lseek while streaming range")
    | None ->
        let skip_buf = Cstruct.create 16384 in
        let rec skip rem =
          if Int64.compare rem 0L <= 0 then ()
          else
            let want = Int64.to_int (min rem 16384L) in
            let n = Eio.Flow.single_read file (Cstruct.sub skip_buf 0 want) in
            if n <= 0 then raise End_of_file
            else skip (Int64.sub rem (Int64.of_int n))
        in
        skip offset

let stream_confined_range ~(cfg : Config.t) ~segments ~start ~length
    (sink : Eio.Flow.sink_ty Eio.Resource.t) =
  let root_path = Eio.Path.(cfg.fs / cfg.root) in
  Eio.Path.with_subtree root_path (fun confined_root ->
      match walk_confined_nofollow confined_root segments with
      | `Regular target ->
          Eio.Path.with_open_in ~follow:false target (fun file ->
              let st = Eio.File.stat file in
              if st.kind <> `Regular_file then
                failwith
                  "Camavel_http.Static: target is no longer a regular file";
              seek_file file start;
              let buf = Cstruct.create cfg.chunk_size in
              let rec copy_loop rem =
                if Int64.compare rem 0L <= 0 then ()
                else
                  let want =
                    Int64.to_int (min rem (Int64.of_int cfg.chunk_size))
                  in
                  let slice = Cstruct.sub buf 0 want in
                  match Eio.Flow.single_read file slice with
                  | n ->
                      if n <= 0 then
                        failwith
                          "Camavel_http.Static: unexpected EOF while streaming"
                      else (
                        Eio.Flow.write sink [ Cstruct.sub slice 0 n ];
                        copy_loop (Int64.sub rem (Int64.of_int n)))
                  | exception End_of_file ->
                      failwith
                        "Camavel_http.Static: file truncated while streaming"
              in
              copy_loop length)
      | `Missing | `Rejected ->
          failwith
            "Camavel_http.Static: file became unavailable while streaming")

let resolve_cache_control (cfg : Config.t) ~rel_path ~content_type =
  match
    List.find_opt
      (fun (r : Cache_rule.t) -> r.matches ~rel_path ~content_type)
      cfg.cache_rules
  with
  | Some r -> Some r.value
  | None -> cfg.default_cache_control

let set_header name value headers = Headers.set headers name value

let add_optional_header name value_opt headers =
  match value_opt with Some v -> Headers.set headers name v | None -> headers

let base_headers ~etag ~cache_control =
  Headers.empty
  |> set_header "Accept-Ranges" "bytes"
  |> set_header "X-Content-Type-Options" "nosniff"
  |> add_optional_header "ETag" etag
  |> add_optional_header "Cache-Control" cache_control

let is_not_modified req etag_opt =
  match etag_opt with
  | None -> false
  | Some etag ->
      let inm_values = Headers.get_all (Request.headers req) "If-None-Match" in
      List.exists
        (fun header_value -> Etag.matches_if_none_match ~header_value ~etag)
        inm_values

let should_honor_range req etag_opt =
  match Request.header req "If-Range" with
  | None -> true
  | Some header_value -> (
      match etag_opt with
      | None -> false
      | Some etag -> Etag.matches_if_range ~header_value ~etag)

let full_ok_response ~cfg ~segments ~size ~content_type ~headers ~is_head =
  let hdrs =
    headers
    |> set_header "Content-Type" content_type
    |> set_header "Content-Length" (Int64.to_string size)
  in
  if is_head || Int64.compare size 0L = 0 then
    Response.empty ~headers:hdrs Status.ok
  else
    Response.stream ~headers:hdrs ~length:size Status.ok
      (stream_confined_range ~cfg ~segments ~start:0L ~length:size)

let unsatisfiable_response ~size =
  let headers =
    Headers.empty
    |> set_header "Accept-Ranges" "bytes"
    |> set_header "Content-Range"
         (Byte_range.unsatisfiable_content_range ~total:size)
    |> set_header "X-Content-Type-Options" "nosniff"
  in
  Response.empty ~headers Status.range_not_satisfiable

let try_serve_inner (cfg : Config.t) req =
  let meth = Request.meth req in
  if meth <> Method.GET && meth <> Method.HEAD then None
  else
    match resolve_request_path cfg req with
    | Outside_prefix | Directory_miss -> None
    | Rejected_404 -> Some (Response.empty Status.not_found)
    | Safe_segments { segments; rel_path } -> (
        match inspect_confined_file cfg segments with
        | Missing -> None
        | Rejected -> Some (Response.empty Status.not_found)
        | Found { size; etag } -> (
            let content_type =
              mime_type_of_path ~extra:cfg.mime_types rel_path
            in
            let cache_control =
              resolve_cache_control cfg ~rel_path ~content_type
            in
            let headers = base_headers ~etag ~cache_control in
            if is_not_modified req etag then
              Some (Response.empty ~headers Status.not_modified)
            else
              let is_head = meth = Method.HEAD in
              if is_head then
                Some
                  (full_ok_response ~cfg ~segments ~size ~content_type ~headers
                     ~is_head:true)
              else
                match Request.header req "Range" with
                | Some raw_range when should_honor_range req etag -> (
                    match Byte_range.parse_single raw_range with
                    | `Ignore ->
                        Some
                          (full_ok_response ~cfg ~segments ~size ~content_type
                             ~headers ~is_head:false)
                    | `Unsatisfiable -> Some (unsatisfiable_response ~size)
                    | `Range spec -> (
                        match Byte_range.resolve ~total:size spec with
                        | Error `Unsatisfiable ->
                            Some (unsatisfiable_response ~size)
                        | Ok ({ start; end_; _ } as resolved) ->
                            let length = Int64.add (Int64.sub end_ start) 1L in
                            let range_headers =
                              headers
                              |> set_header "Content-Type" content_type
                              |> set_header "Content-Length"
                                   (Int64.to_string length)
                              |> set_header "Content-Range"
                                   (Byte_range.content_range_header resolved)
                            in
                            Some
                              (Response.stream ~headers:range_headers ~length
                                 Status.partial_content
                                 (stream_confined_range ~cfg ~segments ~start
                                    ~length))))
                | _ ->
                    Some
                      (full_ok_response ~cfg ~segments ~size ~content_type
                         ~headers ~is_head:false)))

let try_serve t req = try_serve_inner t req

let method_not_allowed_response () =
  let headers =
    Headers.of_list
      [ ("Allow", "GET, HEAD"); ("X-Content-Type-Options", "nosniff") ]
  in
  Response.empty ~headers Status.method_not_allowed

let handler t req =
  let meth = Request.meth req in
  if meth <> Method.GET && meth <> Method.HEAD then
    method_not_allowed_response ()
  else
    match try_serve_inner t req with
    | Some resp -> resp
    | None -> Response.empty Status.not_found

let matches_prefix (cfg : Config.t) req =
  let raw_path = raw_path_of_request req in
  Option.is_some (strip_prefix_from_path ~url_prefix:cfg.url_prefix raw_path)

let middleware ?(fallthrough = true) t next req =
  if not (matches_prefix t req) then next req
  else
    let meth = Request.meth req in
    if meth <> Method.GET && meth <> Method.HEAD then
      if fallthrough then next req else method_not_allowed_response ()
    else
      match try_serve_inner t req with
      | Some resp -> resp
      | None ->
          if fallthrough then next req else Response.empty Status.not_found
