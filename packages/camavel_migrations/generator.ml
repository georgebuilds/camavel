type numbering = Utc_timestamp | Sequential

type options = {
  migrations_dir : string;
  name : string;
  tx_mode : Splitter.tx_mode;
  numbering : numbering;
  sqlite_override : bool;
  postgres_override : bool;
  now : Ptime.t option;
}

type generated = {
  version : string;
  slug : string;
  tx_mode : Splitter.tx_mode;
  created_files : string list;
}

let is_upper c = c >= 'A' && c <= 'Z'
let is_lower c = c >= 'a' && c <= 'z'
let is_digit c = c >= '0' && c <= '9'

let normalize_slug raw =
  let s = String.trim raw in
  let len = String.length s in
  if len = 0 then Error "Migration name cannot be empty."
  else
    let bad_char = ref None in
    for i = 0 to len - 1 do
      let c = s.[i] in
      if not (is_upper c || is_lower c || is_digit c || c = '_' || c = '-') then
        if Option.is_none !bad_char then bad_char := Some c
    done;
    match !bad_char with
    | Some c ->
        Error
          (Printf.sprintf
             "Invalid character %C in migration name %S; use ASCII letters, \
              digits, underscores, or hyphens."
             c raw)
    | None ->
        let buf = Buffer.create (len + 8) in
        let prev_sep = ref true in
        for i = 0 to len - 1 do
          let c = s.[i] in
          if c = '_' || c = '-' then (
            if not !prev_sep then (
              Buffer.add_char buf '_';
              prev_sep := true))
          else if is_upper c then (
            let prev_is_lower_or_digit =
              i > 0 && (is_lower s.[i - 1] || is_digit s.[i - 1])
            in
            let prev_is_upper_and_next_is_lower =
              i > 0 && is_upper s.[i - 1] && i + 1 < len && is_lower s.[i + 1]
            in
            if
              (not !prev_sep)
              && (prev_is_lower_or_digit || prev_is_upper_and_next_is_lower)
            then Buffer.add_char buf '_';
            Buffer.add_char buf (Char.lowercase_ascii c);
            prev_sep := false)
          else (
            Buffer.add_char buf c;
            prev_sep := false)
        done;
        let out = Buffer.contents buf in
        let out =
          let l = ref (String.length out) in
          while !l > 0 && out.[!l - 1] = '_' do
            decr l
          done;
          String.sub out 0 !l
        in
        if String.length out = 0 then
          Error (Printf.sprintf "Migration name %S produced an empty slug." raw)
        else if not (is_lower out.[0]) then
          Error
            (Printf.sprintf
               "Normalized migration slug %S must begin with a lowercase ASCII \
                letter [a-z]."
               out)
        else Ok out

let rec ensure_dir_recursive dir =
  if dir = "" || dir = "." || dir = "/" then Ok ()
  else if Sys.file_exists dir then
    if Sys.is_directory dir then Ok ()
    else Error (Printf.sprintf "Path %S exists and is not a directory." dir)
  else
    match ensure_dir_recursive (Filename.dirname dir) with
    | Error _ as e -> e
    | Ok () -> (
        try
          Unix.mkdir dir 0o755;
          Ok ()
        with
        | Unix.Unix_error (Unix.EEXIST, _, _) -> Ok ()
        | Unix.Unix_error (e, _, _) ->
            Error
              (Printf.sprintf "Failed to create directory %S: %s" dir
                 (Unix.error_message e)))

let all_digits s =
  let len = String.length s in
  let ok = ref (len > 0) in
  for i = 0 to len - 1 do
    if not (is_digit s.[i]) then ok := false
  done;
  !ok

let extract_version_prefix filename =
  match String.index_opt filename '_' with
  | None -> None
  | Some idx ->
      if idx = 4 || idx = 14 then
        let prefix = String.sub filename 0 idx in
        if all_digits prefix then Some prefix else None
      else None

let scan_existing_versions dir =
  if not (Sys.file_exists dir && Sys.is_directory dir) then (Hashtbl.create 8, 0)
  else
    let entries = Sys.readdir dir in
    let existing = Hashtbl.create (Array.length entries + 8) in
    let max_seq = ref 0 in
    Array.iter
      (fun fname ->
        match extract_version_prefix fname with
        | None -> ()
        | Some v -> (
            Hashtbl.replace existing v ();
            if String.length v = 4 then
              match int_of_string_opt v with
              | Some n when n > !max_seq -> max_seq := n
              | _ -> ()))
      entries;
    (existing, !max_seq)

let format_utc_timestamp (t : Ptime.t) =
  let (y, m, d), ((hh, mm, ss), _tz) = Ptime.to_date_time ~tz_offset_s:0 t in
  Printf.sprintf "%04d%02d%02d%02d%02d%02d" y m d hh mm ss

let next_utc_version ~existing base_time =
  let one_sec = Ptime.Span.of_int_s 1 in
  let rec loop t =
    let candidate = format_utc_timestamp t in
    if Hashtbl.mem existing candidate then
      match Ptime.add_span t one_sec with
      | Some next_t -> loop next_t
      | None ->
          Error "UTC timestamp overflow while resolving version collision."
    else Ok candidate
  in
  loop base_time

let render_template ~version ~slug ~tx_mode ~label =
  let header =
    match tx_mode with
    | Splitter.Non_transactional -> "-- camavel: transaction=false\n"
    | Splitter.Transactional -> ""
  in
  Printf.sprintf
    "%s-- Migration: %s_%s (%s)\n-- Write forward-only SQL statements below.\n"
    header version slug label

let write_new_file ~path ~content =
  try
    let fd =
      Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o644
    in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with _ -> ())
      (fun () ->
        let oc = Unix.out_channel_of_descr fd in
        output_string oc content;
        flush oc);
    Ok ()
  with
  | Unix.Unix_error (Unix.EEXIST, _, _) ->
      Error (Printf.sprintf "Refusing to overwrite existing file: %s" path)
  | Unix.Unix_error (e, _, _) ->
      Error
        (Printf.sprintf "Failed to write %s: %s" path (Unix.error_message e))

let create (opts : options) =
  match normalize_slug opts.name with
  | Error _ as e -> e
  | Ok slug -> (
      match ensure_dir_recursive opts.migrations_dir with
      | Error _ as e -> e
      | Ok () -> (
          let existing, max_seq = scan_existing_versions opts.migrations_dir in
          let version_res =
            match opts.numbering with
            | Utc_timestamp ->
                let now =
                  match opts.now with Some t -> t | None -> Ptime_clock.now ()
                in
                next_utc_version ~existing now
            | Sequential ->
                let next = max_seq + 1 in
                if next > 9999 then
                  Error "Sequential migration version limit (9999) exceeded."
                else Ok (Printf.sprintf "%04d" next)
          in
          match version_res with
          | Error _ as e -> e
          | Ok version -> (
              let stem = Printf.sprintf "%s_%s" version slug in
              let base_path =
                Filename.concat opts.migrations_dir (stem ^ ".sql")
              in
              let targets =
                [ (base_path, "base SQL") ]
                @ (if opts.postgres_override then
                     [
                       ( Filename.concat opts.migrations_dir
                           (stem ^ ".postgres.sql"),
                         "PostgreSQL override" );
                     ]
                   else [])
                @
                if opts.sqlite_override then
                  [
                    ( Filename.concat opts.migrations_dir (stem ^ ".sqlite.sql"),
                      "SQLite override" );
                  ]
                else []
              in
              let existing_conflict =
                List.find_opt (fun (p, _) -> Sys.file_exists p) targets
              in
              match existing_conflict with
              | Some (p, _) ->
                  Error
                    (Printf.sprintf "Refusing to overwrite existing file: %s" p)
              | None ->
                  let rec write_all acc = function
                    | [] ->
                        Ok
                          {
                            version;
                            slug;
                            tx_mode = opts.tx_mode;
                            created_files = List.rev acc;
                          }
                    | (path, label) :: rest -> (
                        let content =
                          render_template ~version ~slug ~tx_mode:opts.tx_mode
                            ~label
                        in
                        match write_new_file ~path ~content with
                        | Ok () -> write_all (path :: acc) rest
                        | Error _ as e -> e)
                  in
                  write_all [] targets)))

let generated_data_to_yojson (g : generated) : Yojson.Safe.t =
  `Assoc
    [
      ("version", `String g.version);
      ("name", `String g.slug);
      ("txMode", `String (Splitter.tx_mode_to_string g.tx_mode));
      ("createdFiles", `List (List.map (fun p -> `String p) g.created_files));
    ]
