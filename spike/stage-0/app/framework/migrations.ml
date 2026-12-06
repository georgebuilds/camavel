type dialect =
  | Postgres
  | Sqlite

type migration_state =
  | Applied
  | Failed_nontx

type tx_mode =
  | Transactional
  | Non_transactional

type migration_file = {
  version : string;
  name : string;
  path : string;
  dialect_override : dialect option;
  tx_mode : tx_mode;
  sql : string;
  checksum_sha256 : string;
}

type ledger_row = {
  version : string;
  name : string;
  checksum_sha256 : string;
  state : migration_state;
  applied_at : string;
}

type entry_status =
  | Applied
  | Pending
  | Failed_nontx
  | Checksum_mismatch of { recorded : string; current : string }
  | Missing_file

type status_entry = {
  version : string;
  name : string;
  status : entry_status;
  tx_mode : tx_mode option;
  applied_at : string option;
  checksum_sha256 : string;
}

type drift_object_kind =
  | Table
  | Column
  | Index
  | Foreign_key
  | Check_constraint

type drift_diff = {
  object_kind : drift_object_kind;
  table_name : string;
  object_name : string;
  detail : string;
}

type drift_report = {
  dialect : dialect;
  matches : bool;
  live_fingerprint : string;
  expected_fingerprint : string;
  diffs : drift_diff list;
}

type apply_summary = {
  dialect : dialect;
  applied_versions : string list;
  already_applied_count : int;
  elapsed_ms : int;
}

type error =
  | Lock_timeout of { lock_key : int64; timeout_ms : int }
  | Checksum_mismatch of {
      version : string;
      name : string;
      expected : string;
      actual : string;
    }
  | Blocked_by_failed_nontx of {
      version : string;
      name : string;
      applied_at : string;
    }
  | Invalid_migration_dir of string
  | Sql_execution_failed of {
      version : string;
      name : string;
      statement_index : int;
      tx_mode : tx_mode;
      message : string;
    }
  | Connection_failed of string

type config = {
  migrations_dir : string;
  lock_timeout_ms : int;
  advisory_lock_key : int64 option;
}

let default_config =
  {
    migrations_dir = "database/migrations";
    lock_timeout_ms = 15000;
    advisory_lock_key = None;
  }

let dialect_to_string = function
  | Postgres -> "postgres"
  | Sqlite -> "sqlite"

let tx_mode_to_string = function
  | Transactional -> "transactional"
  | Non_transactional -> "non_transactional"

let drift_kind_to_string = function
  | Table -> "table"
  | Column -> "column"
  | Index -> "index"
  | Foreign_key -> "foreign_key"
  | Check_constraint -> "check_constraint"

let dialect_of_database_url uri =
  match Uri.scheme uri with
  | Some ("postgresql" | "postgres") -> Ok Postgres
  | Some ("sqlite3" | "sqlite") -> Ok Sqlite
  | Some other ->
      Error (Connection_failed ("Unsupported database URI scheme: " ^ other))
  | None ->
      Error
        (Connection_failed ("Missing scheme in database URI: " ^ Uri.to_string uri))

let exit_code_of_error = function
  | Sql_execution_failed _ | Connection_failed _ -> 1
  | Invalid_migration_dir _ -> 2
  | Checksum_mismatch _ -> 3
  | Blocked_by_failed_nontx _ -> 4
  | Lock_timeout _ -> 6

let error_to_string = function
  | Lock_timeout { lock_key; timeout_ms } ->
      Printf.sprintf "Migration lock timeout after %d ms (lock_key=%Ld)"
        timeout_ms lock_key
  | Checksum_mismatch { version; name; expected; actual } ->
      Printf.sprintf
        "Checksum mismatch for applied migration %s_%s: recorded=%s current=%s"
        version name expected actual
  | Blocked_by_failed_nontx { version; name; applied_at } ->
      Printf.sprintf
        "Blocked by failed non-transactional migration %s_%s (recorded at %s); \
         run `spike-migrate resolve --version %s --mark-applied` or `--delete-record`"
        version name applied_at version
  | Invalid_migration_dir msg -> "Invalid migrations directory: " ^ msg
  | Sql_execution_failed { version; name; statement_index; tx_mode; message } ->
      Printf.sprintf "Migration %s_%s (%s) failed at statement %d: %s" version
        name (tx_mode_to_string tx_mode) statement_index message
  | Connection_failed msg -> "Database connection error: " ^ msg

let normalize_newlines s =
  let len = String.length s in
  let buf = Buffer.create len in
  let i = ref 0 in
  while !i < len do
    if s.[!i] = '\r' && !i + 1 < len && s.[!i + 1] = '\n' then (
      Buffer.add_char buf '\n';
      i := !i + 2)
    else (
      Buffer.add_char buf s.[!i];
      incr i)
  done;
  Buffer.contents buf

let normalize_and_checksum sql =
  let normalized = normalize_newlines sql in
  Digestif.SHA256.(digest_string normalized |> to_hex)

let derive_advisory_lock_key ~database_name =
  let raw =
    Digestif.SHA256.(
      digest_string ("laravel-ml:migrations:v1:" ^ database_name)
      |> to_raw_string)
  in
  String.get_int64_be raw 0

let read_file_contents path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let is_ascii_digit c = c >= '0' && c <= '9'
let is_slug_char c = (c >= 'a' && c <= 'z') || is_ascii_digit c || c = '_'

let is_tag_start c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'

let is_tag_char c = is_tag_start c || is_ascii_digit c

let is_whitespace c = c = ' ' || c = '\t' || c = '\r' || c = '\n'

let contains_substring haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then
    true
  else if nlen > hlen then
    false
  else
    let rec loop i =
      if i + nlen > hlen then
        false
      else if String.sub haystack i nlen = needle then
        true
      else
        loop (i + 1)
    in
    loop 0

let replace_all ~needle ~replacement haystack =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 || nlen > hlen then
    haystack
  else
    let buf = Buffer.create hlen in
    let i = ref 0 in
    while !i < hlen do
      if !i + nlen <= hlen && String.sub haystack !i nlen = needle then (
        Buffer.add_string buf replacement;
        i := !i + nlen)
      else (
        Buffer.add_char buf haystack.[!i];
        incr i)
    done;
    Buffer.contents buf

let normalize_whitespace s =
  let len = String.length s in
  let buf = Buffer.create len in
  let in_ws = ref true in
  for i = 0 to len - 1 do
    let c = s.[i] in
    if is_whitespace c then (
      if not !in_ws then (
        Buffer.add_char buf ' ';
        in_ws := true))
    else (
      Buffer.add_char buf c;
      in_ws := false)
  done;
  String.trim (Buffer.contents buf)

let strip_sql_comments_only_check s =
  (* Returns true iff [s] contains at least one non-whitespace, non-comment token. *)
  let len = String.length s in
  let i = ref 0 in
  let found_token = ref false in
  while !i < len && not !found_token do
    let c = s.[!i] in
    if is_whitespace c then
      incr i
    else if c = '-' && !i + 1 < len && s.[!i + 1] = '-' then (
      i := !i + 2;
      while !i < len && s.[!i] <> '\n' do
        incr i
      done)
    else if c = '/' && !i + 1 < len && s.[!i + 1] = '*' then (
      i := !i + 2;
      let depth = ref 1 in
      while !i < len && !depth > 0 do
        if s.[!i] = '/' && !i + 1 < len && s.[!i + 1] = '*' then (
          incr depth;
          i := !i + 2)
        else if s.[!i] = '*' && !i + 1 < len && s.[!i + 1] = '/' then (
          decr depth;
          i := !i + 2)
        else
          incr i
      done)
    else
      found_token := true
  done;
  !found_token

let match_dollar_tag s pos =
  let len = String.length s in
  if pos >= len || s.[pos] <> '$' then
    None
  else if pos + 1 < len && s.[pos + 1] = '$' then
    Some "$$"
  else if pos + 1 < len && is_tag_start s.[pos + 1] then (
    let j = ref (pos + 2) in
    while !j < len && is_tag_char s.[!j] do
      incr j
    done;
    if !j < len && s.[!j] = '$' then
      Some (String.sub s pos (!j - pos + 1))
    else
      None)
  else
    None

let split_sql_statements sql =
  let len = String.length sql in
  let stmts = ref [] in
  let buf = Buffer.create 256 in
  let flush () =
    let raw = String.trim (Buffer.contents buf) in
    Buffer.clear buf;
    if raw <> "" && strip_sql_comments_only_check raw then
      stmts := raw :: !stmts
  in
  let i = ref 0 in
  let in_sq = ref false in
  let sq_escape = ref false in
  let in_dq = ref false in
  let in_line_comment = ref false in
  let block_depth = ref 0 in
  let dollar_tag : string option ref = ref None in
  while !i < len do
    let c = sql.[!i] in
    if !in_line_comment then (
      Buffer.add_char buf c;
      if c = '\n' then in_line_comment := false;
      incr i)
    else if !block_depth > 0 then (
      if c = '/' && !i + 1 < len && sql.[!i + 1] = '*' then (
        Buffer.add_string buf "/*";
        incr block_depth;
        i := !i + 2)
      else if c = '*' && !i + 1 < len && sql.[!i + 1] = '/' then (
        Buffer.add_string buf "*/";
        decr block_depth;
        i := !i + 2)
      else (
        Buffer.add_char buf c;
        incr i))
    else if !in_sq then (
      if !sq_escape && c = '\\' && !i + 1 < len then (
        Buffer.add_char buf c;
        Buffer.add_char buf sql.[!i + 1];
        i := !i + 2)
      else if c = '\'' then (
        Buffer.add_char buf c;
        if !i + 1 < len && sql.[!i + 1] = '\'' then (
          Buffer.add_char buf '\'';
          i := !i + 2)
        else (
          in_sq := false;
          sq_escape := false;
          incr i))
      else (
        Buffer.add_char buf c;
        incr i))
    else if !in_dq then (
      Buffer.add_char buf c;
      if c = '"' then (
        if !i + 1 < len && sql.[!i + 1] = '"' then (
          Buffer.add_char buf '"';
          i := !i + 2)
        else (
          in_dq := false;
          incr i))
      else
        incr i)
    else
      match !dollar_tag with
      | Some tag ->
          let tlen = String.length tag in
          if !i + tlen <= len && String.sub sql !i tlen = tag then (
            Buffer.add_string buf tag;
            dollar_tag := None;
            i := !i + tlen)
          else (
            Buffer.add_char buf c;
            incr i)
      | None ->
          if c = '-' && !i + 1 < len && sql.[!i + 1] = '-' then (
            Buffer.add_string buf "--";
            in_line_comment := true;
            i := !i + 2)
          else if c = '/' && !i + 1 < len && sql.[!i + 1] = '*' then (
            Buffer.add_string buf "/*";
            block_depth := 1;
            i := !i + 2)
          else if
            (c = 'E' || c = 'e')
            && !i + 1 < len
            && sql.[!i + 1] = '\''
            && (!i = 0 || not (is_tag_char sql.[!i - 1]))
          then (
            Buffer.add_char buf c;
            Buffer.add_char buf '\'';
            in_sq := true;
            sq_escape := true;
            i := !i + 2)
          else if c = '\'' then (
            Buffer.add_char buf c;
            in_sq := true;
            sq_escape := false;
            incr i)
          else if c = '"' then (
            Buffer.add_char buf c;
            in_dq := true;
            incr i)
          else if c = '$' then (
            match match_dollar_tag sql !i with
            | Some tag ->
                Buffer.add_string buf tag;
                dollar_tag := Some tag;
                i := !i + String.length tag
            | None ->
                Buffer.add_char buf c;
                incr i)
          else if c = ';' then (
            flush ();
            incr i)
          else (
            Buffer.add_char buf c;
            incr i)
  done;
  flush ();
  List.rev !stmts

let extract_directive_payload line =
  let trimmed = String.trim line in
  let prefixes = [ "-- laravel-ml:"; "-- camavel:" ] in
  List.find_map
    (fun prefix ->
      let plen = String.length prefix in
      if String.length trimmed >= plen && String.sub trimmed 0 plen = prefix then
        Some (String.trim (String.sub trimmed plen (String.length trimmed - plen)))
      else
        None)
    prefixes

let parse_directives ~path sql =
  let normalized = normalize_newlines sql in
  let lines = String.split_on_char '\n' normalized in
  let rec scan_header tx_mode = function
    | [] -> Ok tx_mode
    | line :: rest -> (
        let trimmed = String.trim line in
        if trimmed = "" then
          scan_header tx_mode rest
        else if String.length trimmed >= 2 && String.sub trimmed 0 2 = "--" then
          match extract_directive_payload trimmed with
          | None -> scan_header tx_mode rest
          | Some payload -> (
              match payload with
              | "transaction=false" -> scan_header Non_transactional rest
              | "transaction=true" -> scan_header Transactional rest
              | other ->
                  Error
                    (Invalid_migration_dir
                       (Printf.sprintf "Unrecognized migration directive '%s' in %s"
                          other path)))
        else
          (* First SQL token reached; verify no directive appears after SQL tokens. *)
          let has_late_directive =
            List.exists
              (fun l -> Option.is_some (extract_directive_payload l))
              (line :: rest)
          in
          if has_late_directive then
            Error
              (Invalid_migration_dir
                 (Printf.sprintf
                    "Migration directive must appear in leading header comments before SQL tokens in %s"
                    path))
          else
            Ok tx_mode)
  in
  scan_header Transactional lines

type parsed_filename = {
  version : string;
  slug : string;
  override : dialect option;
}

let parse_migration_filename fname =
  let len = String.length fname in
  let ends_with suffix =
    let slen = String.length suffix in
    len > slen && String.sub fname (len - slen) slen = suffix
  in
  let stem_opt, override =
    if ends_with ".postgres.sql" then
      Some (String.sub fname 0 (len - String.length ".postgres.sql")), Some Postgres
    else if ends_with ".sqlite.sql" then
      Some (String.sub fname 0 (len - String.length ".sqlite.sql")), Some Sqlite
    else if ends_with ".sql" then
      Some (String.sub fname 0 (len - String.length ".sql")), None
    else
      None, None
  in
  match stem_opt with
  | None -> None
  | Some stem ->
      let slen = String.length stem in
      if slen < 6 then
        None
      else if
        is_ascii_digit stem.[0]
        && is_ascii_digit stem.[1]
        && is_ascii_digit stem.[2]
        && is_ascii_digit stem.[3]
        && stem.[4] = '_'
      then (
        let version = String.sub stem 0 4 in
        let slug = String.sub stem 5 (slen - 5) in
        let valid_slug = ref (String.length slug > 0) in
        for i = 0 to String.length slug - 1 do
          if not (is_slug_char slug.[i]) then valid_slug := false
        done;
        if !valid_slug then
          Some { version; slug; override }
        else
          None)
      else
        None

type version_group = {
  version : string;
  slug : string;
  mutable base_path : string option;
  mutable pg_path : string option;
  mutable sqlite_path : string option;
}

let discover ~dialect ~migrations_dir =
  if not (Sys.file_exists migrations_dir && Sys.is_directory migrations_dir) then
    Error
      (Invalid_migration_dir
         ("Directory does not exist or is not a directory: " ^ migrations_dir))
  else
    let entries =
      try Ok (Array.to_list (Sys.readdir migrations_dir))
      with Sys_error msg -> Error (Invalid_migration_dir msg)
    in
    match entries with
    | Error _ as e -> e
    | Ok names ->
        let groups : (string, version_group) Hashtbl.t = Hashtbl.create 16 in
        let rec ingest = function
          | [] -> Ok ()
          | fname :: rest ->
              if String.length fname > 0 && fname.[0] = '.' then
                ingest rest
              else (
                let full_path = Filename.concat migrations_dir fname in
                if Sys.is_directory full_path then
                  Error
                    (Invalid_migration_dir
                       ("Unexpected subdirectory in migrations dir: " ^ fname))
                else
                  match parse_migration_filename fname with
                  | None ->
                      Error
                        (Invalid_migration_dir
                           ("Invalid migration filename: " ^ fname))
                  | Some { version; slug; override } -> (
                      let grp_res =
                        match Hashtbl.find_opt groups version with
                        | None ->
                            let g =
                              {
                                version;
                                slug;
                                base_path = None;
                                pg_path = None;
                                sqlite_path = None;
                              }
                            in
                            Hashtbl.add groups version g;
                            Ok g
                        | Some g ->
                            if not (String.equal g.slug slug) then
                              Error
                                (Invalid_migration_dir
                                   (Printf.sprintf
                                      "Duplicate migration version %s with conflicting slugs '%s' and '%s'"
                                      version g.slug slug))
                            else
                              Ok g
                      in
                      match grp_res with
                      | Error _ as e -> e
                      | Ok g ->
                          (match override with
                           | None -> g.base_path <- Some full_path
                           | Some Postgres -> g.pg_path <- Some full_path
                           | Some Sqlite -> g.sqlite_path <- Some full_path);
                          ingest rest))
        in
        (match ingest (List.sort String.compare names) with
         | Error _ as e -> e
         | Ok () ->
             let ordered =
               Hashtbl.fold (fun _ g acc -> g :: acc) groups []
               |> List.sort (fun a b -> String.compare a.version b.version)
             in
             let rec build acc = function
               | [] -> Ok (List.rev acc)
               | g :: rest -> (
                   match g.base_path with
                   | None ->
                       Error
                         (Invalid_migration_dir
                            (Printf.sprintf
                               "Orphaned dialect override for %s_%s without base .sql file"
                               g.version g.slug))
                   | Some base_p -> (
                       let chosen_path, dialect_override =
                         match dialect with
                         | Postgres -> (
                             match g.pg_path with
                             | Some p -> p, Some Postgres
                             | None -> base_p, None)
                         | Sqlite -> (
                             match g.sqlite_path with
                             | Some p -> p, Some Sqlite
                             | None -> base_p, None)
                       in
                       let raw_sql_res =
                         try Ok (read_file_contents chosen_path)
                         with Sys_error msg ->
                           Error (Invalid_migration_dir msg)
                       in
                       match raw_sql_res with
                       | Error _ as e -> e
                       | Ok raw_sql -> (
                           match parse_directives ~path:chosen_path raw_sql with
                           | Error _ as e -> e
                           | Ok tx_mode ->
                               let normalized = normalize_newlines raw_sql in
                               let checksum_sha256 =
                                 Digestif.SHA256.(
                                   digest_string normalized |> to_hex)
                               in
                               let mf =
                                 {
                                   version = g.version;
                                   name = g.slug;
                                   path = chosen_path;
                                   dialect_override;
                                   tx_mode;
                                   sql = normalized;
                                   checksum_sha256;
                                 }
                               in
                               build (mf :: acc) rest)))
             in
             build [] ordered)

let pretend ~dialect ~migrations_dir =
  match discover ~dialect ~migrations_dir with
  | Error _ as e -> e
  | Ok files ->
      Ok (List.map (fun mf -> mf, split_sql_statements mf.sql) files)

let exec_oneshot (module C : Caqti_eio.CONNECTION) sql =
  let req =
    Caqti.Template.Request.create Caqti.Template.Request.Direct
      (Caqti_type.unit, Caqti_type.unit, Caqti.Template.Row_mult.zero)
      (fun _ -> Caqti.Template.Query.lit sql)
  in
  C.exec req ()

let find_oneshot (module C : Caqti_eio.CONNECTION) param_t row_t sql param =
  let req = Caqti_request.Infix.(param_t ->! row_t) ~oneshot:true sql in
  C.find req param

let find_opt_oneshot (module C : Caqti_eio.CONNECTION) param_t row_t sql param =
  let req = Caqti_request.Infix.(param_t ->? row_t) ~oneshot:true sql in
  C.find_opt req param

let collect_oneshot (module C : Caqti_eio.CONNECTION) param_t row_t sql param =
  let req = Caqti_request.Infix.(param_t ->* row_t) ~oneshot:true sql in
  C.collect_list req param

let is_sqlite_busy_error msg =
  let lower = String.lowercase_ascii msg in
  contains_substring lower "database is locked"
  || contains_substring lower "database table is locked"
  || contains_substring lower "busy"

let connect_single ~sw ~env database_url =
  match Caqti_eio_unix.connect ~sw ~stdenv:env database_url with
  | Ok conn -> Ok conn
  | Error err -> Error (Connection_failed (Caqti_error.show err))

let disconnect_safe (module C : Caqti_eio.CONNECTION) =
  Eio.Cancel.protect (fun () -> try C.disconnect () with _ -> ())

let with_connection ~sw ~env database_url f =
  match connect_single ~sw ~env database_url with
  | Error _ as e -> e
  | Ok conn ->
      Fun.protect ~finally:(fun () -> disconnect_safe conn) (fun () -> f conn)

let configure_sqlite_conn (module C : Caqti_eio.CONNECTION) ~busy_ms =
  let busy_req =
    Caqti_request.Infix.(Caqti_type.unit ->* Caqti_type.int)
      ~oneshot:true
      (Printf.sprintf "PRAGMA busy_timeout = %d" busy_ms)
  in
  match C.collect_list busy_req () with
  | Error err -> Error (Caqti_error.show err)
  | Ok _ -> (
      match exec_oneshot (module C) "PRAGMA foreign_keys = ON" with
      | Error err -> Error (Caqti_error.show err)
      | Ok () -> (
          let jm_req =
            Caqti_request.Infix.(Caqti_type.unit ->* Caqti_type.string)
              ~oneshot:true "PRAGMA journal_mode"
          in
          match C.collect_list jm_req () with
          | Ok ("wal" :: _) | Ok ("WAL" :: _) -> Ok ()
          | _ -> (
              let set_wal =
                Caqti_request.Infix.(Caqti_type.unit ->* Caqti_type.string)
                  ~oneshot:true "PRAGMA journal_mode = WAL"
              in
              match C.collect_list set_wal () with
              | Ok _ -> Ok ()
              | Error err -> Error (Caqti_error.show err))))

let sqlite_db_path_of_uri uri =
  let p = Uri.path uri in
  if p = "" then ":memory:" else p

let with_sqlite_file_lock ~clock ~db_path ~timeout_ms f =
  if db_path = ":memory:" then
    f ()
  else
    let lock_path = db_path ^ ".migrate.lock" in
    let fd =
      Unix.openfile lock_path [ Unix.O_CREAT; Unix.O_RDWR ] 0o600
    in
    let deadline = Eio.Time.now clock +. (float_of_int timeout_ms /. 1000.0) in
    let rec acquire backoff_s =
      let acquired =
        try
          Unix.lockf fd Unix.F_TLOCK 0;
          true
        with
        | Unix.Unix_error ((Unix.EAGAIN | Unix.EACCES | Unix.EWOULDBLOCK), _, _)
          ->
            false
      in
      if acquired then
        Ok ()
      else
        let rem = deadline -. Eio.Time.now clock in
        if rem <= 0.0 then
          Error (Lock_timeout { lock_key = 0L; timeout_ms })
        else (
          Eio.Time.sleep clock (min backoff_s rem);
          acquire (min 0.1 (backoff_s *. 2.0)))
    in
    Fun.protect
      ~finally:(fun () ->
        Eio.Cancel.protect (fun () ->
          (try Unix.lockf fd Unix.F_ULOCK 0 with _ -> ());
          try Unix.close fd with _ -> ()))
      (fun () ->
        match acquire 0.025 with
        | Error _ as e -> e
        | Ok () -> f ())

let sqlite_begin_immediate_with_retry ~clock (module C : Caqti_eio.CONNECTION)
    ~timeout_ms =
  let deadline = Eio.Time.now clock +. (float_of_int timeout_ms /. 1000.0) in
  let rec loop backoff_s =
    match exec_oneshot (module C) "BEGIN IMMEDIATE" with
    | Ok () -> Ok ()
    | Error err ->
        let msg = Caqti_error.show err in
        if is_sqlite_busy_error msg then
          let rem = deadline -. Eio.Time.now clock in
          if rem <= 0.0 then
            Error (Lock_timeout { lock_key = 0L; timeout_ms })
          else (
            Eio.Time.sleep clock (min backoff_s rem);
            loop (min 0.1 (backoff_s *. 2.0)))
        else
          Error (Connection_failed msg)
  in
  loop 0.025

let with_pg_advisory_lock ~clock (module C : Caqti_eio.CONNECTION)
    ~(config : config) f =
  let db_name_res =
    match find_oneshot (module C) Caqti_type.unit Caqti_type.string
            "SELECT current_database()" ()
    with
    | Ok name -> Ok name
    | Error err -> Error (Connection_failed (Caqti_error.show err))
  in
  match db_name_res with
  | Error _ as e -> e
  | Ok database_name ->
      let lock_key =
        match config.advisory_lock_key with
        | Some k -> k
        | None -> derive_advisory_lock_key ~database_name
      in
      let deadline =
        Eio.Time.now clock +. (float_of_int config.lock_timeout_ms /. 1000.0)
      in
      let try_lock () =
        find_oneshot (module C) Caqti_type.int64 Caqti_type.bool
          "SELECT pg_try_advisory_lock($1)" lock_key
      in
      let rec acquire backoff_s =
        match try_lock () with
        | Error err -> Error (Connection_failed (Caqti_error.show err))
        | Ok true -> Ok ()
        | Ok false ->
            let rem = deadline -. Eio.Time.now clock in
            if rem <= 0.0 then
              Error
                (Lock_timeout
                   { lock_key; timeout_ms = config.lock_timeout_ms })
            else (
              Eio.Time.sleep clock (min backoff_s rem);
              acquire (min 0.1 (backoff_s *. 2.0)))
      in
      (match acquire 0.025 with
       | Error _ as e -> e
       | Ok () ->
           Fun.protect
             ~finally:(fun () ->
               Eio.Cancel.protect (fun () ->
                 ignore
                   (find_oneshot (module C) Caqti_type.int64 Caqti_type.bool
                      "SELECT pg_advisory_unlock($1)" lock_key)))
             (fun () -> f lock_key))

let bootstrap_ledger_sql = function
  | Postgres ->
      "CREATE TABLE IF NOT EXISTS schema_migrations ( \
         version         TEXT PRIMARY KEY, \
         name            TEXT NOT NULL, \
         checksum_sha256 TEXT NOT NULL, \
         state           TEXT NOT NULL CHECK (state IN ('applied', 'failed_nontx')), \
         applied_at      TIMESTAMPTZ NOT NULL DEFAULT now() \
       )"
  | Sqlite ->
      "CREATE TABLE IF NOT EXISTS schema_migrations ( \
         version         TEXT PRIMARY KEY, \
         name            TEXT NOT NULL, \
         checksum_sha256 TEXT NOT NULL, \
         state           TEXT NOT NULL CHECK (state IN ('applied', 'failed_nontx')), \
         applied_at      TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')) \
       )"

let ledger_exists ~dialect (module C : Caqti_eio.CONNECTION) =
  match dialect with
  | Postgres -> (
      match
        find_opt_oneshot (module C) Caqti_type.unit Caqti_type.string
          "SELECT table_name::text FROM information_schema.tables \
           WHERE table_schema = current_schema() AND table_name = 'schema_migrations'"
          ()
      with
      | Ok opt -> Ok (Option.is_some opt)
      | Error err -> Error (Connection_failed (Caqti_error.show err)))
  | Sqlite -> (
      match
        find_opt_oneshot (module C) Caqti_type.unit Caqti_type.string
          "SELECT name FROM sqlite_master WHERE type = 'table' AND name = 'schema_migrations'"
          ()
      with
      | Ok opt -> Ok (Option.is_some opt)
      | Error err -> Error (Connection_failed (Caqti_error.show err)))

let read_ledger_rows ~dialect (module C : Caqti_eio.CONNECTION) =
  let sql =
    match dialect with
    | Postgres ->
        "SELECT version, name, checksum_sha256, state, \
                to_char(applied_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.MS\"Z\"') \
         FROM schema_migrations ORDER BY version ASC"
    | Sqlite ->
        "SELECT version, name, checksum_sha256, state, applied_at \
         FROM schema_migrations ORDER BY version ASC"
  in
  let row_t = Caqti_type.(t5 string string string string string) in
  match collect_oneshot (module C) Caqti_type.unit row_t sql () with
  | Error err -> Error (Connection_failed (Caqti_error.show err))
  | Ok rows ->
      let parsed =
        List.map
          (fun (version, name, checksum_sha256, state_s, applied_at) ->
            let state : migration_state =
              match state_s with
              | "failed_nontx" -> Failed_nontx
              | _ -> Applied
            in
            { version; name; checksum_sha256; state; applied_at })
          rows
      in
      Ok parsed

let validate_ledger_against_files ~(ledger : ledger_row list)
    ~(files : migration_file list) =
  let file_map : (string, migration_file) Hashtbl.t =
    Hashtbl.create (List.length files + 4)
  in
  List.iter (fun (mf : migration_file) -> Hashtbl.replace file_map mf.version mf) files;
  let rec check = function
    | [] -> Ok ()
    | (row : ledger_row) :: rest -> (
        match row.state with
        | Failed_nontx ->
            Error
              (Blocked_by_failed_nontx
                 {
                   version = row.version;
                   name = row.name;
                   applied_at = row.applied_at;
                 })
        | Applied -> (
            match Hashtbl.find_opt file_map row.version with
            | None -> check rest
            | Some mf ->
                if not (String.equal mf.checksum_sha256 row.checksum_sha256)
                then
                  Error
                    (Checksum_mismatch
                       {
                         version = row.version;
                         name = row.name;
                         expected = row.checksum_sha256;
                         actual = mf.checksum_sha256;
                       })
                else
                  check rest))
  in
  (* Check checksum mismatches across all Applied rows first so tamper is always exit 3. *)
  let applied_rows =
    List.filter (fun (r : ledger_row) -> r.state = Applied) ledger
  in
  let nontx_rows =
    List.filter (fun (r : ledger_row) -> r.state = Failed_nontx) ledger
  in
  match check applied_rows with
  | Error _ as e -> e
  | Ok () -> check nontx_rows

let status ~sw ~env ~database_url ~config =
  match dialect_of_database_url database_url with
  | Error _ as e -> e
  | Ok dialect -> (
      match discover ~dialect ~migrations_dir:config.migrations_dir with
      | Error _ as e -> e
      | Ok files ->
          with_connection ~sw ~env database_url (fun conn ->
            let init_res =
              match dialect with
              | Postgres -> Ok ()
              | Sqlite -> (
                  match
                    configure_sqlite_conn conn ~busy_ms:config.lock_timeout_ms
                  with
                  | Ok () -> Ok ()
                  | Error msg -> Error (Connection_failed msg))
            in
            match init_res with
            | Error _ as e -> e
            | Ok () -> (
                match ledger_exists ~dialect conn with
                | Error _ as e -> e
                | Ok exists -> (
                    let ledger_res =
                      if exists then read_ledger_rows ~dialect conn else Ok []
                    in
                    match ledger_res with
                    | Error _ as e -> e
                    | Ok ledger ->
                        let ledger_map : (string, ledger_row) Hashtbl.t =
                          Hashtbl.create 16
                        in
                        List.iter
                          (fun (r : ledger_row) ->
                            Hashtbl.replace ledger_map r.version r)
                          ledger;
                        let file_map : (string, migration_file) Hashtbl.t =
                          Hashtbl.create 16
                        in
                        List.iter
                          (fun (f : migration_file) ->
                            Hashtbl.replace file_map f.version f)
                          files;
                        let versions =
                          let tbl = Hashtbl.create 32 in
                          List.iter
                            (fun (f : migration_file) ->
                              Hashtbl.replace tbl f.version ())
                            files;
                          List.iter
                            (fun (r : ledger_row) ->
                              Hashtbl.replace tbl r.version ())
                            ledger;
                          Hashtbl.fold (fun v () acc -> v :: acc) tbl []
                          |> List.sort String.compare
                        in
                        let entries =
                          List.map
                            (fun version ->
                              match
                                ( Hashtbl.find_opt file_map version,
                                  Hashtbl.find_opt ledger_map version )
                              with
                              | Some mf, None ->
                                  {
                                    version;
                                    name = mf.name;
                                    status = Pending;
                                    tx_mode = Some mf.tx_mode;
                                    applied_at = None;
                                    checksum_sha256 = mf.checksum_sha256;
                                  }
                              | Some mf, Some row ->
                                  let st =
                                    match row.state with
                                    | Failed_nontx -> Failed_nontx
                                    | Applied ->
                                        if
                                          String.equal mf.checksum_sha256
                                            row.checksum_sha256
                                        then
                                          Applied
                                        else
                                          Checksum_mismatch
                                            {
                                              recorded = row.checksum_sha256;
                                              current = mf.checksum_sha256;
                                            }
                                  in
                                  {
                                    version;
                                    name = mf.name;
                                    status = st;
                                    tx_mode = Some mf.tx_mode;
                                    applied_at = Some row.applied_at;
                                    checksum_sha256 = mf.checksum_sha256;
                                  }
                              | None, Some row ->
                                  {
                                    version;
                                    name = row.name;
                                    status =
                                      (match row.state with
                                       | Failed_nontx -> Failed_nontx
                                       | Applied -> Missing_file);
                                    tx_mode = None;
                                    applied_at = Some row.applied_at;
                                    checksum_sha256 = row.checksum_sha256;
                                  }
                              | None, None -> assert false)
                            versions
                        in
                        Ok entries))))

let insert_ledger_row (module C : Caqti_eio.CONNECTION) ~version ~name
    ~checksum_sha256 ~state =
  let req =
    Caqti_request.Infix.(
      Caqti_type.(t4 string string string string) ->. Caqti_type.unit)
      ~oneshot:true
      "INSERT INTO schema_migrations (version, name, checksum_sha256, state) \
       VALUES (?, ?, ?, ?)"
  in
  C.exec req (version, name, checksum_sha256, state)

let mark_ledger_applied ~dialect (module C : Caqti_eio.CONNECTION) ~version =
  let sql =
    match dialect with
    | Postgres ->
        "UPDATE schema_migrations SET state = 'applied', applied_at = now() \
         WHERE version = ?"
    | Sqlite ->
        "UPDATE schema_migrations \
         SET state = 'applied', \
             applied_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now') \
         WHERE version = ?"
  in
  let req =
    Caqti_request.Infix.(Caqti_type.string ->. Caqti_type.unit)
      ~oneshot:true sql
  in
  C.exec req version

let rollback_safe (module C : Caqti_eio.CONNECTION) =
  Eio.Cancel.protect (fun () -> ignore (exec_oneshot (module C) "ROLLBACK"))

let run_statements (module C : Caqti_eio.CONNECTION) ~(mf : migration_file)
    stmts =
  let rec loop idx = function
    | [] -> Ok ()
    | stmt :: rest -> (
        match exec_oneshot (module C) stmt with
        | Ok () -> loop (idx + 1) rest
        | Error err ->
            Error
              (Sql_execution_failed
                 {
                   version = mf.version;
                   name = mf.name;
                   statement_index = idx;
                   tx_mode = mf.tx_mode;
                   message = Caqti_error.show err;
                 }))
  in
  loop 1 stmts

let apply_one_migration ~clock ~dialect (module C : Caqti_eio.CONNECTION)
    ~(config : config) (mf : migration_file) =
  let stmts = split_sql_statements mf.sql in
  match mf.tx_mode with
  | Transactional -> (
      let begin_res =
        match dialect with
        | Postgres -> (
            match exec_oneshot (module C) "BEGIN" with
            | Ok () -> Ok ()
            | Error err -> Error (Connection_failed (Caqti_error.show err)))
        | Sqlite ->
            sqlite_begin_immediate_with_retry ~clock (module C)
              ~timeout_ms:config.lock_timeout_ms
      in
      match begin_res with
      | Error _ as e -> e
      | Ok () -> (
          match run_statements (module C) ~mf stmts with
          | Error _ as e ->
              rollback_safe (module C);
              e
          | Ok () -> (
              match
                insert_ledger_row (module C) ~version:mf.version ~name:mf.name
                  ~checksum_sha256:mf.checksum_sha256 ~state:"applied"
              with
              | Error err ->
                  rollback_safe (module C);
                  Error
                    (Sql_execution_failed
                       {
                         version = mf.version;
                         name = mf.name;
                         statement_index = List.length stmts + 1;
                         tx_mode = Transactional;
                         message = Caqti_error.show err;
                       })
              | Ok () -> (
                  match exec_oneshot (module C) "COMMIT" with
                  | Ok () -> Ok ()
                  | Error err ->
                      rollback_safe (module C);
                      Error
                        (Sql_execution_failed
                           {
                             version = mf.version;
                             name = mf.name;
                             statement_index = List.length stmts + 1;
                             tx_mode = Transactional;
                             message = Caqti_error.show err;
                           })))))
  | Non_transactional -> (
      (* Step 1: commit pre-inserted failed_nontx marker before executing DDL. *)
      let pre_begin =
        match dialect with
        | Postgres -> (
            match exec_oneshot (module C) "BEGIN" with
            | Ok () -> Ok ()
            | Error err -> Error (Connection_failed (Caqti_error.show err)))
        | Sqlite ->
            sqlite_begin_immediate_with_retry ~clock (module C)
              ~timeout_ms:config.lock_timeout_ms
      in
      match pre_begin with
      | Error _ as e -> e
      | Ok () -> (
          match
            insert_ledger_row (module C) ~version:mf.version ~name:mf.name
              ~checksum_sha256:mf.checksum_sha256 ~state:"failed_nontx"
          with
          | Error err ->
              rollback_safe (module C);
              Error
                (Sql_execution_failed
                   {
                     version = mf.version;
                     name = mf.name;
                     statement_index = 0;
                     tx_mode = Non_transactional;
                     message = Caqti_error.show err;
                   })
          | Ok () -> (
              match exec_oneshot (module C) "COMMIT" with
              | Error err ->
                  rollback_safe (module C);
                  Error
                    (Sql_execution_failed
                       {
                         version = mf.version;
                         name = mf.name;
                         statement_index = 0;
                         tx_mode = Non_transactional;
                         message = Caqti_error.show err;
                       })
              | Ok () -> (
                  (* Step 2: run each statement outside any transaction block. *)
                  match run_statements (module C) ~mf stmts with
                  | Error _ as e -> e
                  | Ok () -> (
                      (* Step 3: update ledger state to applied. *)
                      let post_begin =
                        match dialect with
                        | Postgres -> (
                            match exec_oneshot (module C) "BEGIN" with
                            | Ok () -> Ok ()
                            | Error err ->
                                Error (Connection_failed (Caqti_error.show err)))
                        | Sqlite ->
                            sqlite_begin_immediate_with_retry ~clock (module C)
                              ~timeout_ms:config.lock_timeout_ms
                      in
                      match post_begin with
                      | Error _ as e -> e
                      | Ok () -> (
                          match
                            mark_ledger_applied ~dialect (module C)
                              ~version:mf.version
                          with
                          | Error err ->
                              rollback_safe (module C);
                              Error
                                (Sql_execution_failed
                                   {
                                     version = mf.version;
                                     name = mf.name;
                                     statement_index = List.length stmts + 1;
                                     tx_mode = Non_transactional;
                                     message = Caqti_error.show err;
                                   })
                          | Ok () -> (
                              match exec_oneshot (module C) "COMMIT" with
                              | Ok () -> Ok ()
                              | Error err ->
                                  rollback_safe (module C);
                                  Error
                                    (Sql_execution_failed
                                       {
                                         version = mf.version;
                                         name = mf.name;
                                         statement_index = List.length stmts + 1;
                                         tx_mode = Non_transactional;
                                         message = Caqti_error.show err;
                                       }))))))))

let run_up_on_conn ~clock ~dialect ~database_url ~config ~migrations conn =
  let t0 = Unix.gettimeofday () in
  let run_locked () =
    let bootstrap_and_read () =
      match dialect with
      | Postgres -> (
          match exec_oneshot conn (bootstrap_ledger_sql Postgres) with
          | Error err -> Error (Connection_failed (Caqti_error.show err))
          | Ok () -> read_ledger_rows ~dialect conn)
      | Sqlite -> (
          match
            sqlite_begin_immediate_with_retry ~clock conn
              ~timeout_ms:config.lock_timeout_ms
          with
          | Error _ as e -> e
          | Ok () -> (
              match exec_oneshot conn (bootstrap_ledger_sql Sqlite) with
              | Error err ->
                  rollback_safe conn;
                  let msg = Caqti_error.show err in
                  if is_sqlite_busy_error msg then
                    Error
                      (Lock_timeout
                         { lock_key = 0L; timeout_ms = config.lock_timeout_ms })
                  else
                    Error (Connection_failed msg)
              | Ok () -> (
                  match exec_oneshot conn "COMMIT" with
                  | Error err ->
                      rollback_safe conn;
                      Error (Connection_failed (Caqti_error.show err))
                  | Ok () -> read_ledger_rows ~dialect conn)))
    in
    match bootstrap_and_read () with
    | Error _ as e -> e
    | Ok ledger -> (
        match validate_ledger_against_files ~ledger ~files:migrations with
        | Error _ as e -> e
        | Ok () ->
            let applied_set = Hashtbl.create (List.length ledger + 4) in
            List.iter
              (fun (r : ledger_row) -> Hashtbl.replace applied_set r.version ())
              ledger;
            let pending =
              List.filter
                (fun (mf : migration_file) ->
                  not (Hashtbl.mem applied_set mf.version))
                migrations
            in
            let rec apply_all applied_acc = function
              | [] ->
                  let elapsed_ms =
                    int_of_float
                      (Float.round ((Unix.gettimeofday () -. t0) *. 1000.0))
                  in
                  Ok
                    {
                      dialect;
                      applied_versions = List.rev applied_acc;
                      already_applied_count = List.length ledger;
                      elapsed_ms;
                    }
              | mf :: rest -> (
                  match apply_one_migration ~clock ~dialect conn ~config mf with
                  | Error _ as e -> e
                  | Ok () -> apply_all (mf.version :: applied_acc) rest)
            in
            apply_all [] pending)
  in
  match dialect with
  | Postgres ->
      with_pg_advisory_lock ~clock conn ~config (fun _lock_key -> run_locked ())
  | Sqlite ->
      let db_path = sqlite_db_path_of_uri database_url in
      with_sqlite_file_lock ~clock ~db_path ~timeout_ms:config.lock_timeout_ms
        (fun () ->
          let small_busy = min 50 (max 10 config.lock_timeout_ms) in
          match configure_sqlite_conn conn ~busy_ms:small_busy with
          | Error msg ->
              if is_sqlite_busy_error msg then
                Error
                  (Lock_timeout
                     { lock_key = 0L; timeout_ms = config.lock_timeout_ms })
              else
                Error (Connection_failed msg)
          | Ok () -> run_locked ())

let up_migrations ~sw ~env ~database_url ~config ~migrations =
  match dialect_of_database_url database_url with
  | Error _ as e -> e
  | Ok dialect ->
      let clock = env#clock in
      with_connection ~sw ~env database_url (fun conn ->
        run_up_on_conn ~clock ~dialect ~database_url ~config ~migrations conn)

let up ~sw ~env ~database_url ~config =
  match dialect_of_database_url database_url with
  | Error _ as e -> e
  | Ok dialect -> (
      match discover ~dialect ~migrations_dir:config.migrations_dir with
      | Error _ as e -> e
      | Ok migrations ->
          up_migrations ~sw ~env ~database_url ~config ~migrations)

let resolve_failed_nontx ~sw ~env ~database_url ~config ~version ~action =
  match dialect_of_database_url database_url with
  | Error _ as e -> e
  | Ok dialect ->
      let clock = env#clock in
      with_connection ~sw ~env database_url (fun conn ->
        let do_resolve () =
          match ledger_exists ~dialect conn with
          | Error _ as e -> e
          | Ok false ->
              Error
                (Sql_execution_failed
                   {
                     version;
                     name = "";
                     statement_index = 0;
                     tx_mode = Non_transactional;
                     message = "schema_migrations table does not exist";
                   })
          | Ok true -> (
              let row_req =
                Caqti_request.Infix.(
                  Caqti_type.string ->? Caqti_type.(t2 string string))
                  ~oneshot:true
                  "SELECT name, state FROM schema_migrations WHERE version = ?"
              in
              let (module C : Caqti_eio.CONNECTION) = conn in
              match C.find_opt row_req version with
              | Error err -> Error (Connection_failed (Caqti_error.show err))
              | Ok None ->
                  Error
                    (Sql_execution_failed
                       {
                         version;
                         name = "";
                         statement_index = 0;
                         tx_mode = Non_transactional;
                         message =
                           Printf.sprintf
                             "No ledger record found for version %s" version;
                       })
              | Ok (Some (name, state)) when state <> "failed_nontx" ->
                  Error
                    (Sql_execution_failed
                       {
                         version;
                         name;
                         statement_index = 0;
                         tx_mode = Non_transactional;
                         message =
                           Printf.sprintf
                             "Migration %s_%s has state '%s', expected 'failed_nontx'"
                             version name state;
                       })
              | Ok (Some (name, _)) -> (
                  let exec_res =
                    match action with
                    | `Mark_applied -> mark_ledger_applied ~dialect conn ~version
                    | `Delete_record ->
                        let del_req =
                          Caqti_request.Infix.(
                            Caqti_type.string ->. Caqti_type.unit)
                            ~oneshot:true
                            "DELETE FROM schema_migrations \
                             WHERE version = ? AND state = 'failed_nontx'"
                        in
                        C.exec del_req version
                  in
                  match exec_res with
                  | Ok () -> Ok ()
                  | Error err ->
                      Error
                        (Sql_execution_failed
                           {
                             version;
                             name;
                             statement_index = 1;
                             tx_mode = Non_transactional;
                             message = Caqti_error.show err;
                           })))
        in
        match dialect with
        | Postgres ->
            with_pg_advisory_lock ~clock conn ~config (fun _ -> do_resolve ())
        | Sqlite ->
            let db_path = sqlite_db_path_of_uri database_url in
            with_sqlite_file_lock ~clock ~db_path
              ~timeout_ms:config.lock_timeout_ms (fun () ->
                let small_busy = min 50 (max 10 config.lock_timeout_ms) in
                match configure_sqlite_conn conn ~busy_ms:small_busy with
                | Error msg ->
                    if is_sqlite_busy_error msg then
                      Error
                        (Lock_timeout
                           { lock_key = 0L; timeout_ms = config.lock_timeout_ms })
                    else
                      Error (Connection_failed msg)
                | Ok () -> (
                    match
                      sqlite_begin_immediate_with_retry ~clock conn
                        ~timeout_ms:config.lock_timeout_ms
                    with
                    | Error _ as e -> e
                    | Ok () -> (
                        match do_resolve () with
                        | Error _ as e ->
                            rollback_safe conn;
                            e
                        | Ok () -> (
                            match exec_oneshot conn "COMMIT" with
                            | Ok () -> Ok ()
                            | Error err ->
                                rollback_safe conn;
                                Error (Connection_failed (Caqti_error.show err)))))))

(* -------------------------------------------------------------------------- *)
(* Live catalog snapshot and schema-drift comparison                          *)
(* -------------------------------------------------------------------------- *)

module Schema_snapshot = struct
  type col_info = {
    name : string;
    data_type : string;
    nullable : bool;
    default_expr : string option;
  }

  type index_info = {
    name : string;
    is_unique : bool;
    definition : string;
  }

  type fk_info = {
    name : string;
    definition : string;
  }

  type check_info = {
    name : string;
    definition : string;
  }

  type table_info = {
    name : string;
    columns : col_info list;
    indexes : index_info list;
    foreign_keys : fk_info list;
    checks : check_info list;
  }

  type t = { tables : table_info list }

  let normalize_pg_expr ~schema expr =
    let s = replace_all ~needle:(schema ^ ".") ~replacement:"" expr in
    let s = replace_all ~needle:"public." ~replacement:"" s in
    normalize_whitespace s

  let inspect_postgres (module C : Caqti_eio.CONNECTION) ~schema =
    let tables_res =
      collect_oneshot (module C) Caqti_type.string Caqti_type.string
        "SELECT table_name::text \
         FROM information_schema.tables \
         WHERE table_schema = $1 \
           AND table_type = 'BASE TABLE' \
           AND table_name <> 'schema_migrations' \
         ORDER BY table_name ASC"
        schema
    in
    match tables_res with
    | Error err -> Error (Connection_failed (Caqti_error.show err))
    | Ok table_names ->
        let rec build_tables acc = function
          | [] -> Ok { tables = List.rev acc }
          | tname :: rest -> (
              let cols_res =
                collect_oneshot (module C)
                  Caqti_type.(t2 string string)
                  Caqti_type.(t4 string string string (option string))
                  "SELECT column_name::text, udt_name::text, is_nullable::text, column_default::text \
                   FROM information_schema.columns \
                   WHERE table_schema = $1 AND table_name = $2 \
                   ORDER BY column_name ASC"
                  (schema, tname)
              in
              let idxs_res =
                collect_oneshot (module C)
                  Caqti_type.(t2 string string)
                  Caqti_type.(t3 string bool string)
                  "SELECT ic.relname::text, idx.indisunique, pg_get_indexdef(idx.indexrelid)::text \
                   FROM pg_catalog.pg_index idx \
                   JOIN pg_catalog.pg_class tc ON tc.oid = idx.indrelid \
                   JOIN pg_catalog.pg_class ic ON ic.oid = idx.indexrelid \
                   JOIN pg_catalog.pg_namespace ns ON ns.oid = tc.relnamespace \
                   WHERE ns.nspname = $1 AND tc.relname = $2 \
                   ORDER BY ic.relname ASC"
                  (schema, tname)
              in
              let cons_res =
                collect_oneshot (module C)
                  Caqti_type.(t2 string string)
                  Caqti_type.(t3 string string string)
                  "SELECT c.conname::text, c.contype::text, pg_get_constraintdef(c.oid, true)::text \
                   FROM pg_catalog.pg_constraint c \
                   JOIN pg_catalog.pg_class tc ON tc.oid = c.conrelid \
                   JOIN pg_catalog.pg_namespace ns ON ns.oid = tc.relnamespace \
                   WHERE ns.nspname = $1 AND tc.relname = $2 \
                     AND c.contype IN ('p', 'u', 'f', 'c') \
                   ORDER BY c.conname ASC"
                  (schema, tname)
              in
              match cols_res, idxs_res, cons_res with
              | Error err, _, _ | _, Error err, _ | _, _, Error err ->
                  Error (Connection_failed (Caqti_error.show err))
              | Ok cols_raw, Ok idxs_raw, Ok cons_raw ->
                  let columns =
                    List.map
                      (fun (name, udt_name, is_nullable, dflt) ->
                        {
                          name;
                          data_type = String.lowercase_ascii udt_name;
                          nullable = String.equal is_nullable "YES";
                          default_expr =
                            Option.map (normalize_pg_expr ~schema) dflt;
                        })
                      cols_raw
                    |> List.sort (fun (a : col_info) (b : col_info) ->
                         String.compare a.name b.name)
                  in
                  let indexes =
                    List.map
                      (fun (name, is_unique, def) ->
                        {
                          name;
                          is_unique;
                          definition = normalize_pg_expr ~schema def;
                        })
                      idxs_raw
                    |> List.sort (fun (a : index_info) (b : index_info) ->
                         String.compare a.name b.name)
                  in
                  let foreign_keys =
                    cons_raw
                    |> List.filter_map (fun (name, ctype, def) ->
                         if ctype = "f" then
                           Some
                             ({
                                name;
                                definition = normalize_pg_expr ~schema def;
                              }
                               : fk_info)
                         else
                           None)
                    |> List.sort (fun (a : fk_info) (b : fk_info) ->
                         String.compare a.name b.name)
                  in
                  let checks =
                    cons_raw
                    |> List.filter_map (fun (name, ctype, def) ->
                         if ctype = "c" then
                           Some
                             {
                               name;
                               definition = normalize_pg_expr ~schema def;
                             }
                         else
                           None)
                    |> List.sort (fun (a : check_info) (b : check_info) ->
                         String.compare a.name b.name)
                  in
                  let ti =
                    { name = tname; columns; indexes; foreign_keys; checks }
                  in
                  build_tables (ti :: acc) rest)
        in
        build_tables [] table_names

  let extract_sqlite_checks create_sql =
    (* Extract all CHECK (...) expressions from CREATE TABLE DDL. *)
    let len = String.length create_sql in
    let upper = String.uppercase_ascii create_sql in
    let checks = ref [] in
    let i = ref 0 in
    let in_sq = ref false in
    let in_dq = ref false in
    while !i < len do
      let c = create_sql.[!i] in
      if !in_sq then (
        if c = '\'' then (
          if !i + 1 < len && create_sql.[!i + 1] = '\'' then
            i := !i + 2
          else (
            in_sq := false;
            incr i))
        else
          incr i)
      else if !in_dq then (
        if c = '"' then in_dq := false;
        incr i)
      else if c = '\'' then (
        in_sq := true;
        incr i)
      else if c = '"' then (
        in_dq := true;
        incr i)
      else if
        !i + 5 <= len
        && String.sub upper !i 5 = "CHECK"
        && (!i = 0 || not (is_tag_char create_sql.[!i - 1]))
        && (!i + 5 = len || not (is_tag_char create_sql.[!i + 5]))
      then (
        let j = ref (!i + 5) in
        while !j < len && is_whitespace create_sql.[!j] do
          incr j
        done;
        if !j < len && create_sql.[!j] = '(' then (
          let start_p = !j in
          let depth = ref 1 in
          incr j;
          let s_in_sq = ref false in
          while !j < len && !depth > 0 do
            let ch = create_sql.[!j] in
            if !s_in_sq then (
              if ch = '\'' then (
                if !j + 1 < len && create_sql.[!j + 1] = '\'' then
                  j := !j + 2
                else (
                  s_in_sq := false;
                  incr j))
              else
                incr j)
            else if ch = '\'' then (
              s_in_sq := true;
              incr j)
            else if ch = '(' then (
              incr depth;
              incr j)
            else if ch = ')' then (
              decr depth;
              incr j)
            else
              incr j
          done;
          let expr =
            String.sub create_sql start_p (!j - start_p) |> normalize_whitespace
          in
          checks := expr :: !checks;
          i := !j)
        else
          i := !i + 5)
      else
        incr i
    done;
    List.sort String.compare !checks
    |> List.mapi (fun idx expr ->
         { name = Printf.sprintf "check_%d" (idx + 1); definition = expr })

  let quote_sqlite_ident ident =
    "\"" ^ replace_all ~needle:"\"" ~replacement:"\"\"" ident ^ "\""

  let inspect_sqlite (module C : Caqti_eio.CONNECTION) =
    let tables_res =
      collect_oneshot (module C) Caqti_type.unit
        Caqti_type.(t2 string (option string))
        "SELECT name, sql FROM sqlite_master \
         WHERE type = 'table' AND name NOT LIKE 'sqlite_%' AND name <> 'schema_migrations' \
         ORDER BY name ASC"
        ()
    in
    match tables_res with
    | Error err -> Error (Connection_failed (Caqti_error.show err))
    | Ok tables_raw ->
        let rec build_tables acc = function
          | [] -> Ok { tables = List.rev acc }
          | (tname, create_sql_opt) :: rest -> (
              let qt = quote_sqlite_ident tname in
              let cols_res =
                collect_oneshot (module C) Caqti_type.unit
                  Caqti_type.(t6 int string string int (option string) int)
                  ("PRAGMA table_info(" ^ qt ^ ")")
                  ()
              in
              let idx_list_res =
                collect_oneshot (module C) Caqti_type.unit
                  Caqti_type.(t5 int string int string int)
                  ("PRAGMA index_list(" ^ qt ^ ")")
                  ()
              in
              let fk_list_res =
                collect_oneshot (module C) Caqti_type.unit
                  Caqti_type.(t8 int int string string string string string string)
                  ("PRAGMA foreign_key_list(" ^ qt ^ ")")
                  ()
              in
              match cols_res, idx_list_res, fk_list_res with
              | Error err, _, _ | _, Error err, _ | _, _, Error err ->
                  Error (Connection_failed (Caqti_error.show err))
              | Ok cols_raw, Ok idx_list_raw, Ok fk_list_raw ->
                  let columns =
                    List.map
                      (fun (_cid, name, ctype, notnull, dflt, pk) ->
                        let dtype =
                          let u = String.uppercase_ascii (String.trim ctype) in
                          if pk > 0 then u ^ " PK#" ^ string_of_int pk else u
                        in
                        {
                          name;
                          data_type = dtype;
                          nullable = notnull = 0 && pk = 0;
                          default_expr = Option.map normalize_whitespace dflt;
                        })
                      cols_raw
                    |> List.sort (fun (a : col_info) (b : col_info) ->
                         String.compare a.name b.name)
                  in
                  let rec build_indexes idx_acc = function
                    | [] ->
                        Ok
                          (List.sort
                             (fun (a : index_info) (b : index_info) ->
                               String.compare a.name b.name)
                             idx_acc)
                    | (_seq, iname, is_uniq, origin, is_partial) :: irest -> (
                        let qi = quote_sqlite_ident iname in
                        let xinfo_res =
                          collect_oneshot (module C) Caqti_type.unit
                            Caqti_type.(t6 int int (option string) int string int)
                            ("PRAGMA index_xinfo(" ^ qi ^ ")")
                            ()
                        in
                        match xinfo_res with
                        | Error err ->
                            Error (Connection_failed (Caqti_error.show err))
                        | Ok xcols ->
                            let key_cols =
                              xcols
                              |> List.filter_map
                                   (fun
                                     (_seqno, _cid, cname_opt, desc, _coll, key)
                                   ->
                                     if key <> 0 then
                                       let cn =
                                         Option.value cname_opt ~default:"<expr>"
                                       in
                                       Some
                                         (if desc <> 0 then cn ^ " DESC" else cn)
                                     else
                                       None)
                            in
                            let cols_str = String.concat ", " key_cols in
                            let canonical_name =
                              if origin = "c" then
                                iname
                              else
                                Printf.sprintf "auto:%s:(%s)" origin cols_str
                            in
                            let def =
                              Printf.sprintf "unique=%b partial=%b cols=(%s)"
                                (is_uniq <> 0) (is_partial <> 0) cols_str
                            in
                            build_indexes
                              ({
                                 name = canonical_name;
                                 is_unique = is_uniq <> 0;
                                 definition = def;
                               }
                              :: idx_acc)
                              irest)
                  in
                  (match build_indexes [] idx_list_raw with
                   | Error _ as e -> e
                   | Ok indexes ->
                       let fk_groups :
                           (int, (int * string * string * string * string * string) list)
                           Hashtbl.t =
                         Hashtbl.create 4
                       in
                       List.iter
                         (fun (id, seq, ref_tbl, from_c, to_c, on_upd, on_del, _) ->
                           let cur =
                             Option.value (Hashtbl.find_opt fk_groups id)
                               ~default:[]
                           in
                           Hashtbl.replace fk_groups id
                             ((seq, ref_tbl, from_c, to_c, on_upd, on_del) :: cur))
                         fk_list_raw;
                       let foreign_keys =
                         Hashtbl.fold
                           (fun _ items acc ->
                             let sorted =
                               List.sort
                                 (fun (s1, _, _, _, _, _) (s2, _, _, _, _, _) ->
                                   Int.compare s1 s2)
                                 items
                             in
                             match sorted with
                             | [] -> acc
                             | (_, ref_tbl, _, _, on_upd, on_del) :: _ ->
                                 let from_cols =
                                   List.map (fun (_, _, f, _, _, _) -> f) sorted
                                   |> String.concat ", "
                                 in
                                 let to_cols =
                                   List.map (fun (_, _, _, t, _, _) -> t) sorted
                                   |> String.concat ", "
                                 in
                                 let name =
                                   Printf.sprintf "fk_%s_%s" from_cols ref_tbl
                                 in
                                 let definition =
                                   Printf.sprintf
                                     "FOREIGN KEY (%s) REFERENCES %s(%s) ON UPDATE %s ON DELETE %s"
                                     from_cols ref_tbl to_cols on_upd on_del
                                 in
                                 ({ name; definition } : fk_info) :: acc)
                           fk_groups []
                         |> List.sort (fun (a : fk_info) (b : fk_info) ->
                              String.compare a.name b.name)
                       in
                       let checks =
                         extract_sqlite_checks
                           (Option.value create_sql_opt ~default:"")
                       in
                       let ti =
                         { name = tname; columns; indexes; foreign_keys; checks }
                       in
                       build_tables (ti :: acc) rest))
        in
        build_tables [] tables_raw

  let to_yojson (snap : t) : Yojson.Safe.t =
    `Assoc
      [
        ( "tables",
          `List
            (List.map
               (fun (tbl : table_info) ->
                 `Assoc
                   [
                     ( "checks",
                       `List
                         (List.map
                            (fun (c : check_info) ->
                              `Assoc
                                [
                                  "definition", `String c.definition;
                                  "name", `String c.name;
                                ])
                            tbl.checks) );
                     ( "columns",
                       `List
                         (List.map
                            (fun (c : col_info) ->
                              `Assoc
                                [
                                  "dataType", `String c.data_type;
                                  ( "default",
                                    match c.default_expr with
                                    | None -> `Null
                                    | Some s -> `String s );
                                  "name", `String c.name;
                                  "nullable", `Bool c.nullable;
                                ])
                            tbl.columns) );
                     ( "foreignKeys",
                       `List
                         (List.map
                            (fun (fk : fk_info) ->
                              `Assoc
                                [
                                  "definition", `String fk.definition;
                                  "name", `String fk.name;
                                ])
                            tbl.foreign_keys) );
                     ( "indexes",
                       `List
                         (List.map
                            (fun (idx : index_info) ->
                              `Assoc
                                [
                                  "definition", `String idx.definition;
                                  "name", `String idx.name;
                                  "unique", `Bool idx.is_unique;
                                ])
                            tbl.indexes) );
                     "name", `String tbl.name;
                   ])
               snap.tables) );
      ]

  let fingerprint snap =
    let canonical = Yojson.Safe.to_string (to_yojson snap) in
    Digestif.SHA256.(digest_string canonical |> to_hex)

  let diff_named_list ~kind ~table_name ~name_of ~desc_of ~equal live expected =
    let live_map = Hashtbl.create 16 in
    List.iter (fun x -> Hashtbl.replace live_map (name_of x) x) live;
    let exp_map = Hashtbl.create 16 in
    List.iter (fun x -> Hashtbl.replace exp_map (name_of x) x) expected;
    let diffs = ref [] in
    List.iter
      (fun lx ->
        let n = name_of lx in
        match Hashtbl.find_opt exp_map n with
        | None ->
            diffs :=
              {
                object_kind = kind;
                table_name;
                object_name = n;
                detail =
                  "present in live database, absent from fresh migration reference";
              }
              :: !diffs
        | Some ex ->
            if not (equal lx ex) then
              diffs :=
                {
                  object_kind = kind;
                  table_name;
                  object_name = n;
                  detail =
                    Printf.sprintf "live=%s; expected=%s" (desc_of lx)
                      (desc_of ex);
                }
                :: !diffs)
      live;
    List.iter
      (fun ex ->
        let n = name_of ex in
        if not (Hashtbl.mem live_map n) then
          diffs :=
            {
              object_kind = kind;
              table_name;
              object_name = n;
              detail =
                "missing from live database, present in fresh migration reference";
            }
            :: !diffs)
      expected;
    List.rev !diffs

  let diff ~live ~expected =
    let live_tbls = Hashtbl.create 16 in
    List.iter (fun (t : table_info) -> Hashtbl.replace live_tbls t.name t) live.tables;
    let exp_tbls = Hashtbl.create 16 in
    List.iter (fun (t : table_info) -> Hashtbl.replace exp_tbls t.name t) expected.tables;
    let acc = ref [] in
    List.iter
      (fun (lt : table_info) ->
        match Hashtbl.find_opt exp_tbls lt.name with
        | None ->
            acc :=
              {
                object_kind = Table;
                table_name = lt.name;
                object_name = lt.name;
                detail =
                  "present in live database, absent from fresh migration reference";
              }
              :: !acc
        | Some et ->
            let col_diffs =
              diff_named_list ~kind:Column ~table_name:lt.name
                ~name_of:(fun (c : col_info) -> c.name)
                ~desc_of:(fun c ->
                  Printf.sprintf "%s nullable=%b default=%s" c.data_type
                    c.nullable
                    (Option.value c.default_expr ~default:"NULL"))
                ~equal:( = ) lt.columns et.columns
            in
            let idx_diffs =
              diff_named_list ~kind:Index ~table_name:lt.name
                ~name_of:(fun (i : index_info) -> i.name)
                ~desc_of:(fun i -> i.definition)
                ~equal:( = ) lt.indexes et.indexes
            in
            let fk_diffs =
              diff_named_list ~kind:Foreign_key ~table_name:lt.name
                ~name_of:(fun (f : fk_info) -> f.name)
                ~desc_of:(fun f -> f.definition)
                ~equal:( = ) lt.foreign_keys et.foreign_keys
            in
            let chk_diffs =
              diff_named_list ~kind:Check_constraint ~table_name:lt.name
                ~name_of:(fun (c : check_info) -> c.name)
                ~desc_of:(fun c -> c.definition)
                ~equal:( = ) lt.checks et.checks
            in
            acc := List.rev_append (col_diffs @ idx_diffs @ fk_diffs @ chk_diffs) !acc)
      live.tables;
    List.iter
      (fun (et : table_info) ->
        if not (Hashtbl.mem live_tbls et.name) then
          acc :=
            {
              object_kind = Table;
              table_name = et.name;
              object_name = et.name;
              detail =
                "missing from live database, present in fresh migration reference";
            }
            :: !acc)
      expected.tables;
    List.rev !acc
end

let ref_counter = Atomic.make 0

let next_ref_suffix () =
  let n = Atomic.fetch_and_add ref_counter 1 in
  let t = int_of_float (Unix.gettimeofday () *. 1000.0) land 0xffff in
  Printf.sprintf "%04x%04x%02x" (Unix.getpid () land 0xffff) t (n land 0xff)

let inspect_catalog_fingerprint ~sw ~env ~database_url =
  match dialect_of_database_url database_url with
  | Error _ as e -> e
  | Ok dialect ->
      with_connection ~sw ~env database_url (fun conn ->
        match dialect with
        | Postgres -> (
            match
              find_oneshot conn Caqti_type.unit Caqti_type.string
                "SELECT current_schema()::text" ()
            with
            | Error err -> Error (Connection_failed (Caqti_error.show err))
            | Ok schema -> (
                match Schema_snapshot.inspect_postgres conn ~schema with
                | Error _ as e -> e
                | Ok snap -> Ok (Schema_snapshot.fingerprint snap)))
        | Sqlite -> (
            match configure_sqlite_conn conn ~busy_ms:5000 with
            | Error msg -> Error (Connection_failed msg)
            | Ok () -> (
                match Schema_snapshot.inspect_sqlite conn with
                | Error _ as e -> e
                | Ok snap -> Ok (Schema_snapshot.fingerprint snap))))

let check_drift_with_migrations ~sw ~env ~database_url ~config ~migrations =
  match dialect_of_database_url database_url with
  | Error _ as e -> e
  | Ok dialect ->
      let clock = env#clock in
      with_connection ~sw ~env database_url (fun live_conn ->
        let init_res =
          match dialect with
          | Postgres -> Ok ()
          | Sqlite -> (
              match
                configure_sqlite_conn live_conn ~busy_ms:config.lock_timeout_ms
              with
              | Ok () -> Ok ()
              | Error msg -> Error (Connection_failed msg))
        in
        match init_res with
        | Error _ as e -> e
        | Ok () -> (
            match ledger_exists ~dialect live_conn with
            | Error _ as e -> e
            | Ok exists -> (
                let ledger_res =
                  if exists then read_ledger_rows ~dialect live_conn else Ok []
                in
                match ledger_res with
                | Error _ as e -> e
                | Ok ledger -> (
                    match validate_ledger_against_files ~ledger ~files:migrations with
                    | Error _ as e -> e
                    | Ok () -> (
                        let file_map : (string, migration_file) Hashtbl.t =
                          Hashtbl.create 16
                        in
                        List.iter
                          (fun (mf : migration_file) ->
                            Hashtbl.replace file_map mf.version mf)
                          migrations;
                        let rec collect_applied acc = function
                          | [] -> Ok (List.rev acc)
                          | (row : ledger_row) :: rest -> (
                              match Hashtbl.find_opt file_map row.version with
                              | Some mf -> collect_applied (mf :: acc) rest
                              | None ->
                                  Error
                                    (Invalid_migration_dir
                                       (Printf.sprintf
                                          "Applied migration %s_%s is missing from migrations directory"
                                          row.version row.name)))
                        in
                        match collect_applied [] ledger with
                        | Error _ as e -> e
                        | Ok applied_migrations -> (
                            let live_snap_res =
                              match dialect with
                              | Postgres -> (
                                  match
                                    find_oneshot live_conn Caqti_type.unit
                                      Caqti_type.string
                                      "SELECT current_schema()::text" ()
                                  with
                                  | Error err ->
                                      Error
                                        (Connection_failed
                                           (Caqti_error.show err))
                                  | Ok schema ->
                                      Schema_snapshot.inspect_postgres live_conn
                                        ~schema)
                              | Sqlite -> Schema_snapshot.inspect_sqlite live_conn
                            in
                            match live_snap_res with
                            | Error _ as e -> e
                            | Ok live_snap -> (
                                let ref_snap_res =
                                  match dialect with
                                  | Postgres ->
                                      let ref_schema =
                                        "laravel_ml_drift_ref_"
                                        ^ next_ref_suffix ()
                                      in
                                      with_connection ~sw ~env database_url
                                        (fun ref_conn ->
                                          match
                                            exec_oneshot ref_conn
                                              ("CREATE SCHEMA " ^ ref_schema)
                                          with
                                          | Error err ->
                                              Error
                                                (Connection_failed
                                                   (Caqti_error.show err))
                                          | Ok () ->
                                              Fun.protect
                                                ~finally:(fun () ->
                                                  Eio.Cancel.protect (fun () ->
                                                    ignore
                                                      (exec_oneshot ref_conn
                                                         ("DROP SCHEMA IF EXISTS "
                                                        ^ ref_schema
                                                        ^ " CASCADE"))))
                                                (fun () ->
                                                  match
                                                    exec_oneshot ref_conn
                                                      ("SET search_path TO "
                                                     ^ ref_schema)
                                                  with
                                                  | Error err ->
                                                      Error
                                                        (Connection_failed
                                                           (Caqti_error.show err))
                                                  | Ok () -> (
                                                      let ref_cfg =
                                                        {
                                                          config with
                                                          advisory_lock_key =
                                                            Some
                                                              (derive_advisory_lock_key
                                                                 ~database_name:
                                                                   ref_schema);
                                                        }
                                                      in
                                                      match
                                                        run_up_on_conn ~clock
                                                          ~dialect:Postgres
                                                          ~database_url
                                                          ~config:ref_cfg
                                                          ~migrations:
                                                            applied_migrations
                                                          ref_conn
                                                      with
                                                      | Error _ as e -> e
                                                      | Ok _ ->
                                                          Schema_snapshot
                                                          .inspect_postgres
                                                            ref_conn
                                                            ~schema:ref_schema)))
                                  | Sqlite ->
                                      let tmp_path =
                                        Filename.concat
                                          (Filename.get_temp_dir_name ())
                                          ("laravel_ml_drift_ref_"
                                         ^ next_ref_suffix () ^ ".sqlite3")
                                      in
                                      let tmp_uri =
                                        Uri.of_string ("sqlite3://" ^ tmp_path)
                                      in
                                      Fun.protect
                                        ~finally:(fun () ->
                                          List.iter
                                            (fun p ->
                                              try Unix.unlink p with _ -> ())
                                            [
                                              tmp_path;
                                              tmp_path ^ "-wal";
                                              tmp_path ^ "-shm";
                                              tmp_path ^ ".migrate.lock";
                                            ])
                                        (fun () ->
                                          with_connection ~sw ~env tmp_uri
                                            (fun ref_conn ->
                                              match
                                                run_up_on_conn ~clock
                                                  ~dialect:Sqlite
                                                  ~database_url:tmp_uri
                                                  ~config
                                                  ~migrations:applied_migrations
                                                  ref_conn
                                              with
                                              | Error _ as e -> e
                                              | Ok _ ->
                                                  Schema_snapshot.inspect_sqlite
                                                    ref_conn))
                                in
                                match ref_snap_res with
                                | Error _ as e -> e
                                | Ok exp_snap ->
                                    let live_fingerprint =
                                      Schema_snapshot.fingerprint live_snap
                                    in
                                    let expected_fingerprint =
                                      Schema_snapshot.fingerprint exp_snap
                                    in
                                    let diffs =
                                      Schema_snapshot.diff ~live:live_snap
                                        ~expected:exp_snap
                                    in
                                    let matches =
                                      diffs = []
                                      && String.equal live_fingerprint
                                           expected_fingerprint
                                    in
                                    Ok
                                      {
                                        dialect;
                                        matches;
                                        live_fingerprint;
                                        expected_fingerprint;
                                        diffs;
                                      })))))))

let check_drift ~sw ~env ~database_url ~config =
  match dialect_of_database_url database_url with
  | Error _ as e -> e
  | Ok dialect -> (
      match discover ~dialect ~migrations_dir:config.migrations_dir with
      | Error _ as e -> e
      | Ok migrations ->
          check_drift_with_migrations ~sw ~env ~database_url ~config ~migrations)

(* -------------------------------------------------------------------------- *)
(* JSON serializers (schemaVersion: 1)                                        *)
(* -------------------------------------------------------------------------- *)

let status_entry_to_yojson (e : status_entry) : Yojson.Safe.t =
  let base =
    [
      "version", `String e.version;
      "name", `String e.name;
      ( "status",
        `String
          (match e.status with
           | Applied -> "applied"
           | Pending -> "pending"
           | Failed_nontx -> "failed_nontx"
           | Checksum_mismatch _ -> "checksum_mismatch"
           | Missing_file -> "missing_file") );
      ( "txMode",
        match e.tx_mode with
        | None -> `Null
        | Some m -> `String (tx_mode_to_string m) );
      ( "appliedAt",
        match e.applied_at with
        | None -> `Null
        | Some ts -> `String ts );
      "checksumSha256", `String e.checksum_sha256;
    ]
  in
  let extra =
    match e.status with
    | Checksum_mismatch { recorded; current } ->
        [
          "recordedChecksumSha256", `String recorded;
          "currentChecksumSha256", `String current;
        ]
    | _ -> []
  in
  `Assoc (base @ extra)

let status_to_yojson ~dialect entries =
  `Assoc
    [
      "schemaVersion", `Int 1;
      "command", `String "status";
      "dialect", `String (dialect_to_string dialect);
      "migrations", `List (List.map status_entry_to_yojson entries);
    ]

let apply_summary_to_yojson (s : apply_summary) : Yojson.Safe.t =
  `Assoc
    [
      "schemaVersion", `Int 1;
      "command", `String "up";
      "dialect", `String (dialect_to_string s.dialect);
      ( "appliedVersions",
        `List (List.map (fun v -> `String v) s.applied_versions) );
      "appliedCount", `Int (List.length s.applied_versions);
      "alreadyAppliedCount", `Int s.already_applied_count;
      "elapsedMs", `Int s.elapsed_ms;
    ]

let drift_diff_to_yojson (d : drift_diff) : Yojson.Safe.t =
  `Assoc
    [
      "objectKind", `String (drift_kind_to_string d.object_kind);
      "tableName", `String d.table_name;
      "objectName", `String d.object_name;
      "detail", `String d.detail;
    ]

let drift_report_to_yojson (r : drift_report) : Yojson.Safe.t =
  `Assoc
    [
      "schemaVersion", `Int 1;
      "command", `String "check-drift";
      "dialect", `String (dialect_to_string r.dialect);
      "matches", `Bool r.matches;
      "liveFingerprint", `String r.live_fingerprint;
      "expectedFingerprint", `String r.expected_fingerprint;
      "diffs", `List (List.map drift_diff_to_yojson r.diffs);
    ]
