let pg_advisory_lock_class_id : int32 = 1819436652l

type migration_file = {
  version : string;
  name : string;
  path : string;
  dialect_override : Camavel_db.Dialect.t option;
  tx_mode : Splitter.tx_mode;
  sql : string;
  checksum_sha256 : string;
}

type applied_item = {
  version : string;
  name : string;
  tx_mode : Splitter.tx_mode;
  execution_ms : int;
  checksum_sha256 : string;
}

type apply_summary = {
  dialect : Camavel_db.Dialect.t;
  applied : applied_item list;
  already_applied_count : int;
  elapsed_ms : int;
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
  path : string option;
  dialect_override : Camavel_db.Dialect.t option;
  status : entry_status;
  tx_mode : Splitter.tx_mode option;
  execution_ms : int option;
  applied_at : string option;
  checksum_sha256 : string;
}

type resolution_action = Mark_applied | Delete_record

type error =
  | Invalid_database_url of string
  | Invalid_migration_dir of string
  | Connection_failed of string
  | Lock_timeout of {
      dialect : Camavel_db.Dialect.t;
      class_id : int32 option;
      obj_id : int32 option;
      schema : string option;
      timeout_ms : int;
    }
  | Checksum_mismatch of {
      version : string;
      name : string;
      expected : string;
      actual : string;
    }
  | Missing_applied_file of {
      version : string;
      name : string;
      recorded_checksum : string;
    }
  | Blocked_by_failed_nontx of {
      version : string;
      name : string;
      applied_at : string;
      recovery_commands : string list;
    }
  | Sql_execution_failed of {
      version : string;
      name : string;
      statement_index : int;
      tx_mode : Splitter.tx_mode;
      state_recorded : Ledger.state option;
      recovery_commands : string list;
      message : string;
    }
  | Resolution_failed of { version : string; message : string }

type config = {
  migrations_dir : string;
  lock_timeout_ms : int;
  target_schema : string option;
  advisory_lock_obj_id : int32 option;
}

let default_config =
  {
    migrations_dir = "database/migrations";
    lock_timeout_ms = 15_000;
    target_schema = None;
    advisory_lock_obj_id = None;
  }

let redact_uri uri = Camavel_db.Database_url.redact_raw (Uri.to_string uri)

let scrub_secrets ~database_url msg =
  let raw_uri = Uri.to_string database_url in
  let redacted_uri = redact_uri database_url in
  let replace_all ~needle ~replacement haystack =
    let hlen = String.length haystack in
    let nlen = String.length needle in
    if nlen = 0 || nlen > hlen then haystack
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
  in
  let msg = replace_all ~needle:raw_uri ~replacement:redacted_uri msg in
  let msg =
    match Uri.password database_url with
    | Some pw when String.length pw > 0 ->
        replace_all ~needle:pw ~replacement:"<REDACTED>" msg
    | _ -> msg
  in
  Camavel_db.Database_url.redact_raw msg

let dialect_of_uri uri =
  match Camavel_db.Dialect.of_uri uri with
  | Ok d -> Ok d
  | Error msg ->
      Error
        (Invalid_database_url (Printf.sprintf "%s (%s)" msg (redact_uri uri)))

let normalize_uri_for_driver uri =
  match Uri.scheme uri with
  | Some s when String.lowercase_ascii s = "sqlite" ->
      Uri.with_scheme uri (Some "sqlite3")
  | _ -> uri

let recovery_commands_for ~version =
  [
    Printf.sprintf "camavel migrate --resolve-failed-nontx %s --mark-applied"
      version;
    Printf.sprintf "camavel migrate --resolve-failed-nontx %s --delete-record"
      version;
  ]

let compare_versions a b =
  let c = Int.compare (String.length a) (String.length b) in
  if c <> 0 then c else String.compare a b

let is_ascii_digit c = c >= '0' && c <= '9'
let is_lower c = c >= 'a' && c <= 'z'
let is_slug_char c = is_lower c || is_ascii_digit c || c = '_'

let ends_with ~suffix s =
  let sl = String.length s in
  let sufl = String.length suffix in
  sl >= sufl && String.sub s (sl - sufl) sufl = suffix

let strip_suffix ~suffix s =
  String.sub s 0 (String.length s - String.length suffix)

type parsed_filename = {
  version : string;
  slug : string;
  override : Camavel_db.Dialect.t option;
}

let parse_migration_filename fname =
  let stem_and_override =
    if ends_with ~suffix:".postgres.sql" fname then
      Some
        ( strip_suffix ~suffix:".postgres.sql" fname,
          Some Camavel_db.Dialect.Postgres )
    else if ends_with ~suffix:".sqlite.sql" fname then
      Some
        ( strip_suffix ~suffix:".sqlite.sql" fname,
          Some Camavel_db.Dialect.Sqlite )
    else if ends_with ~suffix:".sql" fname then
      Some (strip_suffix ~suffix:".sql" fname, None)
    else None
  in
  match stem_and_override with
  | None -> None
  | Some (stem, override) -> (
      match String.index_opt stem '_' with
      | None -> None
      | Some idx ->
          if idx <> 4 && idx <> 14 then None
          else
            let version = String.sub stem 0 idx in
            let slug =
              String.sub stem (idx + 1) (String.length stem - idx - 1)
            in
            let digits_ok =
              let ok = ref true in
              for i = 0 to idx - 1 do
                if not (is_ascii_digit version.[i]) then ok := false
              done;
              !ok
            in
            let slug_ok =
              String.length slug > 0
              && is_lower slug.[0]
              &&
              let ok = ref true in
              for i = 0 to String.length slug - 1 do
                if not (is_slug_char slug.[i]) then ok := false
              done;
              !ok
            in
            if digits_ok && slug_ok then Some { version; slug; override }
            else None)

let read_file_contents path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

type version_group = {
  version : string;
  slug : string;
  mutable base_path : string option;
  mutable postgres_path : string option;
  mutable sqlite_path : string option;
}

let discover ~dialect ~migrations_dir =
  if not (Sys.file_exists migrations_dir && Sys.is_directory migrations_dir)
  then
    Error
      (Invalid_migration_dir
         (Printf.sprintf "Migrations directory %S does not exist."
            migrations_dir))
  else
    let entries = Sys.readdir migrations_dir |> Array.to_list in
    let groups : (string, version_group) Hashtbl.t = Hashtbl.create 16 in
    let rec ingest = function
      | [] -> Ok ()
      | entry :: rest -> (
          if String.length entry > 0 && entry.[0] = '.' then ingest rest
          else
            let full_path = Filename.concat migrations_dir entry in
            if Sys.is_directory full_path then
              Error
                (Invalid_migration_dir
                   (Printf.sprintf
                      "Unexpected subdirectory %S inside migrations directory \
                       %S."
                      entry migrations_dir))
            else
              match parse_migration_filename entry with
              | None ->
                  Error
                    (Invalid_migration_dir
                       (Printf.sprintf
                          "Invalid migration filename %S (expected \
                           NNNN_slug.sql or YYYYMMDDHHMMSS_slug.sql with \
                           optional .postgres.sql or .sqlite.sql override)."
                          entry))
              | Some { version; slug; override } -> (
                  let group_res =
                    match Hashtbl.find_opt groups version with
                    | None ->
                        let g =
                          {
                            version;
                            slug;
                            base_path = None;
                            postgres_path = None;
                            sqlite_path = None;
                          }
                        in
                        Hashtbl.replace groups version g;
                        Ok g
                    | Some g ->
                        if not (String.equal g.slug slug) then
                          Error
                            (Invalid_migration_dir
                               (Printf.sprintf
                                  "Duplicate migration version %s with \
                                   conflicting names (%S vs %S)."
                                  version g.slug slug))
                        else Ok g
                  in
                  match group_res with
                  | Error _ as e -> e
                  | Ok g -> (
                      match override with
                      | None ->
                          g.base_path <- Some full_path;
                          ingest rest
                      | Some Camavel_db.Dialect.Postgres ->
                          g.postgres_path <- Some full_path;
                          ingest rest
                      | Some Camavel_db.Dialect.Sqlite ->
                          g.sqlite_path <- Some full_path;
                          ingest rest)))
    in
    match ingest entries with
    | Error _ as e -> e
    | Ok () ->
        let sorted_groups =
          Hashtbl.fold (fun _ g acc -> g :: acc) groups []
          |> List.sort (fun a b -> compare_versions a.version b.version)
        in
        let rec build acc = function
          | [] -> Ok (List.rev acc)
          | g :: rest -> (
              match g.base_path with
              | None ->
                  Error
                    (Invalid_migration_dir
                       (Printf.sprintf
                          "Orphaned dialect override for migration %s_%s: \
                           missing base file %s_%s.sql."
                          g.version g.slug g.version g.slug))
              | Some base_p -> (
                  let selected_path, dialect_override =
                    match dialect with
                    | Camavel_db.Dialect.Postgres -> (
                        match g.postgres_path with
                        | Some p -> (p, Some Camavel_db.Dialect.Postgres)
                        | None -> (base_p, None))
                    | Camavel_db.Dialect.Sqlite -> (
                        match g.sqlite_path with
                        | Some p -> (p, Some Camavel_db.Dialect.Sqlite)
                        | None -> (base_p, None))
                  in
                  let raw =
                    try Ok (read_file_contents selected_path)
                    with Sys_error msg -> Error (Invalid_migration_dir msg)
                  in
                  match raw with
                  | Error _ as e -> e
                  | Ok raw_sql -> (
                      let sql = Splitter.normalize_newlines raw_sql in
                      match
                        Splitter.parse_directives ~path:selected_path sql
                      with
                      | Error msg -> Error (Invalid_migration_dir msg)
                      | Ok tx_mode ->
                          let checksum_sha256 = Splitter.checksum_sha256 sql in
                          let mf =
                            {
                              version = g.version;
                              name = g.slug;
                              path = selected_path;
                              dialect_override;
                              tx_mode;
                              sql;
                              checksum_sha256;
                            }
                          in
                          build (mf :: acc) rest)))
        in
        build [] sorted_groups

let pretend ~dialect ~migrations_dir =
  match discover ~dialect ~migrations_dir with
  | Error _ as e -> e
  | Ok files ->
      Ok (List.map (fun mf -> (mf, Splitter.split_statements mf.sql)) files)

(* -------------------------------------------------------------------------- *)
(* Connection helpers and lock coordination                                   *)
(* -------------------------------------------------------------------------- *)

let exec_oneshot (conn : Caqti_eio.connection) sql =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let req =
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit) ~oneshot:true sql
  in
  C.exec req ()

let find_oneshot (conn : Caqti_eio.connection) pt rt sql arg =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let req = Caqti_request.Infix.(pt ->! rt) ~oneshot:true sql in
  C.find req arg

let disconnect_safe ~clock (conn_ref : Caqti_eio.connection option ref) =
  match !conn_ref with
  | None -> false
  | Some conn ->
      conn_ref := None;
      let (module C : Caqti_eio.CONNECTION) = conn in
      let needs_gc = ref false in
      Eio.Cancel.protect (fun () ->
          try
            match
              Eio.Time.with_timeout clock 2.0 (fun () ->
                  C.disconnect ();
                  Ok ())
            with
            | Ok () -> ()
            | Error `Timeout -> needs_gc := true
          with
          | Failure _ -> needs_gc := true
          | _ -> ());
      !needs_gc

let with_connection ~sw ~env ~database_url f =
  let driver_uri = normalize_uri_for_driver database_url in
  match Caqti_eio_unix.connect ~sw ~stdenv:env driver_uri with
  | Error err ->
      Error
        (Connection_failed (scrub_secrets ~database_url (Caqti_error.show err)))
  | Ok conn ->
      let conn_ref = ref (Some conn) in
      let run () =
        match !conn_ref with Some c -> f c | None -> assert false
      in
      Fun.protect
        ~finally:(fun () ->
          if disconnect_safe ~clock:env#clock conn_ref then Gc.full_major ())
        run

let quote_pg_ident ident =
  let buf = Buffer.create (String.length ident + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      if c = '"' then Buffer.add_string buf "\"\"" else Buffer.add_char buf c)
    ident;
  Buffer.add_char buf '"';
  Buffer.contents buf

let apply_pg_target_schema ~database_url conn target_schema =
  match target_schema with
  | None -> Ok ()
  | Some schema -> (
      let sql =
        Printf.sprintf "SET search_path TO %s" (quote_pg_ident schema)
      in
      match exec_oneshot conn sql with
      | Ok () -> Ok ()
      | Error err ->
          Error
            (Connection_failed
               (scrub_secrets ~database_url (Caqti_error.show err))))

let contains_substring_ci ~needle haystack =
  let h = String.lowercase_ascii haystack in
  let n = String.lowercase_ascii needle in
  let hlen = String.length h in
  let nlen = String.length n in
  if nlen = 0 then true
  else if nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub h i nlen = n then true
      else loop (i + 1)
    in
    loop 0

let is_sqlite_busy_error msg =
  contains_substring_ci ~needle:"database is locked" msg
  || contains_substring_ci ~needle:"sqlite_busy" msg
  || contains_substring_ci ~needle:"busy" msg

let configure_sqlite_conn_once (conn : Caqti_eio.connection) ~busy_ms =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let busy_req =
    Caqti_request.Infix.(Caqti_type.unit ->* Caqti_type.int)
      ~oneshot:true
      (Printf.sprintf "PRAGMA busy_timeout = %d" busy_ms)
  in
  match C.collect_list busy_req () with
  | Error err -> Error (Caqti_error.show err)
  | Ok _ -> (
      match exec_oneshot conn "PRAGMA foreign_keys = ON" with
      | Error err -> Error (Caqti_error.show err)
      | Ok () -> (
          let jm_req =
            Caqti_request.Infix.(Caqti_type.unit ->* Caqti_type.string)
              ~oneshot:true "PRAGMA journal_mode"
          in
          let wal_res =
            match C.collect_list jm_req () with
            | Ok (mode :: _)
              when String.lowercase_ascii mode = "wal"
                   || String.lowercase_ascii mode = "memory" ->
                Ok ()
            | _ -> (
                let set_wal =
                  Caqti_request.Infix.(Caqti_type.unit ->* Caqti_type.string)
                    ~oneshot:true "PRAGMA journal_mode = WAL"
                in
                match C.collect_list set_wal () with
                | Ok _ -> Ok ()
                | Error err -> Error (Caqti_error.show err))
          in
          match wal_res with
          | Error _ as e -> e
          | Ok () -> (
              match exec_oneshot conn "PRAGMA synchronous = NORMAL" with
              | Ok () -> Ok ()
              | Error err -> Error (Caqti_error.show err))))

let configure_sqlite_conn_with_retry ~clock ~database_url conn ~busy_ms
    ~timeout_ms =
  let deadline =
    Eio.Time.now clock +. (float_of_int (max 0 timeout_ms) /. 1000.0)
  in
  let rec loop backoff_s =
    match configure_sqlite_conn_once conn ~busy_ms with
    | Ok () -> Ok ()
    | Error msg ->
        if is_sqlite_busy_error msg then
          let rem = deadline -. Eio.Time.now clock in
          if rem <= 0.0 then
            Error
              (Lock_timeout
                 {
                   dialect = Camavel_db.Dialect.Sqlite;
                   class_id = None;
                   obj_id = None;
                   schema = None;
                   timeout_ms;
                 })
          else (
            Eio.Time.sleep clock (min backoff_s rem);
            loop (min 0.1 (backoff_s *. 2.0)))
        else Error (Connection_failed (scrub_secrets ~database_url msg))
  in
  loop 0.025

let with_sqlite_file_lock ~clock ~db_path ~timeout_ms f =
  if db_path = ":memory:" then f ()
  else
    let lock_path = db_path ^ ".migrate.lock" in
    let fd = Unix.openfile lock_path [ Unix.O_CREAT; Unix.O_RDWR ] 0o600 in
    let deadline =
      Eio.Time.now clock +. (float_of_int (max 0 timeout_ms) /. 1000.0)
    in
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
      if acquired then Ok ()
      else
        let rem = deadline -. Eio.Time.now clock in
        if rem <= 0.0 then
          Error
            (Lock_timeout
               {
                 dialect = Camavel_db.Dialect.Sqlite;
                 class_id = None;
                 obj_id = None;
                 schema = None;
                 timeout_ms;
               })
        else (
          Eio.Time.sleep clock (min backoff_s rem);
          acquire (min 0.1 (backoff_s *. 2.0)))
    in
    Fun.protect
      ~finally:(fun () ->
        Eio.Cancel.protect (fun () ->
            (try Unix.lockf fd Unix.F_ULOCK 0 with _ -> ());
            try Unix.close fd with _ -> ()))
      (fun () -> match acquire 0.025 with Error _ as e -> e | Ok () -> f ())

let sqlite_begin_immediate_with_retry ~clock ~database_url conn ~timeout_ms =
  let deadline =
    Eio.Time.now clock +. (float_of_int (max 0 timeout_ms) /. 1000.0)
  in
  let rec loop backoff_s =
    match exec_oneshot conn "BEGIN IMMEDIATE" with
    | Ok () -> Ok ()
    | Error err ->
        let msg = Caqti_error.show err in
        if is_sqlite_busy_error msg then
          let rem = deadline -. Eio.Time.now clock in
          if rem <= 0.0 then
            Error
              (Lock_timeout
                 {
                   dialect = Camavel_db.Dialect.Sqlite;
                   class_id = None;
                   obj_id = None;
                   schema = None;
                   timeout_ms;
                 })
          else (
            Eio.Time.sleep clock (min backoff_s rem);
            loop (min 0.1 (backoff_s *. 2.0)))
        else Error (Connection_failed (scrub_secrets ~database_url msg))
  in
  loop 0.025

let with_pg_advisory_lock ~clock ~database_url conn ~(config : config) f =
  let schema_res =
    match config.target_schema with
    | Some s -> Ok s
    | None -> (
        match
          find_oneshot conn Caqti_type.unit Caqti_type.string
            "SELECT COALESCE(current_schema(), 'public')::text" ()
        with
        | Ok s -> Ok s
        | Error err ->
            Error
              (Connection_failed
                 (scrub_secrets ~database_url (Caqti_error.show err))))
  in
  match schema_res with
  | Error _ as e -> e
  | Ok active_schema -> (
      let obj_id_res =
        match config.advisory_lock_obj_id with
        | Some id -> Ok id
        | None -> (
            match
              find_oneshot conn Caqti_type.string Caqti_type.int32
                "SELECT hashtext($1)::int4" active_schema
            with
            | Ok id -> Ok id
            | Error err ->
                Error
                  (Connection_failed
                     (scrub_secrets ~database_url (Caqti_error.show err))))
      in
      match obj_id_res with
      | Error _ as e -> e
      | Ok obj_id -> (
          let deadline =
            Eio.Time.now clock
            +. (float_of_int (max 0 config.lock_timeout_ms) /. 1000.0)
          in
          let try_lock () =
            find_oneshot conn
              Caqti_type.(t2 int32 int32)
              Caqti_type.bool "SELECT pg_try_advisory_lock($1, $2)"
              (pg_advisory_lock_class_id, obj_id)
          in
          let rec acquire backoff_s =
            match try_lock () with
            | Error err ->
                Error
                  (Connection_failed
                     (scrub_secrets ~database_url (Caqti_error.show err)))
            | Ok true -> Ok ()
            | Ok false ->
                let rem = deadline -. Eio.Time.now clock in
                if rem <= 0.0 then
                  Error
                    (Lock_timeout
                       {
                         dialect = Camavel_db.Dialect.Postgres;
                         class_id = Some pg_advisory_lock_class_id;
                         obj_id = Some obj_id;
                         schema = Some active_schema;
                         timeout_ms = config.lock_timeout_ms;
                       })
                else (
                  Eio.Time.sleep clock (min backoff_s rem);
                  acquire (min 0.1 (backoff_s *. 2.0)))
          in
          match acquire 0.025 with
          | Error _ as e -> e
          | Ok () ->
              Fun.protect
                ~finally:(fun () ->
                  Eio.Cancel.protect (fun () ->
                      ignore
                        (find_oneshot conn
                           Caqti_type.(t2 int32 int32)
                           Caqti_type.bool "SELECT pg_advisory_unlock($1, $2)"
                           (pg_advisory_lock_class_id, obj_id))))
                (fun () -> f ())))

let rollback_safe conn =
  Eio.Cancel.protect (fun () -> ignore (exec_oneshot conn "ROLLBACK"))

(* -------------------------------------------------------------------------- *)
(* Ledger validation, status, up, and resolve_failed_nontx                    *)
(* -------------------------------------------------------------------------- *)

let validate_ledger ~(ledger : Ledger.row list) ~(files : migration_file list) =
  let file_map : (string, migration_file) Hashtbl.t =
    Hashtbl.create (List.length files + 4)
  in
  List.iter
    (fun (mf : migration_file) -> Hashtbl.replace file_map mf.version mf)
    files;
  let applied_rows =
    List.filter (fun (r : Ledger.row) -> r.state = Ledger.Applied) ledger
  in
  let nontx_rows =
    List.filter (fun (r : Ledger.row) -> r.state = Ledger.Failed_nontx) ledger
  in
  let rec check_applied = function
    | [] -> Ok ()
    | (row : Ledger.row) :: rest -> (
        match Hashtbl.find_opt file_map row.version with
        | None ->
            Error
              (Missing_applied_file
                 {
                   version = row.version;
                   name = row.name;
                   recorded_checksum = row.checksum_sha256;
                 })
        | Some mf ->
            if not (String.equal mf.checksum_sha256 row.checksum_sha256) then
              Error
                (Checksum_mismatch
                   {
                     version = row.version;
                     name = row.name;
                     expected = row.checksum_sha256;
                     actual = mf.checksum_sha256;
                   })
            else check_applied rest)
  in
  match check_applied applied_rows with
  | Error _ as e -> e
  | Ok () -> (
      match nontx_rows with
      | [] -> Ok ()
      | row :: _ ->
          Error
            (Blocked_by_failed_nontx
               {
                 version = row.version;
                 name = row.name;
                 applied_at = row.applied_at;
                 recovery_commands = recovery_commands_for ~version:row.version;
               }))

let status ~sw ~env ~database_url ~config =
  match dialect_of_uri database_url with
  | Error _ as e -> e
  | Ok dialect -> (
      match discover ~dialect ~migrations_dir:config.migrations_dir with
      | Error _ as e -> e
      | Ok files ->
          with_connection ~sw ~env ~database_url (fun conn ->
              let init_res =
                match dialect with
                | Camavel_db.Dialect.Postgres ->
                    apply_pg_target_schema ~database_url conn
                      config.target_schema
                | Camavel_db.Dialect.Sqlite ->
                    let clock = env#clock in
                    let busy_ms = min 5000 (max 50 config.lock_timeout_ms) in
                    configure_sqlite_conn_with_retry ~clock ~database_url conn
                      ~busy_ms ~timeout_ms:config.lock_timeout_ms
              in
              match init_res with
              | Error _ as e -> e
              | Ok () -> (
                  match Ledger.exists ~dialect conn with
                  | Error msg ->
                      Error
                        (Connection_failed (scrub_secrets ~database_url msg))
                  | Ok has_ledger -> (
                      let ledger_res =
                        if has_ledger then
                          match Ledger.list_rows ~dialect conn with
                          | Ok rows -> Ok rows
                          | Error msg ->
                              Error
                                (Connection_failed
                                   (scrub_secrets ~database_url msg))
                        else Ok []
                      in
                      match ledger_res with
                      | Error _ as e -> e
                      | Ok ledger ->
                          let ledger_map : (string, Ledger.row) Hashtbl.t =
                            Hashtbl.create (List.length ledger + 4)
                          in
                          List.iter
                            (fun (r : Ledger.row) ->
                              Hashtbl.replace ledger_map r.version r)
                            ledger;
                          let file_map : (string, migration_file) Hashtbl.t =
                            Hashtbl.create (List.length files + 4)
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
                              (fun (r : Ledger.row) ->
                                Hashtbl.replace tbl r.version ())
                              ledger;
                            Hashtbl.fold (fun v () acc -> v :: acc) tbl []
                            |> List.sort compare_versions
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
                                      path = Some mf.path;
                                      dialect_override = mf.dialect_override;
                                      status = Pending;
                                      tx_mode = Some mf.tx_mode;
                                      execution_ms = None;
                                      applied_at = None;
                                      checksum_sha256 = mf.checksum_sha256;
                                    }
                                | Some mf, Some row ->
                                    let st =
                                      match row.state with
                                      | Ledger.Failed_nontx -> Failed_nontx
                                      | Ledger.Applied ->
                                          if
                                            String.equal mf.checksum_sha256
                                              row.checksum_sha256
                                          then Applied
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
                                      path = Some mf.path;
                                      dialect_override = mf.dialect_override;
                                      status = st;
                                      tx_mode = Some mf.tx_mode;
                                      execution_ms = Some row.execution_ms;
                                      applied_at = Some row.applied_at;
                                      checksum_sha256 = mf.checksum_sha256;
                                    }
                                | None, Some row ->
                                    {
                                      version;
                                      name = row.name;
                                      path = None;
                                      dialect_override = None;
                                      status =
                                        (match row.state with
                                        | Ledger.Failed_nontx -> Failed_nontx
                                        | Ledger.Applied -> Missing_file);
                                      tx_mode = None;
                                      execution_ms = Some row.execution_ms;
                                      applied_at = Some row.applied_at;
                                      checksum_sha256 = row.checksum_sha256;
                                    }
                                | None, None -> assert false)
                              versions
                          in
                          Ok (dialect, entries)))))

let begin_tx ~clock ~dialect ~database_url ~timeout_ms conn =
  match dialect with
  | Camavel_db.Dialect.Postgres -> (
      match exec_oneshot conn "BEGIN" with
      | Ok () -> Ok ()
      | Error err ->
          Error
            (Connection_failed
               (scrub_secrets ~database_url (Caqti_error.show err))))
  | Camavel_db.Dialect.Sqlite ->
      sqlite_begin_immediate_with_retry ~clock ~database_url conn ~timeout_ms

let run_statements ~database_url ~state_recorded ~recovery_commands conn
    ~(mf : migration_file) stmts =
  let rec loop idx = function
    | [] -> Ok ()
    | stmt :: rest -> (
        match exec_oneshot conn stmt with
        | Ok () -> loop (idx + 1) rest
        | Error err ->
            Error
              (Sql_execution_failed
                 {
                   version = mf.version;
                   name = mf.name;
                   statement_index = idx;
                   tx_mode = mf.tx_mode;
                   state_recorded;
                   recovery_commands;
                   message = scrub_secrets ~database_url (Caqti_error.show err);
                 }))
  in
  loop 1 stmts

let elapsed_ms_since t0 =
  max 0 (int_of_float (Float.round ((Unix.gettimeofday () -. t0) *. 1000.0)))

let sqlite_foreign_key_violations (conn : Caqti_eio.connection) =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let req =
    Caqti_request.Infix.(
      Caqti_type.unit ->* Caqti_type.(t4 string (option int64) string int))
      ~oneshot:true "PRAGMA foreign_key_check"
  in
  match C.collect_list req () with
  | Error err -> Error (Caqti_error.show err)
  | Ok [] -> Ok ()
  | Ok rows ->
      let pairs =
        List.map (fun (table, _, parent, _) -> table ^ " -> " ^ parent) rows
        |> List.sort_uniq String.compare
      in
      Error
        (Printf.sprintf
           "foreign_key_check found %d row(s) with a missing parent (%s); the \
            migration was rolled back"
           (List.length rows) (String.concat ", " pairs))

let apply_migration_file ~clock ~dialect ~database_url ~before_commit conn
    ~(config : config) (mf : migration_file) =
  let m_t0 = Unix.gettimeofday () in
  let stmts = Splitter.split_statements mf.sql in
  match mf.tx_mode with
  | Splitter.Transactional -> (
      match
        begin_tx ~clock ~dialect ~database_url
          ~timeout_ms:config.lock_timeout_ms conn
      with
      | Error _ as e -> e
      | Ok () -> (
          match
            run_statements ~database_url ~state_recorded:None
              ~recovery_commands:[] conn ~mf stmts
          with
          | Error _ as e ->
              rollback_safe conn;
              e
          | Ok () -> (
              let exec_ms = elapsed_ms_since m_t0 in
              match
                Result.bind (before_commit conn) (fun () ->
                    Ledger.insert_row conn ~version:mf.version ~name:mf.name
                      ~checksum_sha256:mf.checksum_sha256 ~state:Ledger.Applied
                      ~execution_ms:exec_ms)
              with
              | Error msg ->
                  rollback_safe conn;
                  Error
                    (Sql_execution_failed
                       {
                         version = mf.version;
                         name = mf.name;
                         statement_index = List.length stmts + 1;
                         tx_mode = Splitter.Transactional;
                         state_recorded = None;
                         recovery_commands = [];
                         message = scrub_secrets ~database_url msg;
                       })
              | Ok () -> (
                  match exec_oneshot conn "COMMIT" with
                  | Ok () ->
                      Ok
                        {
                          version = mf.version;
                          name = mf.name;
                          tx_mode = mf.tx_mode;
                          execution_ms = exec_ms;
                          checksum_sha256 = mf.checksum_sha256;
                        }
                  | Error err ->
                      rollback_safe conn;
                      Error
                        (Sql_execution_failed
                           {
                             version = mf.version;
                             name = mf.name;
                             statement_index = List.length stmts + 1;
                             tx_mode = Splitter.Transactional;
                             state_recorded = None;
                             recovery_commands = [];
                             message =
                               scrub_secrets ~database_url
                                 (Caqti_error.show err);
                           })))))
  | Splitter.Non_transactional -> (
      let rec_cmds = recovery_commands_for ~version:mf.version in
      match
        begin_tx ~clock ~dialect ~database_url
          ~timeout_ms:config.lock_timeout_ms conn
      with
      | Error _ as e -> e
      | Ok () -> (
          match
            Ledger.insert_row conn ~version:mf.version ~name:mf.name
              ~checksum_sha256:mf.checksum_sha256 ~state:Ledger.Failed_nontx
              ~execution_ms:0
          with
          | Error msg ->
              rollback_safe conn;
              Error
                (Sql_execution_failed
                   {
                     version = mf.version;
                     name = mf.name;
                     statement_index = 0;
                     tx_mode = Splitter.Non_transactional;
                     state_recorded = None;
                     recovery_commands = [];
                     message = scrub_secrets ~database_url msg;
                   })
          | Ok () -> (
              match exec_oneshot conn "COMMIT" with
              | Error err ->
                  rollback_safe conn;
                  Error
                    (Sql_execution_failed
                       {
                         version = mf.version;
                         name = mf.name;
                         statement_index = 0;
                         tx_mode = Splitter.Non_transactional;
                         state_recorded = None;
                         recovery_commands = [];
                         message =
                           scrub_secrets ~database_url (Caqti_error.show err);
                       })
              | Ok () -> (
                  match
                    run_statements ~database_url
                      ~state_recorded:(Some Ledger.Failed_nontx)
                      ~recovery_commands:rec_cmds conn ~mf stmts
                  with
                  | Error _ as e -> e
                  | Ok () -> (
                      let exec_ms = elapsed_ms_since m_t0 in
                      match
                        begin_tx ~clock ~dialect ~database_url
                          ~timeout_ms:config.lock_timeout_ms conn
                      with
                      | Error _ as e -> e
                      | Ok () -> (
                          match
                            Ledger.mark_applied ~dialect conn
                              ~version:mf.version ~execution_ms:exec_ms
                          with
                          | Error msg ->
                              rollback_safe conn;
                              Error
                                (Sql_execution_failed
                                   {
                                     version = mf.version;
                                     name = mf.name;
                                     statement_index = List.length stmts + 1;
                                     tx_mode = Splitter.Non_transactional;
                                     state_recorded = Some Ledger.Failed_nontx;
                                     recovery_commands = rec_cmds;
                                     message = scrub_secrets ~database_url msg;
                                   })
                          | Ok () -> (
                              match exec_oneshot conn "COMMIT" with
                              | Ok () ->
                                  Ok
                                    {
                                      version = mf.version;
                                      name = mf.name;
                                      tx_mode = mf.tx_mode;
                                      execution_ms = exec_ms;
                                      checksum_sha256 = mf.checksum_sha256;
                                    }
                              | Error err ->
                                  rollback_safe conn;
                                  Error
                                    (Sql_execution_failed
                                       {
                                         version = mf.version;
                                         name = mf.name;
                                         statement_index = List.length stmts + 1;
                                         tx_mode = Splitter.Non_transactional;
                                         state_recorded =
                                           Some Ledger.Failed_nontx;
                                         recovery_commands = rec_cmds;
                                         message =
                                           scrub_secrets ~database_url
                                             (Caqti_error.show err);
                                       }))))))))

let apply_one_migration ~clock ~dialect ~database_url conn ~config
    (mf : migration_file) =
  let rebuild =
    Camavel_db.Dialect.equal dialect Camavel_db.Dialect.Sqlite
    && Splitter.is_sqlite_rebuild mf.sql
  in
  if not rebuild then
    apply_migration_file ~clock ~dialect ~database_url
      ~before_commit:(fun _ -> Ok ())
      conn ~config mf
  else
    (* SQLite ignores this pragma inside a transaction. *)
    let set_foreign_keys state =
      exec_oneshot conn ("PRAGMA foreign_keys = " ^ state)
      |> Result.map_error (fun err ->
          Connection_failed (scrub_secrets ~database_url (Caqti_error.show err)))
    in
    match set_foreign_keys "OFF" with
    | Error _ as e -> e
    | Ok () -> (
        match
          apply_migration_file ~clock ~dialect ~database_url
            ~before_commit:sqlite_foreign_key_violations conn ~config mf
        with
        | result -> (
            match (set_foreign_keys "ON", result) with
            | (Error _ as e), Ok _ -> e
            | _, result -> result)
        | exception exn ->
            let bt = Printexc.get_raw_backtrace () in
            Eio.Cancel.protect (fun () -> ignore (set_foreign_keys "ON"));
            Printexc.raise_with_backtrace exn bt)

let with_exclusive_lock ~clock ~dialect ~database_url ~(config : config) conn f
    =
  match dialect with
  | Camavel_db.Dialect.Postgres -> (
      match apply_pg_target_schema ~database_url conn config.target_schema with
      | Error _ as e -> e
      | Ok () -> with_pg_advisory_lock ~clock ~database_url conn ~config f)
  | Camavel_db.Dialect.Sqlite ->
      let db_path =
        Camavel_db.Pool.Admin.sqlite_file_path_of_uri database_url
      in
      with_sqlite_file_lock ~clock ~db_path ~timeout_ms:config.lock_timeout_ms
        (fun () ->
          let step_busy = min 50 (max 10 config.lock_timeout_ms) in
          match
            configure_sqlite_conn_with_retry ~clock ~database_url conn
              ~busy_ms:step_busy ~timeout_ms:config.lock_timeout_ms
          with
          | Error _ as e -> e
          | Ok () -> f ())

let up_migrations ~sw ~env ~database_url ~config ~migrations =
  match dialect_of_uri database_url with
  | Error _ as e -> e
  | Ok dialect ->
      let clock = env#clock in
      let t0 = Unix.gettimeofday () in
      with_connection ~sw ~env ~database_url (fun conn ->
          with_exclusive_lock ~clock ~dialect ~database_url ~config conn
            (fun () ->
              let bootstrap_and_read () =
                match dialect with
                | Camavel_db.Dialect.Postgres -> (
                    match Ledger.ensure_table ~dialect conn with
                    | Error msg ->
                        Error
                          (Connection_failed (scrub_secrets ~database_url msg))
                    | Ok () -> (
                        match Ledger.list_rows ~dialect conn with
                        | Ok rows -> Ok rows
                        | Error msg ->
                            Error
                              (Connection_failed
                                 (scrub_secrets ~database_url msg))))
                | Camavel_db.Dialect.Sqlite -> (
                    match
                      sqlite_begin_immediate_with_retry ~clock ~database_url
                        conn ~timeout_ms:config.lock_timeout_ms
                    with
                    | Error _ as e -> e
                    | Ok () -> (
                        match Ledger.ensure_table ~dialect conn with
                        | Error msg ->
                            rollback_safe conn;
                            if is_sqlite_busy_error msg then
                              Error
                                (Lock_timeout
                                   {
                                     dialect = Camavel_db.Dialect.Sqlite;
                                     class_id = None;
                                     obj_id = None;
                                     schema = None;
                                     timeout_ms = config.lock_timeout_ms;
                                   })
                            else
                              Error
                                (Connection_failed
                                   (scrub_secrets ~database_url msg))
                        | Ok () -> (
                            match exec_oneshot conn "COMMIT" with
                            | Error err ->
                                rollback_safe conn;
                                Error
                                  (Connection_failed
                                     (scrub_secrets ~database_url
                                        (Caqti_error.show err)))
                            | Ok () -> (
                                match Ledger.list_rows ~dialect conn with
                                | Ok rows -> Ok rows
                                | Error msg ->
                                    Error
                                      (Connection_failed
                                         (scrub_secrets ~database_url msg))))))
              in
              match bootstrap_and_read () with
              | Error _ as e -> e
              | Ok ledger -> (
                  match validate_ledger ~ledger ~files:migrations with
                  | Error _ as e -> e
                  | Ok () ->
                      let applied_set =
                        Hashtbl.create (List.length ledger + 4)
                      in
                      List.iter
                        (fun (r : Ledger.row) ->
                          Hashtbl.replace applied_set r.version ())
                        ledger;
                      let pending =
                        List.filter
                          (fun (mf : migration_file) ->
                            not (Hashtbl.mem applied_set mf.version))
                          migrations
                      in
                      let rec apply_all acc = function
                        | [] ->
                            Ok
                              {
                                dialect;
                                applied = List.rev acc;
                                already_applied_count = List.length ledger;
                                elapsed_ms = elapsed_ms_since t0;
                              }
                        | mf :: rest -> (
                            match
                              apply_one_migration ~clock ~dialect ~database_url
                                conn ~config mf
                            with
                            | Error _ as e -> e
                            | Ok item -> apply_all (item :: acc) rest)
                      in
                      apply_all [] pending)))

let up ~sw ~env ~database_url ~config =
  match dialect_of_uri database_url with
  | Error _ as e -> e
  | Ok dialect -> (
      match discover ~dialect ~migrations_dir:config.migrations_dir with
      | Error _ as e -> e
      | Ok migrations ->
          up_migrations ~sw ~env ~database_url ~config ~migrations)

let resolve_failed_nontx ~sw ~env ~database_url ~config ~version ~action =
  match dialect_of_uri database_url with
  | Error _ as e -> e
  | Ok dialect ->
      let clock = env#clock in
      with_connection ~sw ~env ~database_url (fun conn ->
          with_exclusive_lock ~clock ~dialect ~database_url ~config conn
            (fun () ->
              let do_resolve () =
                match Ledger.exists ~dialect conn with
                | Error msg ->
                    Error (Connection_failed (scrub_secrets ~database_url msg))
                | Ok false ->
                    Error
                      (Resolution_failed
                         {
                           version;
                           message = "schema_migrations table does not exist.";
                         })
                | Ok true -> (
                    match Ledger.list_rows ~dialect conn with
                    | Error msg ->
                        Error
                          (Connection_failed (scrub_secrets ~database_url msg))
                    | Ok rows -> (
                        match
                          List.find_opt
                            (fun (r : Ledger.row) ->
                              String.equal r.version version)
                            rows
                        with
                        | None ->
                            Error
                              (Resolution_failed
                                 {
                                   version;
                                   message =
                                     Printf.sprintf
                                       "No ledger record found for version %s."
                                       version;
                                 })
                        | Some row when row.state <> Ledger.Failed_nontx ->
                            Error
                              (Resolution_failed
                                 {
                                   version;
                                   message =
                                     Printf.sprintf
                                       "Migration %s_%s has state %S, expected \
                                        'failed_nontx'."
                                       row.version row.name
                                       (Ledger.state_to_string row.state);
                                 })
                        | Some _ -> (
                            let res =
                              match action with
                              | Mark_applied ->
                                  Ledger.mark_applied ~dialect conn ~version
                                    ~execution_ms:0
                              | Delete_record ->
                                  Ledger.delete_failed_nontx conn ~version
                            in
                            match res with
                            | Ok () -> Ok dialect
                            | Error msg ->
                                Error
                                  (Resolution_failed
                                     {
                                       version;
                                       message = scrub_secrets ~database_url msg;
                                     }))))
              in
              match dialect with
              | Camavel_db.Dialect.Postgres -> do_resolve ()
              | Camavel_db.Dialect.Sqlite -> (
                  match
                    sqlite_begin_immediate_with_retry ~clock ~database_url conn
                      ~timeout_ms:config.lock_timeout_ms
                  with
                  | Error _ as e -> e
                  | Ok () -> (
                      match do_resolve () with
                      | Error _ as e ->
                          rollback_safe conn;
                          e
                      | Ok d -> (
                          match exec_oneshot conn "COMMIT" with
                          | Ok () -> Ok d
                          | Error err ->
                              rollback_safe conn;
                              Error
                                (Connection_failed
                                   (scrub_secrets ~database_url
                                      (Caqti_error.show err))))))))

(* -------------------------------------------------------------------------- *)
(* Error formatting and JSON serialization                                    *)
(* -------------------------------------------------------------------------- *)

let error_code = function
  | Invalid_database_url _ -> "invalid_database_url"
  | Invalid_migration_dir _ -> "invalid_migration_dir"
  | Connection_failed _ -> "connection_failed"
  | Lock_timeout _ -> "lock_timeout"
  | Checksum_mismatch _ -> "checksum_mismatch"
  | Missing_applied_file _ -> "missing_applied_file"
  | Blocked_by_failed_nontx _ -> "blocked_by_failed_nontx"
  | Sql_execution_failed _ -> "sql_execution_failed"
  | Resolution_failed _ -> "resolution_failed"

let error_to_string = function
  | Invalid_database_url msg -> "Invalid database URL: " ^ msg
  | Invalid_migration_dir msg -> "Invalid migrations directory: " ^ msg
  | Connection_failed msg -> "Database connection error: " ^ msg
  | Lock_timeout { dialect; class_id; obj_id; schema; timeout_ms } -> (
      match (dialect, class_id, obj_id, schema) with
      | Camavel_db.Dialect.Postgres, Some cid, Some oid, Some s ->
          Printf.sprintf
            "Migration lock timeout after %d ms on PostgreSQL schema %S \
             (classId=%ld, objId=%ld)."
            timeout_ms s cid oid
      | _ ->
          Printf.sprintf "Migration lock timeout after %d ms on %s." timeout_ms
            (Camavel_db.Dialect.to_string dialect))
  | Checksum_mismatch { version; name; expected; actual } ->
      Printf.sprintf
        "Checksum mismatch for applied migration %s_%s: recorded=%s current=%s"
        version name expected actual
  | Missing_applied_file { version; name; recorded_checksum } ->
      Printf.sprintf
        "Applied migration %s_%s (checksum=%s) is missing from the migrations \
         directory."
        version name recorded_checksum
  | Blocked_by_failed_nontx { version; name; applied_at; recovery_commands } ->
      let cmds =
        String.concat " or "
          (List.map (fun c -> Printf.sprintf "`%s`" c) recovery_commands)
      in
      Printf.sprintf
        "Blocked by failed non-transactional migration %s_%s (recorded at %s). \
         Resolve with: %s"
        version name applied_at cmds
  | Sql_execution_failed
      {
        version;
        name;
        statement_index;
        tx_mode;
        state_recorded;
        recovery_commands;
        message;
      } -> (
      let base =
        Printf.sprintf "Migration %s_%s (%s) failed at statement %d: %s" version
          name
          (Splitter.tx_mode_to_string tx_mode)
          statement_index message
      in
      match (state_recorded, recovery_commands) with
      | Some Ledger.Failed_nontx, _ :: _ ->
          let cmds = String.concat "\n  " recovery_commands in
          Printf.sprintf
            "%s\nLedger state remains 'failed_nontx'. Recovery commands:\n  %s"
            base cmds
      | _ -> base)
  | Resolution_failed { version; message } ->
      Printf.sprintf "Could not resolve failed_nontx migration %s: %s" version
        message

let opt_string = function None -> `Null | Some s -> `String s
let opt_int = function None -> `Null | Some n -> `Int n
let opt_int32 = function None -> `Null | Some n -> `Int (Int32.to_int n)

let error_details_to_yojson = function
  | Invalid_database_url _ | Invalid_migration_dir _ | Connection_failed _ ->
      None
  | Lock_timeout { dialect; class_id; obj_id; schema; timeout_ms } ->
      Some
        (`Assoc
           [
             ("dialect", `String (Camavel_db.Dialect.to_string dialect));
             ("classId", opt_int32 class_id);
             ("objId", opt_int32 obj_id);
             ("schema", opt_string schema);
             ("timeoutMs", `Int timeout_ms);
           ])
  | Checksum_mismatch { version; name; expected; actual } ->
      Some
        (`Assoc
           [
             ("version", `String version);
             ("name", `String name);
             ("expectedChecksumSha256", `String expected);
             ("actualChecksumSha256", `String actual);
           ])
  | Missing_applied_file { version; name; recorded_checksum } ->
      Some
        (`Assoc
           [
             ("version", `String version);
             ("name", `String name);
             ("recordedChecksumSha256", `String recorded_checksum);
           ])
  | Blocked_by_failed_nontx { version; name; applied_at; recovery_commands } ->
      Some
        (`Assoc
           [
             ("version", `String version);
             ("name", `String name);
             ("appliedAt", `String applied_at);
             ( "recoveryCommands",
               `List (List.map (fun c -> `String c) recovery_commands) );
           ])
  | Sql_execution_failed
      {
        version;
        name;
        statement_index;
        tx_mode;
        state_recorded;
        recovery_commands;
        message;
      } ->
      Some
        (`Assoc
           [
             ("version", `String version);
             ("name", `String name);
             ("statementIndex", `Int statement_index);
             ("txMode", `String (Splitter.tx_mode_to_string tx_mode));
             ( "stateRecorded",
               match state_recorded with
               | None -> `Null
               | Some st -> `String (Ledger.state_to_string st) );
             ( "recoveryCommands",
               `List (List.map (fun c -> `String c) recovery_commands) );
             ("message", `String message);
           ])
  | Resolution_failed { version; message } ->
      Some
        (`Assoc [ ("version", `String version); ("message", `String message) ])

let apply_summary_data_to_yojson (s : apply_summary) : Yojson.Safe.t =
  let items =
    List.map
      (fun (it : applied_item) ->
        `Assoc
          [
            ("version", `String it.version);
            ("name", `String it.name);
            ("txMode", `String (Splitter.tx_mode_to_string it.tx_mode));
            ("executionMs", `Int it.execution_ms);
            ("checksumSha256", `String it.checksum_sha256);
          ])
      s.applied
  in
  `Assoc
    [
      ("dialect", `String (Camavel_db.Dialect.to_string s.dialect));
      ( "appliedVersions",
        `List
          (List.map (fun (it : applied_item) -> `String it.version) s.applied)
      );
      ("appliedMigrations", `List items);
      ("appliedCount", `Int (List.length s.applied));
      ("alreadyAppliedCount", `Int s.already_applied_count);
      ("elapsedMs", `Int s.elapsed_ms);
    ]

let status_entry_to_yojson (e : status_entry) : Yojson.Safe.t =
  let status_str, extra =
    match e.status with
    | Applied -> ("applied", [])
    | Pending -> ("pending", [])
    | Failed_nontx -> ("failed_nontx", [])
    | Missing_file -> ("missing_file", [])
    | Checksum_mismatch { recorded; current } ->
        ( "checksum_mismatch",
          [
            ("recordedChecksumSha256", `String recorded);
            ("currentChecksumSha256", `String current);
          ] )
  in
  `Assoc
    ([
       ("version", `String e.version);
       ("name", `String e.name);
       ("path", opt_string e.path);
       ( "dialectOverride",
         match e.dialect_override with
         | None -> `Null
         | Some d -> `String (Camavel_db.Dialect.to_string d) );
       ("status", `String status_str);
       ( "txMode",
         match e.tx_mode with
         | None -> `Null
         | Some m -> `String (Splitter.tx_mode_to_string m) );
       ("executionMs", opt_int e.execution_ms);
       ("appliedAt", opt_string e.applied_at);
       ("checksumSha256", `String e.checksum_sha256);
     ]
    @ extra)

let status_data_to_yojson ~dialect entries : Yojson.Safe.t =
  let count pred = List.length (List.filter pred entries) in
  `Assoc
    [
      ("dialect", `String (Camavel_db.Dialect.to_string dialect));
      ("appliedCount", `Int (count (fun e -> e.status = Applied)));
      ("pendingCount", `Int (count (fun e -> e.status = Pending)));
      ("failedNontxCount", `Int (count (fun e -> e.status = Failed_nontx)));
      ( "checksumMismatchCount",
        `Int
          (count (fun e ->
               match e.status with Checksum_mismatch _ -> true | _ -> false)) );
      ("missingFileCount", `Int (count (fun e -> e.status = Missing_file)));
      ("migrations", `List (List.map status_entry_to_yojson entries));
    ]

let pretend_data_to_yojson ~dialect items : Yojson.Safe.t =
  let total_stmts =
    List.fold_left (fun acc (_, stmts) -> acc + List.length stmts) 0 items
  in
  let migrations =
    List.map
      (fun ((mf : migration_file), stmts) ->
        `Assoc
          [
            ("version", `String mf.version);
            ("name", `String mf.name);
            ("path", `String mf.path);
            ( "dialectOverride",
              match mf.dialect_override with
              | None -> `Null
              | Some d -> `String (Camavel_db.Dialect.to_string d) );
            ("txMode", `String (Splitter.tx_mode_to_string mf.tx_mode));
            ("checksumSha256", `String mf.checksum_sha256);
            ("statements", `List (List.map (fun s -> `String s) stmts));
          ])
      items
  in
  `Assoc
    [
      ("dialect", `String (Camavel_db.Dialect.to_string dialect));
      ("migrationCount", `Int (List.length items));
      ("statementCount", `Int total_stmts);
      ("migrations", `List migrations);
    ]
