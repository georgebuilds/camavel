[@@@alert "-caqti_private"]

type issue_kind =
  | Prepare_failed
  | Param_count_mismatch
  | Column_count_mismatch
  | Param_type_mismatch
  | Column_type_mismatch
  | Sqlite_prepare_failed

type check_issue = {
  kind : issue_kind;
  position : int option;
  expected : string;
  actual : string;
  message : string;
}

type query_check_result = {
  name : string;
  module_path : string;
  dialects : Query_registry.dialect_scope;
  passed : bool;
  param_count : int;
  column_count : int;
  issues : check_issue list;
}

type report = {
  passed : bool;
  checked_count : int;
  skipped_count : int;
  failed_count : int;
  sqlite_checked_count : int;
  results : query_check_result list;
}

let pg_dialect =
  Caqti.Template.Dialect.create_pgsql
    ~server_version:(Caqti.Template.Version.of_string_unsafe "16.0")
    ~client_library:`postgresql ()

let sqlite_dialect =
  Caqti.Template.Dialect.create_sqlite
    ~server_version:(Caqti.Template.Version.of_string_unsafe "3.45.0")
    ()

let escape_sql_literal s = String.split_on_char '\'' s |> String.concat "''"

let render_query ~(mode : [ `Postgres | `Sqlite ]) (q : Caqti.Template.Query.t)
    =
  let buf = Buffer.create 128 in
  let max_param = ref (-1) in
  let rec go (node : Caqti.Template.Query.Private.t) =
    match node with
    | L s -> Buffer.add_string buf s
    | Q s ->
        Buffer.add_char buf '\'';
        Buffer.add_string buf (escape_sql_literal s);
        Buffer.add_char buf '\''
    | P idx -> (
        if idx > !max_param then max_param := idx;
        match mode with
        | `Postgres ->
            Buffer.add_char buf '$';
            Buffer.add_string buf (string_of_int (idx + 1))
        | `Sqlite ->
            Buffer.add_char buf '?';
            Buffer.add_string buf (string_of_int (idx + 1)))
    | S qs -> List.iter go qs
    | Annot (_, inner) -> go inner
    | V (ft, v) ->
        let rendered =
          Format.asprintf "%a" Caqti.Template.Field_type.pp_value (ft, v)
        in
        Buffer.add_string buf rendered
    | E var -> failwith ("Unexpanded Caqti query variable: " ^ var)
  in
  go q;
  (Buffer.contents buf, !max_param + 1)

let flatten_fields row_type =
  Caqti.Template.Row_type.fields row_type |> List.of_seq

let permitted_oids_and_label ~enum_oids (Caqti.Template.Field_type.Any ft) =
  match ft with
  | Caqti.Template.Field_type.Bool -> ([ 16 ], "Bool (OID 16)")
  | Int16 -> ([ 21 ], "Int16 (OID 21)")
  | Int32 -> ([ 23; 21 ], "Int32 (OID 23 or 21)")
  | Int -> ([ 20; 23; 21 ], "Int (OID 20, 23, or 21)")
  | Int64 -> ([ 20 ], "Int64 (OID 20)")
  | Float -> ([ 701; 700 ], "Float (OID 701 or 700)")
  | String ->
      ( [ 25; 1043; 1042; 2950; 3802; 114 ],
        "String (OID 25, 1043, 1042, 2950, 3802, or 114)" )
  | Octets -> ([ 17 ], "Octets (OID 17)")
  | Pdate -> ([ 1082 ], "Pdate (OID 1082)")
  | Ptime -> ([ 1184; 1114 ], "Ptime (OID 1184 or 1114)")
  | Ptime_span -> ([ 1186 ], "Ptime_span (OID 1186)")
  | Enum name ->
      let oids =
        let found =
          Option.value (Hashtbl.find_opt enum_oids name) ~default:[]
        in
        25 :: found
      in
      let oid_list = List.map string_of_int oids |> String.concat ", " in
      (oids, Printf.sprintf "Enum(%s) (OID %s)" name oid_list)

let load_pg_type_maps (conn : Postgresql.connection) =
  let oid_to_name : (int, string) Hashtbl.t = Hashtbl.create 256 in
  let name_to_oids : (string, int list) Hashtbl.t = Hashtbl.create 256 in
  let res =
    conn#exec ~expect:[ Postgresql.Tuples_ok ]
      "SELECT oid::int, typname::text FROM pg_catalog.pg_type"
  in
  for row = 0 to res#ntuples - 1 do
    match int_of_string_opt (res#getvalue row 0) with
    | None -> ()
    | Some oid ->
        let tname = res#getvalue row 1 in
        Hashtbl.replace oid_to_name oid tname;
        let cur =
          Option.value (Hashtbl.find_opt name_to_oids tname) ~default:[]
        in
        Hashtbl.replace name_to_oids tname (oid :: cur)
  done;
  (oid_to_name, name_to_oids)

let format_oid ~oid_to_name oid =
  let tname =
    Option.value (Hashtbl.find_opt oid_to_name oid) ~default:"unknown"
  in
  Printf.sprintf "%s (OID %d)" tname oid

let check_pg_entry ~(conn : Postgresql.connection) ~oid_to_name ~enum_oids
    ~stmt_idx (Query_registry.Entry { name; module_path; dialects; request }) =
  let expected_params =
    flatten_fields (Caqti.Template.Request.param_type request)
  in
  let is_zero =
    Caqti.Template.Row_mult.is_zero (Caqti.Template.Request.row_mult request)
  in
  let expected_cols =
    if is_zero then []
    else flatten_fields (Caqti.Template.Request.row_type request)
  in
  let exp_param_count = List.length expected_params in
  let exp_col_count = List.length expected_cols in
  let queries = Caqti.Template.Request.queries request pg_dialect in
  let issues =
    match queries with
    | [] -> []
    | _ ->
        let last_idx = List.length queries - 1 in
        List.mapi
          (fun q_i q ->
            let sql_res =
              try Ok (render_query ~mode:`Postgres q) with
              | Eio.Cancel.Cancelled _ as exn -> raise exn
              | exn -> Error (Printexc.to_string exn)
            in
            match sql_res with
            | Error msg ->
                [
                  {
                    kind = Prepare_failed;
                    position = None;
                    expected = "valid SQL query";
                    actual = "render error";
                    message = msg;
                  };
                ]
            | Ok (sql, _max_p) ->
                let stmt_name =
                  Printf.sprintf "camavel_db_check_stmt_%d_%d" stmt_idx q_i
                in
                let prep_res = conn#prepare stmt_name sql in
                if prep_res#status <> Postgresql.Command_ok then
                  let sqlstate =
                    String.trim
                      (prep_res#error_field Postgresql.Error_field.SQLSTATE)
                  in
                  let err_msg = String.trim prep_res#error in
                  let actual =
                    if sqlstate = "" then "prepare error"
                    else Printf.sprintf "SQLSTATE %s" sqlstate
                  in
                  [
                    {
                      kind = Prepare_failed;
                      position = None;
                      expected = "valid prepared statement";
                      actual;
                      message = err_msg;
                    };
                  ]
                else
                  Fun.protect
                    ~finally:(fun () ->
                      try ignore (conn#exec ("DEALLOCATE " ^ stmt_name))
                      with _ -> ())
                    (fun () ->
                      let desc = conn#describe_prepared stmt_name in
                      if desc#status <> Postgresql.Command_ok then
                        [
                          {
                            kind = Prepare_failed;
                            position = None;
                            expected = "described prepared statement";
                            actual = String.trim desc#error;
                            message = String.trim desc#error;
                          };
                        ]
                      else
                        let acc = ref [] in
                        let actual_nparams = desc#nparams in
                        if actual_nparams <> exp_param_count then
                          acc :=
                            {
                              kind = Param_count_mismatch;
                              position = None;
                              expected = string_of_int exp_param_count;
                              actual = string_of_int actual_nparams;
                              message =
                                Printf.sprintf
                                  "Query %s expects %d parameter(s) but \
                                   PostgreSQL inferred %d"
                                  name exp_param_count actual_nparams;
                            }
                            :: !acc;
                        let param_arr = Array.of_list expected_params in
                        let check_p = min actual_nparams exp_param_count in
                        for i = 0 to check_p - 1 do
                          let oid = desc#paramtype_oid i in
                          let permitted, expected_label =
                            permitted_oids_and_label ~enum_oids param_arr.(i)
                          in
                          if not (List.mem oid permitted) then
                            let actual_label = format_oid ~oid_to_name oid in
                            acc :=
                              {
                                kind = Param_type_mismatch;
                                position = Some (i + 1);
                                expected = expected_label;
                                actual = actual_label;
                                message =
                                  Printf.sprintf
                                    "Parameter $%d expects %s but PostgreSQL \
                                     inferred %s"
                                    (i + 1) expected_label actual_label;
                              }
                              :: !acc
                        done;
                        if q_i = last_idx then (
                          let actual_nfields = desc#nfields in
                          if actual_nfields <> exp_col_count then
                            acc :=
                              {
                                kind = Column_count_mismatch;
                                position = None;
                                expected = string_of_int exp_col_count;
                                actual = string_of_int actual_nfields;
                                message =
                                  Printf.sprintf
                                    "Query %s expects %d result column(s) but \
                                     PostgreSQL returned %d"
                                    name exp_col_count actual_nfields;
                              }
                              :: !acc;
                          let col_arr = Array.of_list expected_cols in
                          let check_c = min actual_nfields exp_col_count in
                          for i = 0 to check_c - 1 do
                            let oid = desc#ftype_oid i in
                            let permitted, expected_label =
                              permitted_oids_and_label ~enum_oids col_arr.(i)
                            in
                            if not (List.mem oid permitted) then
                              let actual_label = format_oid ~oid_to_name oid in
                              acc :=
                                {
                                  kind = Column_type_mismatch;
                                  position = Some (i + 1);
                                  expected = expected_label;
                                  actual = actual_label;
                                  message =
                                    Printf.sprintf
                                      "Result column %d expects %s but \
                                       PostgreSQL returned %s"
                                      (i + 1) expected_label actual_label;
                                }
                                :: !acc
                          done);
                        List.rev !acc))
          queries
        |> List.concat
  in
  {
    name;
    module_path;
    dialects;
    passed = issues = [];
    param_count = exp_param_count;
    column_count = exp_col_count;
    issues;
  }

let check_sqlite_entry (db : Sqlite3.db)
    (Query_registry.Entry { name; request; _ }) =
  let expected_params =
    flatten_fields (Caqti.Template.Request.param_type request)
  in
  let exp_param_count = List.length expected_params in
  let queries = Caqti.Template.Request.queries request sqlite_dialect in
  List.mapi
    (fun _q_i q ->
      let sql_res =
        try Ok (render_query ~mode:`Sqlite q) with
        | Eio.Cancel.Cancelled _ as exn -> raise exn
        | exn -> Error (Printexc.to_string exn)
      in
      match sql_res with
      | Error msg ->
          [
            {
              kind = Sqlite_prepare_failed;
              position = None;
              expected = "valid SQLite query";
              actual = "render error";
              message = msg;
            };
          ]
      | Ok (sql, max_p) -> (
          try
            let stmt = Sqlite3.prepare db ("EXPLAIN QUERY PLAN " ^ sql) in
            ignore (Sqlite3.finalize stmt);
            let acc = ref [] in
            if max_p <> exp_param_count then
              acc :=
                {
                  kind = Param_count_mismatch;
                  position = None;
                  expected = string_of_int exp_param_count;
                  actual = string_of_int max_p;
                  message =
                    Printf.sprintf
                      "SQLite query %s expects %d parameter(s) but query \
                       references %d"
                      name exp_param_count max_p;
                }
                :: !acc;
            List.rev !acc
          with
          | Eio.Cancel.Cancelled _ as exn -> raise exn
          | Sqlite3.Error msg ->
              [
                {
                  kind = Sqlite_prepare_failed;
                  position = None;
                  expected = "valid SQLite prepared statement";
                  actual = "sqlite prepare error";
                  message = msg;
                };
              ]
          | exn ->
              [
                {
                  kind = Sqlite_prepare_failed;
                  position = None;
                  expected = "valid SQLite prepared statement";
                  actual = "sqlite prepare error";
                  message = Printexc.to_string exn;
                };
              ]))
    queries
  |> List.concat

let run_sqlite_pass ~sqlite_url sqlite_entries =
  let file_path = Pool.Admin.sqlite_file_path_of_uri sqlite_url in
  if file_path <> ":memory:" && not (Sys.file_exists file_path) then
    Error ("SQLite database file does not exist: " ^ file_path)
  else
    try
      let db =
        if file_path = ":memory:" then Sqlite3.db_open ":memory:"
        else Sqlite3.db_open ~mode:`READONLY file_path
      in
      Fun.protect
        ~finally:(fun () -> ignore (Sqlite3.db_close db))
        (fun () ->
          match Sqlite3.exec db "PRAGMA query_only = ON" with
          | Sqlite3.Rc.OK ->
              let tbl : (string, check_issue list) Hashtbl.t =
                Hashtbl.create (List.length sqlite_entries + 4)
              in
              List.iter
                (fun (Query_registry.Entry { name; _ } as entry) ->
                  let issues = check_sqlite_entry db entry in
                  Hashtbl.replace tbl name issues)
                sqlite_entries;
              Ok tbl
          | rc ->
              Error
                (Printf.sprintf "SQLite PRAGMA query_only error (%s): %s"
                   (Sqlite3.Rc.to_string rc) (Sqlite3.errmsg db)))
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error ("SQLite connection error: " ^ Printexc.to_string exn)

let run ~database_url ?sqlite_url ~entries () =
  let pg_conn_res =
    try
      let conn =
        new Postgresql.connection
          ~conninfo:(Pool.Admin.pg_conninfo_of_uri database_url)
          ()
      in
      if conn#status = Postgresql.Ok then Ok conn
      else
        let msg = String.trim conn#error_message in
        conn#finish;
        Error ("PostgreSQL connection error: " ^ msg)
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | Postgresql.Error err ->
        Error ("PostgreSQL connection error: " ^ Postgresql.string_of_error err)
    | exn -> Error ("PostgreSQL connection exception: " ^ Printexc.to_string exn)
  in
  match pg_conn_res with
  | Error _ as e -> e
  | Ok conn ->
      Fun.protect
        ~finally:(fun () -> try conn#finish with _ -> ())
        (fun () ->
          let maps_res =
            try Ok (load_pg_type_maps conn) with
            | Eio.Cancel.Cancelled _ as exn -> raise exn
            | Postgresql.Error err ->
                Error
                  ("Could not query pg_type: " ^ Postgresql.string_of_error err)
            | exn -> Error ("Could not query pg_type: " ^ Printexc.to_string exn)
          in
          match maps_res with
          | Error _ as e -> e
          | Ok (oid_to_name, enum_oids) -> (
              let sqlite_results_res =
                match sqlite_url with
                | None -> Ok None
                | Some s_uri -> (
                    let sqlite_entries =
                      List.filter
                        (fun (Query_registry.Entry e) ->
                          match e.dialects with
                          | `Both | `Sqlite_only -> true
                          | `Postgres_only -> false)
                        entries
                    in
                    match run_sqlite_pass ~sqlite_url:s_uri sqlite_entries with
                    | Error _ as e -> e
                    | Ok tbl -> Ok (Some tbl))
              in
              match sqlite_results_res with
              | Error _ as e -> e
              | Ok sqlite_tbl_opt ->
                  let checked_count = ref 0 in
                  let skipped_count = ref 0 in
                  let sqlite_checked_count = ref 0 in
                  let results =
                    List.mapi
                      (fun idx
                           (Query_registry.Entry
                              { name; module_path; dialects; request } as entry)
                         ->
                        match dialects with
                        | `Postgres_only ->
                            incr checked_count;
                            Some
                              (check_pg_entry ~conn ~oid_to_name ~enum_oids
                                 ~stmt_idx:idx entry)
                        | `Both -> (
                            incr checked_count;
                            let pg_res =
                              check_pg_entry ~conn ~oid_to_name ~enum_oids
                                ~stmt_idx:idx entry
                            in
                            match sqlite_tbl_opt with
                            | None -> Some pg_res
                            | Some tbl ->
                                incr sqlite_checked_count;
                                let s_issues =
                                  Option.value
                                    (Hashtbl.find_opt tbl name)
                                    ~default:[]
                                in
                                let combined = pg_res.issues @ s_issues in
                                Some
                                  {
                                    pg_res with
                                    passed = combined = [];
                                    issues = combined;
                                  })
                        | `Sqlite_only -> (
                            incr skipped_count;
                            match sqlite_tbl_opt with
                            | None -> None
                            | Some tbl ->
                                incr sqlite_checked_count;
                                let s_issues =
                                  Option.value
                                    (Hashtbl.find_opt tbl name)
                                    ~default:[]
                                in
                                let param_count =
                                  List.length
                                    (flatten_fields
                                       (Caqti.Template.Request.param_type
                                          request))
                                in
                                let is_zero =
                                  Caqti.Template.Row_mult.is_zero
                                    (Caqti.Template.Request.row_mult request)
                                in
                                let column_count =
                                  if is_zero then 0
                                  else
                                    List.length
                                      (flatten_fields
                                         (Caqti.Template.Request.row_type
                                            request))
                                in
                                Some
                                  {
                                    name;
                                    module_path;
                                    dialects;
                                    passed = s_issues = [];
                                    param_count;
                                    column_count;
                                    issues = s_issues;
                                  }))
                      entries
                    |> List.filter_map Fun.id
                  in
                  let failed_count =
                    List.fold_left
                      (fun acc (r : query_check_result) ->
                        if r.passed then acc else acc + 1)
                      0 results
                  in
                  Ok
                    {
                      passed = failed_count = 0;
                      checked_count = !checked_count;
                      skipped_count = !skipped_count;
                      failed_count;
                      sqlite_checked_count = !sqlite_checked_count;
                      results;
                    }))

let issue_kind_to_string = function
  | Prepare_failed -> "prepare_failed"
  | Param_count_mismatch -> "param_count_mismatch"
  | Column_count_mismatch -> "column_count_mismatch"
  | Param_type_mismatch -> "param_type_mismatch"
  | Column_type_mismatch -> "column_type_mismatch"
  | Sqlite_prepare_failed -> "sqlite_prepare_failed"

let dialect_scope_to_string = function
  | `Both -> "both"
  | `Postgres_only -> "postgres_only"
  | `Sqlite_only -> "sqlite_only"

let issue_to_yojson (i : check_issue) : Yojson.Safe.t =
  `Assoc
    [
      ("kind", `String (issue_kind_to_string i.kind));
      ("position", match i.position with None -> `Null | Some p -> `Int p);
      ("expected", `String i.expected);
      ("actual", `String i.actual);
      ("message", `String i.message);
    ]

let query_result_to_yojson (r : query_check_result) : Yojson.Safe.t =
  `Assoc
    [
      ("name", `String r.name);
      ("modulePath", `String r.module_path);
      ("dialects", `String (dialect_scope_to_string r.dialects));
      ("passed", `Bool r.passed);
      ("paramCount", `Int r.param_count);
      ("columnCount", `Int r.column_count);
      ("issues", `List (List.map issue_to_yojson r.issues));
    ]

let report_data_to_yojson (r : report) : Yojson.Safe.t =
  `Assoc
    [
      ("passed", `Bool r.passed);
      ("checkedCount", `Int r.checked_count);
      ("skippedCount", `Int r.skipped_count);
      ("failedCount", `Int r.failed_count);
      ("sqliteCheckedCount", `Int r.sqlite_checked_count);
      ("results", `List (List.map query_result_to_yojson r.results));
    ]

let report_to_yojson (r : report) : Yojson.Safe.t =
  `Assoc
    [
      ("schemaVersion", `Int 1);
      ("command", `String "db:check");
      ("passed", `Bool r.passed);
      ("checkedCount", `Int r.checked_count);
      ("skippedCount", `Int r.skipped_count);
      ("failedCount", `Int r.failed_count);
      ("sqliteCheckedCount", `Int r.sqlite_checked_count);
      ("results", `List (List.map query_result_to_yojson r.results));
    ]
