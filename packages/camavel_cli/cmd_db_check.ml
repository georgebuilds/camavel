let command_name = "db:check"

let usage_error msg =
  let envelope =
    Cli_json.error_envelope ~command:command_name
      ~errors:
        [
          {
            Cli_json.code = Exit_code.default_error_code Exit_code.Usage_error;
            message = msg;
            details = None;
          };
        ]
      ()
  in
  (Exit_code.Usage_error, envelope, [ msg ])

let runtime_error msg =
  let envelope =
    Cli_json.error_envelope ~command:command_name
      ~errors:
        [
          {
            Cli_json.code =
              Exit_code.default_error_code Exit_code.Runtime_io_error;
            message = msg;
            details = None;
          };
        ]
      ()
  in
  (Exit_code.Runtime_io_error, envelope, [ msg ])

let parse_pg_url raw =
  match Camavel_db.Database_url.parse raw with
  | Error err -> Error (Camavel_db.Database_url.error_to_string err)
  | Ok parsed -> (
      match Camavel_db.Database_url.dialect parsed with
      | Camavel_db.Dialect.Postgres ->
          Ok (Camavel_db.Database_url.expose_uri_for_driver parsed)
      | Camavel_db.Dialect.Sqlite ->
          Error
            "--database-url expects a PostgreSQL 16 URI (postgresql://...); \
             pass SQLite databases via --sqlite-url to validate the SQLite \
             override pass.")

let parse_sqlite_url raw =
  match Camavel_db.Database_url.parse raw with
  | Error err -> Error (Camavel_db.Database_url.error_to_string err)
  | Ok parsed -> (
      match Camavel_db.Database_url.dialect parsed with
      | Camavel_db.Dialect.Sqlite ->
          Ok (Camavel_db.Database_url.expose_uri_for_driver parsed)
      | Camavel_db.Dialect.Postgres ->
          Error
            "--sqlite-url expects a SQLite URI (sqlite3://... or sqlite://...)."
      )

let format_human_report (r : Camavel_db.Db_check.report) =
  let header =
    Printf.sprintf
      "db:check %s (checked=%d, sqlite_checked=%d, skipped=%d, failed=%d)"
      (if r.passed then "passed" else "mismatch")
      r.checked_count r.sqlite_checked_count r.skipped_count r.failed_count
  in
  let issue_lines =
    r.results
    |> List.filter (fun (res : Camavel_db.Db_check.query_check_result) ->
        not res.passed)
    |> List.concat_map (fun (res : Camavel_db.Db_check.query_check_result) ->
        List.map
          (fun (iss : Camavel_db.Db_check.check_issue) ->
            let pos =
              match iss.position with
              | None -> ""
              | Some p -> Printf.sprintf " at position %d" p
            in
            Printf.sprintf "  [%s] %s (%s)%s: expected %s, got %s (%s)"
              (Camavel_db.Db_check.issue_kind_to_string iss.kind)
              res.name res.module_path pos iss.expected iss.actual iss.message)
          res.issues)
  in
  header :: issue_lines

let errors_of_report (r : Camavel_db.Db_check.report) =
  r.results
  |> List.filter (fun (res : Camavel_db.Db_check.query_check_result) ->
      not res.passed)
  |> List.concat_map (fun (res : Camavel_db.Db_check.query_check_result) ->
      List.map
        (fun (iss : Camavel_db.Db_check.check_issue) ->
          let kind_s = Camavel_db.Db_check.issue_kind_to_string iss.kind in
          let details =
            `Assoc
              [
                ("name", `String res.name);
                ("modulePath", `String res.module_path);
                ("kind", `String kind_s);
                ( "position",
                  match iss.position with None -> `Null | Some p -> `Int p );
                ("expected", `String iss.expected);
                ("actual", `String iss.actual);
              ]
          in
          {
            Cli_json.code = "query_mismatch";
            message =
              Printf.sprintf "%s (%s): %s" res.name res.module_path iss.message;
            details = Some details;
          })
        res.issues)

let run_in_process ~database_url ?sqlite_url ~entries () =
  match parse_pg_url database_url with
  | Error msg -> usage_error msg
  | Ok pg_uri -> (
      let sqlite_res =
        match sqlite_url with
        | None -> Ok None
        | Some raw -> Result.map Option.some (parse_sqlite_url raw)
      in
      match sqlite_res with
      | Error msg -> usage_error msg
      | Ok sqlite_uri -> (
          match
            Camavel_db.Db_check.run ~database_url:pg_uri ?sqlite_url:sqlite_uri
              ~entries ()
          with
          | Error msg -> runtime_error msg
          | Ok report ->
              let data = Camavel_db.Db_check.report_data_to_yojson report in
              let human = format_human_report report in
              if report.passed then
                let envelope =
                  Cli_json.ok_envelope ~command:command_name ~data
                in
                (Exit_code.Ok, envelope, human)
              else
                let errors = errors_of_report report in
                let envelope =
                  Cli_json.error_envelope ~command:command_name ~data ~errors ()
                in
                (Exit_code.Drift_or_query_mismatch, envelope, human)))

let run_via_app ?app_bin ~database_url ?sqlite_url () =
  match parse_pg_url database_url with
  | Error msg -> usage_error msg
  | Ok _ -> (
      let sqlite_ok =
        match sqlite_url with
        | None -> Ok None
        | Some raw -> (
            match parse_sqlite_url raw with
            | Ok _ -> Ok (Some raw)
            | Error _ as e -> e)
      in
      match sqlite_ok with
      | Error msg -> usage_error msg
      | Ok sqlite_raw -> (
          match App_introspect.resolve_app_binary ?app_bin () with
          | Error msg -> usage_error msg
          | Ok bin -> (
              let args =
                [ "--camavel-db-check"; "--database-url"; database_url ]
                @
                match sqlite_raw with
                | None -> []
                | Some s -> [ "--sqlite-url"; s ]
              in
              match App_introspect.run_app_json ~app_bin:bin ~args with
              | Error msg -> runtime_error msg
              | Ok (rc, json) -> (
                  let open Yojson.Safe.Util in
                  match member "error" json with
                  | `String err_msg -> runtime_error err_msg
                  | _ ->
                      let passed =
                        try member "passed" json |> to_bool with _ -> rc = 0
                      in
                      let checked =
                        try member "checkedCount" json |> to_int with _ -> 0
                      in
                      let skipped =
                        try member "skippedCount" json |> to_int with _ -> 0
                      in
                      let failed =
                        try member "failedCount" json |> to_int with _ -> 0
                      in
                      let sqlite_checked =
                        try member "sqliteCheckedCount" json |> to_int
                        with _ -> 0
                      in
                      let results_json =
                        try member "results" json with _ -> `List []
                      in
                      let data =
                        `Assoc
                          [
                            ("passed", `Bool passed);
                            ("checkedCount", `Int checked);
                            ("skippedCount", `Int skipped);
                            ("failedCount", `Int failed);
                            ("sqliteCheckedCount", `Int sqlite_checked);
                            ("results", results_json);
                          ]
                      in
                      let header =
                        Printf.sprintf
                          "db:check %s (checked=%d, sqlite_checked=%d, \
                           skipped=%d, failed=%d)"
                          (if passed then "passed" else "mismatch")
                          checked sqlite_checked skipped failed
                      in
                      if passed && rc = 0 then
                        let envelope =
                          Cli_json.ok_envelope ~command:command_name ~data
                        in
                        (Exit_code.Ok, envelope, [ header ])
                      else
                        let error_items =
                          try
                            results_json |> to_list
                            |> List.filter (fun r ->
                                not (member "passed" r |> to_bool))
                            |> List.concat_map (fun r ->
                                let qname = member "name" r |> to_string in
                                let mpath =
                                  member "modulePath" r |> to_string
                                in
                                member "issues" r |> to_list
                                |> List.map (fun iss ->
                                    let msg =
                                      member "message" iss |> to_string
                                    in
                                    let kind = member "kind" iss |> to_string in
                                    let pos = member "position" iss in
                                    let expected =
                                      member "expected" iss |> to_string
                                    in
                                    let actual =
                                      member "actual" iss |> to_string
                                    in
                                    {
                                      Cli_json.code = "query_mismatch";
                                      message =
                                        Printf.sprintf "%s (%s): %s" qname mpath
                                          msg;
                                      details =
                                        Some
                                          (`Assoc
                                             [
                                               ("name", `String qname);
                                               ("modulePath", `String mpath);
                                               ("kind", `String kind);
                                               ("position", pos);
                                               ("expected", `String expected);
                                               ("actual", `String actual);
                                             ]);
                                    }))
                          with _ ->
                            [
                              {
                                Cli_json.code = "query_mismatch";
                                message = "db:check reported query mismatches";
                                details = None;
                              };
                            ]
                        in
                        let human =
                          header
                          :: List.map
                               (fun e -> "  " ^ e.Cli_json.message)
                               error_items
                        in
                        let envelope =
                          Cli_json.error_envelope ~command:command_name ~data
                            ~errors:error_items ()
                        in
                        let code =
                          if rc = 5 || not passed then
                            Exit_code.Drift_or_query_mismatch
                          else Exit_code.Runtime_io_error
                        in
                        (code, envelope, human)))))

let entry ?entries () : Subcommand_registry.entry =
  let name = command_name in
  let synopsis =
    "Verify registered database queries against the live PostgreSQL catalog."
  in
  let json_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "json" ]
          ~doc:"Emit deterministic schemaVersion 1 JSON on stdout.")
  in
  let db_url_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "database-url" ] ~docv:"URI"
          ~doc:
            "PostgreSQL 16 connection URI (defaults to DATABASE_URL env var or \
             .env).")
  in
  let sqlite_url_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "sqlite-url" ] ~docv:"URI"
          ~doc:
            "Optional SQLite 3 database URI to verify SQLite query overrides \
             in read-only mode.")
  in
  let app_bin_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "app-bin" ] ~docv:"PATH"
          ~doc:"Path to built application executable for query verification.")
  in
  let action _json db_url_opt sqlite_url app_bin =
    let resolved_db_url =
      match db_url_opt with
      | Some s when String.length (String.trim s) > 0 -> Some (String.trim s)
      | _ -> (
          match Sys.getenv_opt "DATABASE_URL" with
          | Some s when String.length (String.trim s) > 0 ->
              Some (String.trim s)
          | _ -> Project_context.read_dotenv_var ~key:"DATABASE_URL" ())
    in
    match resolved_db_url with
    | None ->
        usage_error
          "Missing PostgreSQL connection URL: pass --database-url URI, set \
           DATABASE_URL, or define DATABASE_URL in .env."
    | Some database_url -> (
        match entries with
        | Some es -> run_in_process ~database_url ?sqlite_url ~entries:es ()
        | None -> run_via_app ?app_bin ~database_url ?sqlite_url ())
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ db_url_arg $ sqlite_url_arg $ app_bin_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }
