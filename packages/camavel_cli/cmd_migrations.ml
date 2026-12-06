module M = Camavel_migrations
module Runner = M.Runner
module Drift = M.Drift
module Generator = M.Generator
module Splitter = M.Splitter

let exit_code_of_runner_error : Runner.error -> Exit_code.t = function
  | Runner.Invalid_migration_dir _ -> Exit_code.Usage_error
  | Runner.Invalid_database_url _ -> Exit_code.Config_error
  | Runner.Connection_failed _ | Runner.Lock_timeout _
  | Runner.Blocked_by_failed_nontx _ | Runner.Sql_execution_failed _
  | Runner.Resolution_failed _ ->
      Exit_code.Runtime_io_error
  | Runner.Checksum_mismatch _ | Runner.Missing_applied_file _ ->
      Exit_code.Drift_or_query_mismatch

let make_error_result ~command ~code ~err_code ~message ?data ?details () =
  let item = { Cli_json.code = err_code; message; details } in
  let envelope = Cli_json.error_envelope ~command ?data ~errors:[ item ] () in
  (code, envelope, [ message ])

let runner_error_result ~command (err : Runner.error) =
  let code = exit_code_of_runner_error err in
  let message = Runner.error_to_string err in
  let item =
    {
      Cli_json.code = Runner.error_code err;
      message;
      details = Runner.error_details_to_yojson err;
    }
  in
  let envelope = Cli_json.error_envelope ~command ~errors:[ item ] () in
  let human_lines = String.split_on_char '\n' message in
  (code, envelope, human_lines)

let read_dotenv_database_url () =
  Project_context.read_dotenv_var ~key:"DATABASE_URL" ()

let resolve_migrations_dir = function
  | Some d when String.length (String.trim d) > 0 -> String.trim d
  | _ -> (
      match Project_context.detect () with
      | Ok ctx -> ctx.migrations_dir
      | Error _ -> Runner.default_config.migrations_dir)

let resolve_database_url ~command db_url_opt =
  let raw_opt =
    match db_url_opt with
    | Some s when String.length (String.trim s) > 0 -> Some (String.trim s)
    | _ -> (
        match Sys.getenv_opt "DATABASE_URL" with
        | Some s when String.length (String.trim s) > 0 -> Some (String.trim s)
        | _ -> read_dotenv_database_url ())
  in
  match raw_opt with
  | None ->
      Error
        (make_error_result ~command ~code:Exit_code.Config_error
           ~err_code:"missing_database_url"
           ~message:
             "Missing database URL: pass --database-url URI, set DATABASE_URL, \
              or define DATABASE_URL in .env."
           ())
  | Some raw -> (
      match Camavel_db.Database_url.parse raw with
      | Error err ->
          Error
            (make_error_result ~command ~code:Exit_code.Config_error
               ~err_code:"invalid_database_url"
               ~message:(Camavel_db.Database_url.error_to_string err)
               ())
      | Ok parsed -> Ok (Camavel_db.Database_url.expose_uri_for_driver parsed))

let parse_optional_pg_url ~command = function
  | None -> Ok None
  | Some raw -> (
      let trimmed = String.trim raw in
      if trimmed = "" then Ok None
      else
        match Camavel_db.Database_url.parse trimmed with
        | Error err ->
            Error
              (make_error_result ~command ~code:Exit_code.Config_error
                 ~err_code:"invalid_database_url"
                 ~message:(Camavel_db.Database_url.error_to_string err)
                 ())
        | Ok parsed -> (
            match Camavel_db.Database_url.dialect parsed with
            | Camavel_db.Dialect.Postgres ->
                Ok (Some (Camavel_db.Database_url.expose_uri_for_driver parsed))
            | Camavel_db.Dialect.Sqlite ->
                Error
                  (make_error_result ~command ~code:Exit_code.Config_error
                     ~err_code:"invalid_database_url"
                     ~message:
                       "--postgres-parity-url requires a PostgreSQL URI \
                        (postgresql://...)."
                     ())))

let run_eio fn =
  Eio_main.run (fun env ->
      Eio.Switch.run (fun sw -> fn ~sw ~env:(env :> Caqti_eio.stdenv)))

(* Shared Cmdliner flags *)
let json_flag =
  Cmdliner.Arg.(
    value & flag
    & info [ "json" ]
        ~doc:"Emit deterministic schemaVersion 1 JSON output on stdout.")

let database_url_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "database-url" ] ~docv:"URI"
        ~doc:
          "Database connection URI (defaults to DATABASE_URL env var or .env).")

let migrations_dir_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "migrations-dir" ] ~docv:"DIR"
        ~doc:
          "Directory containing SQL migration files (defaults to detected \
           project database/migrations).")

let lock_timeout_arg =
  Cmdliner.Arg.(
    value
    & opt int Runner.default_config.lock_timeout_ms
    & info [ "lock-timeout-ms" ] ~docv:"MS"
        ~doc:"Maximum wait in milliseconds to acquire the migration lock.")

let schema_arg =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "schema" ] ~docv:"NAME"
        ~doc:"Optional target PostgreSQL schema (sets search_path).")

(* -------------------------------------------------------------------------- *)
(* 1. camavel migrate                                                         *)
(* -------------------------------------------------------------------------- *)

let migrate_entry : Subcommand_registry.entry =
  let name = "migrate" in
  let synopsis = "Run pending SQL database migrations." in
  let resolve_ver_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "resolve-failed-nontx" ] ~docv:"VERSION"
          ~doc:
            "Resolve a recorded failed_nontx migration using --mark-applied or \
             --delete-record.")
  in
  let mark_applied_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "mark-applied" ]
          ~doc:"Mark the --resolve-failed-nontx version as applied.")
  in
  let delete_record_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "delete-record" ]
          ~doc:
            "Delete the failed_nontx ledger record so the migration can re-run.")
  in
  let action _json db_url_opt migrations_dir_opt lock_timeout_ms target_schema
      resolve_ver mark_applied delete_record =
    let migrations_dir = resolve_migrations_dir migrations_dir_opt in
    let config : Runner.config =
      {
        migrations_dir;
        lock_timeout_ms;
        target_schema;
        advisory_lock_obj_id = None;
      }
    in
    match resolve_ver with
    | None -> (
        if mark_applied || delete_record then
          make_error_result ~command:name ~code:Exit_code.Usage_error
            ~err_code:"invalid_flags"
            ~message:
              "--mark-applied and --delete-record require \
               --resolve-failed-nontx VERSION."
            ()
        else
          match resolve_database_url ~command:name db_url_opt with
          | Error res -> res
          | Ok database_url -> (
              match
                run_eio (fun ~sw ~env ->
                    Runner.up ~sw ~env ~database_url ~config)
              with
              | Error err -> runner_error_result ~command:name err
              | Ok summary ->
                  let data = Runner.apply_summary_data_to_yojson summary in
                  let envelope = Cli_json.ok_envelope ~command:name ~data in
                  let header =
                    Printf.sprintf
                      "Migrated (%s): applied=%d, already_applied=%d, \
                       elapsed=%dms"
                      (Camavel_db.Dialect.to_string summary.dialect)
                      (List.length summary.applied)
                      summary.already_applied_count summary.elapsed_ms
                  in
                  let item_lines =
                    List.map
                      (fun (it : Runner.applied_item) ->
                        Printf.sprintf "  applied %s_%s (%s, %dms)" it.version
                          it.name
                          (Splitter.tx_mode_to_string it.tx_mode)
                          it.execution_ms)
                      summary.applied
                  in
                  (Exit_code.Ok, envelope, header :: item_lines)))
    | Some version -> (
        match (mark_applied, delete_record) with
        | true, true | false, false ->
            make_error_result ~command:name ~code:Exit_code.Usage_error
              ~err_code:"invalid_flags"
              ~message:
                "Specify exactly one of --mark-applied or --delete-record with \
                 --resolve-failed-nontx."
              ()
        | true, false | false, true -> (
            let action =
              if mark_applied then Runner.Mark_applied else Runner.Delete_record
            in
            let action_str =
              if mark_applied then "mark_applied" else "delete_record"
            in
            match resolve_database_url ~command:name db_url_opt with
            | Error res -> res
            | Ok database_url -> (
                match
                  run_eio (fun ~sw ~env ->
                      Runner.resolve_failed_nontx ~sw ~env ~database_url ~config
                        ~version ~action)
                with
                | Error err -> runner_error_result ~command:name err
                | Ok dialect ->
                    let data =
                      `Assoc
                        [
                          ( "dialect",
                            `String (Camavel_db.Dialect.to_string dialect) );
                          ("resolvedVersion", `String version);
                          ("action", `String action_str);
                        ]
                    in
                    let envelope = Cli_json.ok_envelope ~command:name ~data in
                    let line =
                      Printf.sprintf
                        "Resolved failed_nontx migration %s (%s) on %s." version
                        action_str
                        (Camavel_db.Dialect.to_string dialect)
                    in
                    (Exit_code.Ok, envelope, [ line ]))))
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ database_url_arg $ migrations_dir_arg
        $ lock_timeout_arg $ schema_arg $ resolve_ver_arg $ mark_applied_flag
        $ delete_record_flag)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

(* -------------------------------------------------------------------------- *)
(* 2. camavel migrate:status                                                  *)
(* -------------------------------------------------------------------------- *)

let format_status_line (e : Runner.status_entry) =
  let st =
    match e.status with
    | Runner.Applied -> "applied"
    | Runner.Pending -> "pending"
    | Runner.Failed_nontx -> "failed_nontx"
    | Runner.Missing_file -> "missing_file"
    | Runner.Checksum_mismatch _ -> "checksum_mismatch"
  in
  Printf.sprintf "  [%s] %s_%s" st e.version e.name

let migrate_status_entry : Subcommand_registry.entry =
  let name = "migrate:status" in
  let synopsis = "Show applied and pending SQL database migrations." in
  let action _json db_url_opt migrations_dir_opt lock_timeout_ms target_schema =
    let migrations_dir = resolve_migrations_dir migrations_dir_opt in
    let config : Runner.config =
      {
        migrations_dir;
        lock_timeout_ms;
        target_schema;
        advisory_lock_obj_id = None;
      }
    in
    match resolve_database_url ~command:name db_url_opt with
    | Error res -> res
    | Ok database_url -> (
        match
          run_eio (fun ~sw ~env -> Runner.status ~sw ~env ~database_url ~config)
        with
        | Error err -> runner_error_result ~command:name err
        | Ok (dialect, entries) ->
            let data = Runner.status_data_to_yojson ~dialect entries in
            let header =
              Printf.sprintf "Migration status (%s): %d entries"
                (Camavel_db.Dialect.to_string dialect)
                (List.length entries)
            in
            let drift_errors =
              List.filter_map
                (fun (e : Runner.status_entry) ->
                  match e.status with
                  | Runner.Checksum_mismatch { recorded; current } ->
                      let err =
                        Runner.Checksum_mismatch
                          {
                            version = e.version;
                            name = e.name;
                            expected = recorded;
                            actual = current;
                          }
                      in
                      Some
                        {
                          Cli_json.code = Runner.error_code err;
                          message = Runner.error_to_string err;
                          details = Runner.error_details_to_yojson err;
                        }
                  | Runner.Missing_file ->
                      let err =
                        Runner.Missing_applied_file
                          {
                            version = e.version;
                            name = e.name;
                            recorded_checksum = e.checksum_sha256;
                          }
                      in
                      Some
                        {
                          Cli_json.code = Runner.error_code err;
                          message = Runner.error_to_string err;
                          details = Runner.error_details_to_yojson err;
                        }
                  | _ -> None)
                entries
            in
            let nontx_errors =
              List.filter_map
                (fun (e : Runner.status_entry) ->
                  match e.status with
                  | Runner.Failed_nontx ->
                      let err =
                        Runner.Blocked_by_failed_nontx
                          {
                            version = e.version;
                            name = e.name;
                            applied_at = Option.value e.applied_at ~default:"";
                            recovery_commands =
                              Runner.recovery_commands_for ~version:e.version;
                          }
                      in
                      Some
                        {
                          Cli_json.code = Runner.error_code err;
                          message = Runner.error_to_string err;
                          details = Runner.error_details_to_yojson err;
                        }
                  | _ -> None)
                entries
            in
            let human = header :: List.map format_status_line entries in
            if drift_errors <> [] then
              let envelope =
                Cli_json.error_envelope ~command:name ~data ~errors:drift_errors
                  ()
              in
              let err_lines =
                List.map
                  (fun (it : Cli_json.error_item) -> it.message)
                  drift_errors
              in
              (Exit_code.Drift_or_query_mismatch, envelope, human @ err_lines)
            else if nontx_errors <> [] then
              let envelope =
                Cli_json.error_envelope ~command:name ~data ~errors:nontx_errors
                  ()
              in
              let err_lines =
                List.map
                  (fun (it : Cli_json.error_item) -> it.message)
                  nontx_errors
              in
              (Exit_code.Runtime_io_error, envelope, human @ err_lines)
            else
              let envelope = Cli_json.ok_envelope ~command:name ~data in
              (Exit_code.Ok, envelope, human))
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ database_url_arg $ migrations_dir_arg
        $ lock_timeout_arg $ schema_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

(* -------------------------------------------------------------------------- *)
(* 3. camavel migrate:pretend                                                 *)
(* -------------------------------------------------------------------------- *)

let migrate_pretend_entry : Subcommand_registry.entry =
  let name = "migrate:pretend" in
  let synopsis =
    "Preview SQL statements for migrations without applying them."
  in
  let dialect_arg =
    Cmdliner.Arg.(
      value & opt string "postgres"
      & info [ "dialect" ] ~docv:"DIALECT"
          ~doc:"Target SQL dialect (postgres or sqlite).")
  in
  let only_pending_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "only-pending" ]
          ~doc:
            "Compare against schema_migrations on --database-url and show only \
             pending migrations.")
  in
  let action _json dialect_str migrations_dir_opt only_pending db_url_opt
      target_schema =
    let migrations_dir = resolve_migrations_dir migrations_dir_opt in
    match Camavel_db.Dialect.of_string dialect_str with
    | Error msg ->
        make_error_result ~command:name ~code:Exit_code.Usage_error
          ~err_code:"invalid_dialect" ~message:msg ()
    | Ok requested_dialect -> (
        if not only_pending then
          match Runner.pretend ~dialect:requested_dialect ~migrations_dir with
          | Error err -> runner_error_result ~command:name err
          | Ok items ->
              let data =
                Runner.pretend_data_to_yojson ~dialect:requested_dialect items
              in
              let envelope = Cli_json.ok_envelope ~command:name ~data in
              let human =
                List.concat_map
                  (fun ((mf : Runner.migration_file), stmts) ->
                    Printf.sprintf "-- %s_%s (%s, %d statements)" mf.version
                      mf.name
                      (Splitter.tx_mode_to_string mf.tx_mode)
                      (List.length stmts)
                    :: List.map (fun s -> s ^ ";") stmts)
                  items
              in
              (Exit_code.Ok, envelope, human)
        else
          match resolve_database_url ~command:name db_url_opt with
          | Error res -> res
          | Ok database_url -> (
              let config : Runner.config =
                { Runner.default_config with migrations_dir; target_schema }
              in
              match
                run_eio (fun ~sw ~env ->
                    Runner.status ~sw ~env ~database_url ~config)
              with
              | Error err -> runner_error_result ~command:name err
              | Ok (live_dialect, entries) -> (
                  let bad_drift =
                    List.find_opt
                      (fun (e : Runner.status_entry) ->
                        match e.status with
                        | Runner.Checksum_mismatch _ | Runner.Missing_file ->
                            true
                        | _ -> false)
                      entries
                  in
                  match bad_drift with
                  | Some e -> (
                      match e.status with
                      | Runner.Checksum_mismatch { recorded; current } ->
                          runner_error_result ~command:name
                            (Runner.Checksum_mismatch
                               {
                                 version = e.version;
                                 name = e.name;
                                 expected = recorded;
                                 actual = current;
                               })
                      | _ ->
                          runner_error_result ~command:name
                            (Runner.Missing_applied_file
                               {
                                 version = e.version;
                                 name = e.name;
                                 recorded_checksum = e.checksum_sha256;
                               }))
                  | None -> (
                      let bad_nontx =
                        List.find_opt
                          (fun (e : Runner.status_entry) ->
                            e.status = Runner.Failed_nontx)
                          entries
                      in
                      match bad_nontx with
                      | Some e ->
                          runner_error_result ~command:name
                            (Runner.Blocked_by_failed_nontx
                               {
                                 version = e.version;
                                 name = e.name;
                                 applied_at =
                                   Option.value e.applied_at ~default:"";
                                 recovery_commands =
                                   Runner.recovery_commands_for
                                     ~version:e.version;
                               })
                      | None -> (
                          let pending_versions =
                            entries
                            |> List.filter_map (fun (e : Runner.status_entry) ->
                                if e.status = Runner.Pending then Some e.version
                                else None)
                          in
                          match
                            Runner.pretend ~dialect:live_dialect ~migrations_dir
                          with
                          | Error err -> runner_error_result ~command:name err
                          | Ok all_items ->
                              let items =
                                List.filter
                                  (fun ((mf : Runner.migration_file), _) ->
                                    List.mem mf.version pending_versions)
                                  all_items
                              in
                              let data =
                                Runner.pretend_data_to_yojson
                                  ~dialect:live_dialect items
                              in
                              let envelope =
                                Cli_json.ok_envelope ~command:name ~data
                              in
                              let human =
                                List.concat_map
                                  (fun ((mf : Runner.migration_file), stmts) ->
                                    Printf.sprintf
                                      "-- %s_%s (%s, %d statements)" mf.version
                                      mf.name
                                      (Splitter.tx_mode_to_string mf.tx_mode)
                                      (List.length stmts)
                                    :: List.map (fun s -> s ^ ";") stmts)
                                  items
                              in
                              (Exit_code.Ok, envelope, human))))))
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ dialect_arg $ migrations_dir_arg
        $ only_pending_flag $ database_url_arg $ schema_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

(* -------------------------------------------------------------------------- *)
(* 4. camavel migrate:check-drift                                             *)
(* -------------------------------------------------------------------------- *)

let object_kind_label = function
  | Drift.Table -> "table"
  | Drift.Column -> "column"
  | Drift.Primary_key -> "primary_key"
  | Drift.Unique_constraint -> "unique_constraint"
  | Drift.Index -> "index"
  | Drift.Foreign_key -> "foreign_key"
  | Drift.Check_constraint -> "check_constraint"

let format_diff_line (d : Drift.diff_item) =
  Printf.sprintf "  [%s] %s.%s: %s"
    (object_kind_label d.object_kind)
    d.table_name d.object_name d.detail

let migrate_check_drift_entry : Subcommand_registry.entry =
  let name = "migrate:check-drift" in
  let synopsis =
    "Compare live database schema against the expected migration state."
  in
  let pg_parity_url_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "postgres-parity-url" ] ~docv:"URI"
          ~doc:
            "Optional PostgreSQL 16 URI used to verify cross-dialect parity \
             when --database-url targets SQLite 3.")
  in
  let skip_parity_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "skip-dialect-parity" ]
          ~doc:"Skip cross-dialect PostgreSQL vs. SQLite parity verification.")
  in
  let action _json db_url_opt migrations_dir_opt pg_parity_opt skip_parity
      lock_timeout_ms target_schema =
    let migrations_dir = resolve_migrations_dir migrations_dir_opt in
    match resolve_database_url ~command:name db_url_opt with
    | Error res -> res
    | Ok database_url -> (
        match parse_optional_pg_url ~command:name pg_parity_opt with
        | Error res -> res
        | Ok postgres_parity_url -> (
            let config : Runner.config =
              {
                migrations_dir;
                lock_timeout_ms;
                target_schema;
                advisory_lock_obj_id = None;
              }
            in
            match
              run_eio (fun ~sw ~env ->
                  Drift.check ~sw ~env ~database_url ?postgres_parity_url
                    ~check_parity:(not skip_parity) ~config ())
            with
            | Error err -> runner_error_result ~command:name err
            | Ok report ->
                let data = Drift.report_data_to_yojson report in
                let header =
                  Printf.sprintf
                    "migrate:check-drift (%s): matches=%b liveMatches=%b \
                     parityChecked=%b parityMatches=%b"
                    (Camavel_db.Dialect.to_string report.dialect)
                    report.matches report.live_matches
                    report.dialect_parity.checked report.dialect_parity.matches
                in
                if report.matches then
                  let envelope = Cli_json.ok_envelope ~command:name ~data in
                  (Exit_code.Ok, envelope, [ header ])
                else
                  let errors =
                    (if not report.live_matches then
                       [
                         {
                           Cli_json.code = "schema_drift";
                           message =
                             Printf.sprintf
                               "Live %s catalog drifted from applied \
                                migrations (%d difference(s))."
                               (Camavel_db.Dialect.to_string report.dialect)
                               (List.length report.diffs);
                           details =
                             Some
                               (`Assoc
                                  [
                                    ( "diffCount",
                                      `Int (List.length report.diffs) );
                                    ( "diffs",
                                      Yojson.Safe.Util.member "diffs" data );
                                  ]);
                         };
                       ]
                     else [])
                    @
                    if
                      report.dialect_parity.checked
                      && not report.dialect_parity.matches
                    then
                      [
                        {
                          Cli_json.code = "dialect_parity_mismatch";
                          message =
                            Printf.sprintf
                              "Cross-dialect structural parity mismatch \
                               between PostgreSQL 16 and SQLite 3 (%d \
                               difference(s))."
                              (List.length report.dialect_parity.diffs);
                          details =
                            Some
                              (`Assoc
                                 [
                                   ( "diffCount",
                                     `Int
                                       (List.length report.dialect_parity.diffs)
                                   );
                                   ( "diffs",
                                     Yojson.Safe.Util.(
                                       member "dialectParity" data
                                       |> member "diffs") );
                                 ]);
                        };
                      ]
                    else []
                  in
                  let envelope =
                    Cli_json.error_envelope ~command:name ~data ~errors ()
                  in
                  let human =
                    (header :: List.map format_diff_line report.diffs)
                    @ List.map format_diff_line report.dialect_parity.diffs
                  in
                  (Exit_code.Drift_or_query_mismatch, envelope, human)))
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ database_url_arg $ migrations_dir_arg
        $ pg_parity_url_arg $ skip_parity_flag $ lock_timeout_arg $ schema_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

(* -------------------------------------------------------------------------- *)
(* 5. camavel make:migration                                                  *)
(* -------------------------------------------------------------------------- *)

let make_migration_entry : Subcommand_registry.entry =
  let name = "make:migration" in
  let synopsis = "Generate a new timestamped SQL migration file." in
  let migration_name_arg =
    Cmdliner.Arg.(
      required
      & pos 0 (some string) None
      & info [] ~docv:"NAME"
          ~doc:"Migration name (CamelCase, kebab-case, or snake_case).")
  in
  let nontx_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "nontx" ]
          ~doc:"Prepend '-- camavel: transaction=false' on line 1.")
  in
  let sqlite_override_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "sqlite-override" ]
          ~doc:"Also scaffold a companion .sqlite.sql dialect override file.")
  in
  let postgres_override_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "postgres-override" ]
          ~doc:"Also scaffold a companion .postgres.sql dialect override file.")
  in
  let sequential_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "sequential" ]
          ~doc:
            "Emit a 4-digit zero-padded sequential prefix instead of a \
             14-digit UTC timestamp.")
  in
  let action _json migration_name migrations_dir_opt nontx sqlite_override
      postgres_override sequential =
    let migrations_dir = resolve_migrations_dir migrations_dir_opt in
    let opts : Generator.options =
      {
        migrations_dir;
        name = migration_name;
        tx_mode =
          (if nontx then Splitter.Non_transactional else Splitter.Transactional);
        numbering =
          (if sequential then Generator.Sequential else Generator.Utc_timestamp);
        sqlite_override;
        postgres_override;
        now = None;
      }
    in
    match Generator.create opts with
    | Ok generated ->
        let data = Generator.generated_data_to_yojson generated in
        let envelope = Cli_json.ok_envelope ~command:name ~data in
        let lines =
          List.map
            (fun p -> Printf.sprintf "Created %s" p)
            generated.created_files
        in
        (Exit_code.Ok, envelope, lines)
    | Error msg ->
        let is_io = String.starts_with ~prefix:"Failed to" msg in
        let code =
          if is_io then Exit_code.Runtime_io_error else Exit_code.Usage_error
        in
        let err_code =
          if is_io then "io_error" else "invalid_migration_scaffold"
        in
        make_error_result ~command:name ~code ~err_code ~message:msg ()
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ migration_name_arg $ migrations_dir_arg
        $ nontx_flag $ sqlite_override_flag $ postgres_override_flag
        $ sequential_flag)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }

let register_all reg =
  Subcommand_registry.register_or_replace reg migrate_entry;
  Subcommand_registry.register_or_replace reg migrate_status_entry;
  Subcommand_registry.register_or_replace reg migrate_pretend_entry;
  Subcommand_registry.register_or_replace reg migrate_check_drift_entry;
  Subcommand_registry.register_or_replace reg make_migration_entry
