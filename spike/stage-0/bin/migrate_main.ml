open Cmdliner
module Migrations = App.Framework.Migrations
module Ddl = App.Framework.Ddl
module Db = App.Framework.Db
module Db_check = App.Framework.Db_check

let force_link_query_modules () =
  let _ = App.Framework.Jobs.Registry.create in
  let _ = App.Jobs.Notify_post_published.spec in
  let _ = App.Framework.Session.cookie_name in
  let _ = App.Models.Accounts.find_by_email in
  let _ = App.Models.Publishing.list_posts in
  ()

let emit_json json =
  print_endline (Yojson.Safe.to_string json);
  flush stdout

let error_kind_of_migration_error = function
  | Migrations.Lock_timeout _ -> "lock_timeout"
  | Checksum_mismatch _ -> "checksum_mismatch"
  | Blocked_by_failed_nontx _ -> "blocked_by_failed_nontx"
  | Invalid_migration_dir _ -> "invalid_migration_dir"
  | Sql_execution_failed _ -> "sql_execution_failed"
  | Connection_failed _ -> "connection_failed"

let migration_error_to_yojson ~command err =
  let base =
    [
      "schemaVersion", `Int 1;
      "command", `String command;
      "ok", `Bool false;
      "errorKind", `String (error_kind_of_migration_error err);
      "message", `String (Migrations.error_to_string err);
    ]
  in
  let extra =
    match err with
    | Migrations.Checksum_mismatch { version; name; expected; actual } ->
        [
          "version", `String version;
          "name", `String name;
          "expectedChecksumSha256", `String expected;
          "actualChecksumSha256", `String actual;
        ]
    | Blocked_by_failed_nontx { version; name; applied_at } ->
        [
          "version", `String version;
          "name", `String name;
          "appliedAt", `String applied_at;
        ]
    | Lock_timeout { lock_key; timeout_ms } ->
        [
          "lockKey", `String (Int64.to_string lock_key);
          "timeoutMs", `Int timeout_ms;
        ]
    | _ -> []
  in
  `Assoc (base @ extra)

let resolve_database_url ~command ~json opt_url =
  match opt_url with
  | Some s when String.trim s <> "" -> Ok (Uri.of_string (String.trim s))
  | _ -> (
      match Sys.getenv_opt "DATABASE_URL" with
      | Some s when String.trim s <> "" -> Ok (Uri.of_string (String.trim s))
      | _ ->
          let msg =
            "Missing --database-url argument and DATABASE_URL environment variable"
          in
          prerr_endline msg;
          if json then
            emit_json
              (`Assoc
                [
                  "schemaVersion", `Int 1;
                  "command", `String command;
                  "ok", `Bool false;
                  "errorKind", `String "invalid_args";
                  "message", `String msg;
                ]);
          Error 2)

let handle_up database_url migrations_dir lock_timeout_ms advisory_lock_key json
    =
  match resolve_database_url ~command:"up" ~json database_url with
  | Error code -> code
  | Ok uri ->
      let config : Migrations.config =
        { migrations_dir; lock_timeout_ms; advisory_lock_key }
      in
      let res =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        Migrations.up ~sw ~env:(env :> Caqti_eio.stdenv) ~database_url:uri
          ~config
      in
      (match res with
       | Ok summary ->
           if json then
             emit_json (Migrations.apply_summary_to_yojson summary)
           else
             Printf.printf
               "Applied %d migration(s) (%d already applied) on %s in %d ms%s\n"
               (List.length summary.applied_versions)
               summary.already_applied_count
               (Migrations.dialect_to_string summary.dialect)
               summary.elapsed_ms
               (if summary.applied_versions = [] then
                  ""
                else
                  ": " ^ String.concat ", " summary.applied_versions);
           0
       | Error err ->
           prerr_endline (Migrations.error_to_string err);
           if json then emit_json (migration_error_to_yojson ~command:"up" err);
           Migrations.exit_code_of_error err)

let handle_status database_url migrations_dir lock_timeout_ms json =
  match resolve_database_url ~command:"status" ~json database_url with
  | Error code -> code
  | Ok uri -> (
      match Migrations.dialect_of_database_url uri with
      | Error err ->
          prerr_endline (Migrations.error_to_string err);
          if json then
            emit_json (migration_error_to_yojson ~command:"status" err);
          Migrations.exit_code_of_error err
      | Ok dialect ->
          let config : Migrations.config =
            { migrations_dir; lock_timeout_ms; advisory_lock_key = None }
          in
          let res =
            Eio_main.run @@ fun env ->
            Eio.Switch.run @@ fun sw ->
            Migrations.status ~sw ~env:(env :> Caqti_eio.stdenv)
              ~database_url:uri ~config
          in
          (match res with
           | Error err ->
               prerr_endline (Migrations.error_to_string err);
               if json then
                 emit_json (migration_error_to_yojson ~command:"status" err);
               Migrations.exit_code_of_error err
           | Ok entries ->
               let has_checksum_mismatch =
                 List.exists
                   (fun (e : Migrations.status_entry) ->
                     match e.status with
                     | Checksum_mismatch { recorded; current } ->
                         Printf.eprintf
                           "Checksum mismatch for %s_%s: recorded=%s current=%s\n%!"
                           e.version e.name recorded current;
                         true
                     | _ -> false)
                   entries
               in
               let has_failed_nontx =
                 List.exists
                   (fun (e : Migrations.status_entry) ->
                     e.status = Migrations.Failed_nontx)
                   entries
               in
               if json then
                 emit_json (Migrations.status_to_yojson ~dialect entries)
               else (
                 Printf.printf "Migration status (%s):\n"
                   (Migrations.dialect_to_string dialect);
                 List.iter
                   (fun (e : Migrations.status_entry) ->
                     let st =
                       match e.status with
                       | Applied -> "applied"
                       | Pending -> "pending"
                       | Failed_nontx -> "failed_nontx"
                       | Checksum_mismatch { recorded; current } ->
                           Printf.sprintf
                             "checksum_mismatch (recorded=%s current=%s)"
                             recorded current
                       | Missing_file -> "missing_file"
                     in
                     Printf.printf "  %s  %-38s  %s\n" e.version e.name st)
                   entries);
               if has_checksum_mismatch then
                 3
               else if has_failed_nontx then
                 4
               else
                 0))

let handle_pretend dialect_str source_str migrations_dir =
  let dialect_res =
    match String.lowercase_ascii (String.trim dialect_str) with
    | "postgres" | "postgresql" | "pg" -> Ok Migrations.Postgres
    | "sqlite" | "sqlite3" -> Ok Migrations.Sqlite
    | other -> Error ("Unsupported --dialect value: " ^ other)
  in
  let source_res =
    match String.lowercase_ascii (String.trim source_str) with
    | "sql" -> Ok `Sql
    | "ddl" -> Ok `Ddl
    | other -> Error ("Unsupported --source value: " ^ other)
  in
  match dialect_res, source_res with
  | Error msg, _ | _, Error msg ->
      prerr_endline msg;
      2
  | Ok dialect, Ok `Sql -> (
      match Migrations.pretend ~dialect ~migrations_dir with
      | Error err ->
          prerr_endline (Migrations.error_to_string err);
          Migrations.exit_code_of_error err
      | Ok items ->
          List.iter
            (fun ((mf : Migrations.migration_file), _stmts) ->
              let mode_s =
                match mf.tx_mode with
                | Transactional -> "transactional"
                | Non_transactional -> "non_transactional"
              in
              Printf.printf "-- === %s_%s (%s) ===\n%s\n" mf.version mf.name
                mode_s (String.trim mf.sql))
            items;
          0)
  | Ok dialect, Ok `Ddl ->
      List.iter
        (fun (m : Ddl.migration) ->
          let mf = Ddl.to_migration_file ~dialect m in
          let mode_s =
            match mf.tx_mode with
            | Transactional -> "transactional"
            | Non_transactional -> "non_transactional"
          in
          Printf.printf "-- === %s_%s (%s) ===\n%s\n" mf.version mf.name mode_s
            (String.trim mf.sql))
        Ddl.starter_migrations;
      0

let handle_resolve database_url version mark_applied delete_record
    lock_timeout_ms advisory_lock_key json =
  match mark_applied, delete_record with
  | true, true | false, false ->
      let msg =
        "Exactly one of --mark-applied or --delete-record must be specified"
      in
      prerr_endline msg;
      if json then
        emit_json
          (`Assoc
            [
              "schemaVersion", `Int 1;
              "command", `String "resolve";
              "ok", `Bool false;
              "errorKind", `String "invalid_args";
              "message", `String msg;
            ]);
      2
  | _ -> (
      let action = if mark_applied then `Mark_applied else `Delete_record in
      let action_name =
        if mark_applied then "mark_applied" else "delete_record"
      in
      match resolve_database_url ~command:"resolve" ~json database_url with
      | Error code -> code
      | Ok uri ->
          let config : Migrations.config =
            {
              migrations_dir = "database/migrations";
              lock_timeout_ms;
              advisory_lock_key;
            }
          in
          let res =
            Eio_main.run @@ fun env ->
            Eio.Switch.run @@ fun sw ->
            Migrations.resolve_failed_nontx ~sw ~env:(env :> Caqti_eio.stdenv)
              ~database_url:uri ~config ~version ~action
          in
          (match res with
           | Ok () ->
               if json then
                 emit_json
                   (`Assoc
                     [
                       "schemaVersion", `Int 1;
                       "command", `String "resolve";
                       "ok", `Bool true;
                       "version", `String version;
                       "action", `String action_name;
                     ])
               else
                 Printf.printf "Resolved failed_nontx migration %s (%s)\n"
                   version action_name;
               0
           | Error err ->
               prerr_endline (Migrations.error_to_string err);
               if json then
                 emit_json (migration_error_to_yojson ~command:"resolve" err);
               Migrations.exit_code_of_error err))

let handle_check_drift database_url migrations_dir lock_timeout_ms json =
  match resolve_database_url ~command:"check-drift" ~json database_url with
  | Error code -> code
  | Ok uri ->
      let config : Migrations.config =
        { migrations_dir; lock_timeout_ms; advisory_lock_key = None }
      in
      let res =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        Migrations.check_drift ~sw ~env:(env :> Caqti_eio.stdenv)
          ~database_url:uri ~config
      in
      (match res with
       | Error err ->
           prerr_endline (Migrations.error_to_string err);
           if json then
             emit_json (migration_error_to_yojson ~command:"check-drift" err);
           Migrations.exit_code_of_error err
       | Ok report ->
           if json then
             emit_json (Migrations.drift_report_to_yojson report)
           else if report.matches then
             Printf.printf "Schema matches fresh reference (%s): %s\n"
               (Migrations.dialect_to_string report.dialect)
               report.live_fingerprint
           else (
             Printf.printf
               "Schema drift detected (%s): live=%s expected=%s (%d diff(s))\n"
               (Migrations.dialect_to_string report.dialect)
               report.live_fingerprint report.expected_fingerprint
               (List.length report.diffs);
             List.iter
               (fun (d : Migrations.drift_diff) ->
                 Printf.printf "  - %s.%s: %s\n" d.table_name d.object_name
                   d.detail)
               report.diffs);
           if report.matches then 0 else 5)

let handle_db_check database_url sqlite_url_opt json =
  force_link_query_modules ();
  match resolve_database_url ~command:"db-check" ~json database_url with
  | Error code -> code
  | Ok pg_uri -> (
      let sqlite_url =
        Option.map (fun s -> Uri.of_string (String.trim s)) sqlite_url_opt
      in
      let entries = Db.Query_registry.all () in
      let res = Db_check.run ~database_url:pg_uri ?sqlite_url ~entries () in
      match res with
      | Error msg ->
          prerr_endline msg;
          if json then
            emit_json
              (`Assoc
                [
                  "schemaVersion", `Int 1;
                  "command", `String "db-check";
                  "passed", `Bool false;
                  "error", `String msg;
                ]);
          1
      | Ok report ->
          if json then
            emit_json (Db_check.report_to_yojson report)
          else (
            Printf.printf
              "db-check: passed=%b checked=%d skipped=%d failed=%d sqlite_checked=%d\n"
              report.passed report.checked_count report.skipped_count
              report.failed_count report.sqlite_checked_count;
            List.iter
              (fun (r : Db_check.query_check_result) ->
                if not r.passed then (
                  Printf.eprintf "FAIL %s (%s):\n" r.name r.module_path;
                  List.iter
                    (fun (i : Db_check.check_issue) ->
                      Printf.eprintf "  - %s\n" i.message)
                    r.issues))
              report.results);
          if report.passed then 0 else 5)

(* Shared CLI options *)

let database_url_arg =
  let doc =
    "Database connection URI (postgresql:// or sqlite3://). Falls back to DATABASE_URL."
  in
  Arg.(value & opt (some string) None & info [ "database-url" ] ~docv:"URI" ~doc)

let sqlite_url_arg =
  let doc = "Optional SQLite database URI for syntax and binding verification." in
  Arg.(value & opt (some string) None & info [ "sqlite-url" ] ~docv:"URI" ~doc)

let migrations_dir_arg =
  let doc = "Path to the SQL migrations directory." in
  Arg.(
    value
    & opt string "database/migrations"
    & info [ "migrations-dir" ] ~docv:"DIR" ~doc)

let lock_timeout_ms_arg =
  let doc = "Exclusive migration lock timeout in milliseconds." in
  Arg.(
    value
    & opt int 15000
    & info [ "lock-timeout-ms" ] ~docv:"MS" ~doc)

let advisory_lock_key_arg =
  let doc = "Optional explicit 64-bit PostgreSQL advisory lock key override." in
  Arg.(
    value
    & opt (some int64) None
    & info [ "advisory-lock-key" ] ~docv:"INT64" ~doc)

let json_arg =
  let doc = "Emit a single schemaVersion 1 JSON payload on stdout." in
  Arg.(value & flag & info [ "json" ] ~doc)

let dialect_arg =
  let doc = "Target SQL dialect (postgres or sqlite)." in
  Arg.(value & opt string "postgres" & info [ "dialect" ] ~docv:"DIALECT" ~doc)

let source_arg =
  let doc = "Migration source for pretend rendering (sql or ddl)." in
  Arg.(value & opt string "sql" & info [ "source" ] ~docv:"SOURCE" ~doc)

let version_arg =
  let doc = "Migration version to resolve (for example 0006)." in
  Arg.(required & opt (some string) None & info [ "version" ] ~docv:"VER" ~doc)

let mark_applied_arg =
  let doc = "Mark a failed_nontx migration as applied after manual completion." in
  Arg.(value & flag & info [ "mark-applied" ] ~doc)

let delete_record_arg =
  let doc = "Delete a failed_nontx ledger record so the migration can re-run." in
  Arg.(value & flag & info [ "delete-record" ] ~doc)

(* Subcommands *)

let up_cmd =
  let info = Cmd.info "up" ~doc:"Apply pending migrations under exclusive lock." in
  Cmd.v info
    Term.(
      const handle_up $ database_url_arg $ migrations_dir_arg
      $ lock_timeout_ms_arg $ advisory_lock_key_arg $ json_arg)

let status_cmd =
  let info =
    Cmd.info "status" ~doc:"Inspect migration ledger and checksum status."
  in
  Cmd.v info
    Term.(
      const handle_status $ database_url_arg $ migrations_dir_arg
      $ lock_timeout_ms_arg $ json_arg)

let pretend_cmd =
  let info =
    Cmd.info "pretend"
      ~doc:"Render ordered migration SQL to stdout without connecting."
  in
  Cmd.v info Term.(const handle_pretend $ dialect_arg $ source_arg $ migrations_dir_arg)

let resolve_cmd =
  let info =
    Cmd.info "resolve"
      ~doc:"Resolve a failed_nontx ledger entry by marking applied or deleting."
  in
  Cmd.v info
    Term.(
      const handle_resolve $ database_url_arg $ version_arg $ mark_applied_arg
      $ delete_record_arg $ lock_timeout_ms_arg $ advisory_lock_key_arg
      $ json_arg)

let check_drift_cmd =
  let info =
    Cmd.info "check-drift"
      ~doc:"Compare live database catalog against a freshly migrated reference."
  in
  Cmd.v info
    Term.(
      const handle_check_drift $ database_url_arg $ migrations_dir_arg
      $ lock_timeout_ms_arg $ json_arg)

let db_check_cmd =
  let info =
    Cmd.info "db-check"
      ~doc:"Verify registered Caqti queries via PostgreSQL PREPARE and optional SQLite check."
  in
  Cmd.v info
    Term.(const handle_db_check $ database_url_arg $ sqlite_url_arg $ json_arg)

let root_cmd =
  let info =
    Cmd.info "spike-migrate"
      ~doc:"Database migration runner, schema-drift checker, and query verifier."
  in
  Cmd.group info
    [ up_cmd; status_cmd; pretend_cmd; resolve_cmd; check_drift_cmd; db_check_cmd ]

let () =
  let code = Cmd.eval' root_cmd in
  exit (if code = Cmd.Exit.cli_error then 2 else code)
