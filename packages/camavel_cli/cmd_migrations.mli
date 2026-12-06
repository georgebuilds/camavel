(** Cmdliner subcommand implementations for [migrate], [migrate:status],
    [migrate:pretend], [migrate:check-drift], and [make:migration]. *)

(** {1 API} *)

val exit_code_of_runner_error : Camavel_migrations.Runner.error -> Exit_code.t
(** Maps:
    - [Invalid_migration_dir] -> [Exit_code.Usage_error] (2)
    - [Invalid_database_url] -> [Exit_code.Config_error] (3)
    - [Connection_failed | Lock_timeout | Blocked_by_failed_nontx |
       Sql_execution_failed | Resolution_failed] -> [Exit_code.Runtime_io_error]
      (4)
    - [Checksum_mismatch | Missing_applied_file] ->
      [Exit_code.Drift_or_query_mismatch] (5) *)

val migrate_entry : Subcommand_registry.entry
val migrate_status_entry : Subcommand_registry.entry
val migrate_pretend_entry : Subcommand_registry.entry
val migrate_check_drift_entry : Subcommand_registry.entry
val make_migration_entry : Subcommand_registry.entry

val register_all : Subcommand_registry.t -> unit
(** Calls [Subcommand_registry.register_or_replace] for all five entries. *)
