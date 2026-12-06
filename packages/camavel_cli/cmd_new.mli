(** Project scaffolding subcommand implementing [camavel new] for Vue 3 and
    Melange React starter profiles. *)

(** {1 Types and operations} *)

type db_profile = Sqlite | Postgres

type options = {
  target_dir : string;
  package_name : string option;
  db : db_profile;
  melange : bool;
  framework_path : string option;
  force : bool;
  json : bool;
}

val validate_package_slug : string -> (string, string) result
val derive_package_slug : string -> (string, string) result
val run_new : options -> Exit_code.t * Cli_json.envelope * string list
val subcommand : Subcommand_registry.entry
