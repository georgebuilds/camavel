(** Project scaffolding subcommand implementing [camavel new] for Vue 3, Melange
    React, and TypeScript React starter profiles. *)

(** {1 Types and operations} *)

type db_profile = Sqlite | Postgres

type options = {
  target_dir : string;
  package_name : string option;
  db : db_profile;
  melange : bool;
  react : bool;
  minimal : bool;
  framework_path : string option;
  force : bool;
  json : bool;
}

val validate_package_slug : string -> (string, string) result
val derive_package_slug : string -> (string, string) result

val setup_framework_vendor :
  target_dir:string -> framework_path:string -> (unit, string) result
(** Validates and populates [<target_dir>/vendor/camavel/] for local monorepo
    builds without creating symlink loops or scanning monorepo apps or
    [node_modules]:
    + Resolves [resolved_fw = Unix.realpath framework_path] and verifies that
      [<resolved_fw>/dune-project] and [<resolved_fw>/packages/camavel/dune]
      exist on disk (returning [Error msg] otherwise).
    + Rejects [target_dir] when [Unix.realpath target_dir] equals [resolved_fw].
    + Creates [<target_dir>/vendor/camavel/] as a directory containing:

    - [dune]: ["(dirs packages)\n"] so Dune inside [<target_dir>] vendors
      strictly the framework libraries under [packages/] and ignores [starter/],
      [starter-melange/], [starter-react/], [drivers/], [pilots/], and [docs/].
    - [dune-project] symlinked to [<resolved_fw>/dune-project].
    - [packages] symlinked to [<resolved_fw>/packages]. *)

val run_new : options -> Exit_code.t * Cli_json.envelope * string list
val subcommand : Subcommand_registry.entry
