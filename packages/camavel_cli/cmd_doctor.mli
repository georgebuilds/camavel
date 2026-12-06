(** Cmdliner subcommand implementing [camavel doctor] local toolchain and native
    library diagnostics. *)

(** {1 Types and operations} *)

type check_status = Pass | Warn | Fail

type check_result = {
  id : string;
  label : string;
  required : bool;
  status : check_status;
  detected : string option;
  expected : string;
  remediation : string option;
}

type probe_runner = {
  which : string -> string option;
  capture_line : string -> string list -> string option;
  is_macos : bool;
  native_resolution : Native_env.resolution;
  stublibs_dir : string option;
  file_exists : string -> bool;
}

val default_probe_runner : unit -> probe_runner

val evaluate :
  runner:probe_runner ->
  require_postgres:bool ->
  Exit_code.t * Cli_json.envelope * string list

val evaluate_for_project :
  require_melange:bool ->
  runner:probe_runner ->
  require_postgres:bool ->
  Exit_code.t * Cli_json.envelope * string list

val subcommand : Subcommand_registry.entry
