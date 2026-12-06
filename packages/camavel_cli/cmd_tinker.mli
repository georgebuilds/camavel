(** Interactive REPL launcher implementing [camavel tinker]. *)

(** {1 Types and operations} *)

type options = {
  root_override : string option;
  eval_expr : string option;
  json : bool;
}

val run_tinker : options -> Exit_code.t * Cli_json.envelope * string list
val subcommand : Subcommand_registry.entry
