(* MIT License. Cmdliner subcommand [camavel config:check [--env ENV]
   [--dotenv PATH] [--public-dir DIR] [--allow-chaos-probes] [--json]]. *)

val evaluate_from_env :
  ?env_override:string ->
  ?dotenv_path:string ->
  ?public_dir:string ->
  ?allow_chaos_probes:bool ->
  ?process_env:(string -> string option) ->
  unit ->
  Exit_code.t * Cli_json.envelope * string list
(** Returns:
    - [Exit_code.Ok] (0) when [report.ok = true]
    - [Exit_code.Usage_error] (2) when [--env] names an unknown environment
    - [Exit_code.Config_error] (3) when any boot issue or [Fail] check is
      present *)

val subcommand : Subcommand_registry.entry
