val run_in_process :
  output_dir:string ->
  fixtures_dir:string ->
  check:bool ->
  contracts:Camavel_shared.Contract.any list ->
  routes:Camavel_shared.Route.Meta.t list ->
  Exit_code.t * Cli_json.envelope * string list

val entry :
  ?contracts:Camavel_shared.Contract.any list ->
  ?routes:Camavel_shared.Route.Meta.t list ->
  unit ->
  Subcommand_registry.entry
