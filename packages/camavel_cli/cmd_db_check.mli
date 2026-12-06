(** Cmdliner subcommand implementing [camavel db:check] live query verification.
*)

(** {1 API} *)

val run_in_process :
  database_url:string ->
  ?sqlite_url:string ->
  entries:Camavel_db.Query_registry.entry list ->
  unit ->
  Exit_code.t * Cli_json.envelope * string list

val entry :
  ?entries:Camavel_db.Query_registry.entry list ->
  unit ->
  Subcommand_registry.entry
(** Implements
    [camavel db:check [--database-url URI] [--sqlite-url URI] [--app-bin PATH]
     [--json]]. *)
