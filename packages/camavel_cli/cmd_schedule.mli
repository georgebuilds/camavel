(** Scheduler inspection and runner CLI subcommands ([schedule:list],
    [schedule:run], and [schedule:work]). *)

(** {1 API} *)

val list_command_name : string
val run_command_name : string
val work_command_name : string

val run_list_in_process :
  registry:Camavel.Schedule.Registry.t ->
  default_tz:Camavel.Schedule.Timezone.t ->
  ?now_raw:string ->
  unit ->
  Exit_code.t * Cli_json.envelope * string list

val run_tick_in_process :
  env:Camavel.Env.t ->
  registry:Camavel.Schedule.Registry.t ->
  ?now_raw:string ->
  ?max_concurrency:int ->
  unit ->
  Exit_code.t * Cli_json.envelope * string list

val make_list_entry : unit -> Subcommand_registry.entry
(** [camavel schedule:list [--now ISO8601] [--app-bin PATH] [--json]]. *)

val make_run_entry : unit -> Subcommand_registry.entry
(** [camavel schedule:run [--now ISO8601] [--max-concurrency N] [--database-url
     URI] [--app-bin PATH] [--json]]. *)

val make_work_entry : unit -> Subcommand_registry.entry
(** [camavel schedule:work [--poll-interval-ms 1000] [--drain-timeout 30.0]
     [--max-concurrency N] [--database-url URI] [--ready-file PATH] [--app-bin
     PATH] [--json]]. *)

val register_all : Subcommand_registry.t -> unit
