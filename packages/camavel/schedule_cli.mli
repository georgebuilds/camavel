(** Application entry points for [schedule:list], [schedule:run], and
    [schedule:work] CLI invocations. *)

(** {1 API} *)

val run_list_from_argv :
  argv:string array ->
  build_registry:(unit -> Schedule.Registry.t) ->
  unit ->
  int
(** Handles [--camavel-schedule-list [--now ISO8601] [--json]] inside an
    application executable and emits deterministic [schemaVersion: 1] JSON. *)

val run_tick_from_argv :
  argv:string array ->
  build_registry:(unit -> Schedule.Registry.t) ->
  ?make_mail:Env.mail_factory ->
  unit ->
  int
(** Handles
    [--camavel-schedule-run [--now ISO8601] [--max-concurrency N]
     [--database-url URI] [--json]] inside an application executable.
    [make_mail] supplies the mail transport for scheduled tasks; see
    {!Worker_cli.run_from_argv}. *)

val run_work_from_argv :
  argv:string array ->
  build_registry:(unit -> Schedule.Registry.t) ->
  ?make_mail:Env.mail_factory ->
  unit ->
  int
(** Handles
    [--camavel-schedule-work [--poll-interval-ms N] [--drain-timeout S]
     [--max-concurrency N] [--database-url URI] [--ready-file PATH] [--json]]
    inside an application executable, installing
    [Shutdown.with_graceful_shutdown] for clean [SIGTERM]/[SIGINT] drain. *)
