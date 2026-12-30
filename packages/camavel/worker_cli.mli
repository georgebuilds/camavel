(** Application entry point for [queue:work] worker process invocations. *)

(** {1 API} *)

val run_from_argv :
  argv:string array ->
  build_registry:(Env.t -> Camavel_db.Jobs.Registry.t) ->
  ?around_handler:
    (Camavel_db.Jobs.job_record ->
    (unit -> (unit, string) result) ->
    (unit, string) result) ->
  ?on_job_event:(Camavel_db.Worker.job_event -> unit) ->
  ?make_mail:Env.mail_factory ->
  unit ->
  int
(** Parses [--camavel-queue-work] options ([--database-url], [--queues],
    [--concurrency], [--once], [--max-jobs], [--poll-interval-ms], [--lease-s],
    [--drain-timeout-s], [--worker-id], [--no-listen], [--ready-file PATH],
    [--json]), loads [Config.t] (overriding [database_url] when [--database-url]
    is given), installs [Shutdown.with_graceful_shutdown], opens [Env.with_live]
    with [max_size = max config.db_pool_max_size (concurrency + 2)], runs
    [Camavel_db.Worker.run], drains [env.db], emits deterministic
    [schemaVersion: 1] JSON on stdout when [--json] is passed (or human summary
    lines otherwise), and returns standard Camavel CLI exit codes [0..4].
    [make_mail] supplies the worker's mail transport; without it, a production
    worker exits [3] unless mail capture is explicitly allowed. *)
