(** Queue worker, failed-job inspection, and retry CLI subcommands. *)

(** {1 API} *)

val parse_queues_csv : string -> (string list, string) result
(** Splits on [','], trims whitespace, deduplicates while preserving
    left-to-right order, rejects empty results, and validates each queue name
    against [^[a-z0-9][a-z0-9_-]{0,63}$]. *)

val work_entry :
  ?in_process_runner:(string list -> int * Yojson.Safe.t * string list) ->
  unit ->
  Subcommand_registry.entry
(** Implements
    [camavel queue:work [--queues default,mail] [--concurrency N] [--once]
     [--max-jobs N] [--poll-interval-ms MS] [--lease-s S] [--drain-timeout-s S]
     [--worker-id ID] [--no-listen] [--ready-file PATH] [--database-url URI]
     [--app-bin PATH] [--json]]. Spawns [app_bin --camavel-queue-work ...] with
    [Native_env] library paths, installs [SIGTERM]/[SIGINT] signal forwarders to
    the child PID while retrying [Unix.waitpid] across [Unix.EINTR], and relays
    the resulting [Cli_json.envelope]. *)

val failed_entry : unit -> Subcommand_registry.entry
(** Implements
    [camavel queue:failed [--queue Q] [--limit N] [--database-url URI] [--json]]
    directly over [Camavel_db.Failed_jobs.list]. *)

val retry_entry : unit -> Subcommand_registry.entry
(** Implements
    [camavel queue:retry (<id> | --all) [--queue Q] [--max-attempts N]
     [--database-url URI] [--json]] directly over
    [Camavel_db.Failed_jobs.{retry_one,retry_all}]. *)

val register_all : Subcommand_registry.t -> unit
