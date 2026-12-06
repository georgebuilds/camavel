(** Application binary discovery and subprocess execution helpers for
    project-delegated CLI commands. *)

(** {1 API} *)

val resolve_app_binary : ?app_bin:string -> unit -> (string, string) result
(** Checks explicit [~app_bin], then [CAMAVEL_APP_BIN], then project [_build]
    candidates when [dune-project] is present, and finally container fallback
    paths ["./bin/main.exe"] and ["/usr/local/bin/camavel-web"]. *)

val run_app_json :
  app_bin:string -> args:string list -> (int * Yojson.Safe.t, string) result

val exec_app_subcommand :
  app_bin:string -> flag:string -> args:string list -> 'a
(** Replaces the current [camavel] process image via [Unix.execve] with
    [app_bin :: flag :: args] (for long-running [queue:work] and [schedule:work]
    processes) so [SIGTERM] and [SIGKILL] reach the Eio runtime directly without
    an intermediate child wrapper. *)
