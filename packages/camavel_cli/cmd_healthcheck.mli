(** Container-native HTTP liveness and readiness probe subcommand implementing
    [camavel healthcheck]. *)

(** {1 Types and operations} *)

type probe_kind = Liveness | Readiness

val run_probe :
  net:[ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  url:string ->
  timeout_s:float ->
  Exit_code.t * Cli_json.envelope * string list
(** Performs a bounded HTTP/1.1 [GET] with [Connection: close] and
    [User-Agent: camavel-healthcheck/1]. Returns:
    - [Exit_code.Ok] (0) on HTTP [200]
    - [Exit_code.Validation_failed] (1) on non-200 HTTP response (e.g. [503])
    - [Exit_code.Usage_error] (2) on malformed URL or flags
    - [Exit_code.Runtime_io_error] (4) on socket connection failure or timeout
*)

val subcommand : Subcommand_registry.entry
