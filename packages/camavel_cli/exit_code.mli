(** Stable semantic exit codes (0 through 5) and default error code mapping for
    [camavel] CLI commands. *)

(** {1 Types and operations} *)

type t =
  | Ok  (** 0: Command succeeded *)
  | Validation_failed  (** 1: Check, validation, or assertion failure *)
  | Usage_error
      (** 2: Invalid CLI flags, unknown command, or unimplemented slot *)
  | Config_error  (** 3: Missing or invalid .env / environment configuration *)
  | Runtime_io_error
      (** 4: Database connection, socket, or filesystem I/O failure *)
  | Drift_or_query_mismatch
      (** 5: Schema drift or db:check query-catalog mismatch *)

val to_int : t -> int
val of_int : int -> t
val default_error_code : t -> string
