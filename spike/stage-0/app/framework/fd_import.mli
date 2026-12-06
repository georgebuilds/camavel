type error =
  | Unsupported_platform
  | Invalid_env_value of { var : string; raw : string }
  | Not_a_valid_fd of { fd_num : int; unix_error : Unix.error }
  | Not_a_socket of { fd_num : int; unix_error : Unix.error }

val pp_error : Format.formatter -> error -> unit

(** Parse an integer file descriptor from an environment variable (such as
    LARAVEL_ML_LISTEN_FD), validate that it refers to an open socket via
    Unix.getsockname, and return it as a Unix.file_descr. Returns Ok None
    when the environment variable is unset or empty. *)
val listening_socket_from_env :
  string -> (Unix.file_descr option, error) result

(** Parse and validate a writable pipe descriptor (LARAVEL_ML_READY_FD)
    via Unix.fstat. Returns Ok None when unset or empty. *)
val ready_pipe_from_env :
  string -> (Unix.file_descr option, error) result

(** Write "READY\n" to the readiness pipe and close it cleanly. *)
val signal_ready_and_close : Unix.file_descr -> unit
