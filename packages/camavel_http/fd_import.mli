(** Inherited socket file-descriptor import and readiness signaling for
    zero-drop reloads under [camavel dev]. *)

(** {1 Types and operations} *)

type error =
  | Unsupported_platform
  | Invalid_env_value of { var : string; raw : string }
  | Not_a_valid_fd of { fd_num : int; unix_error : Unix.error }
  | Not_a_socket of { fd_num : int; unix_error : Unix.error }

val default_listen_fd_var : string
(** Equal to ["CAMAVEL_LISTEN_FD"]. *)

val default_ready_fd_var : string
(** Equal to ["CAMAVEL_READY_FD"]. *)

val pp_error : Format.formatter -> error -> unit

val listening_socket_from_env :
  ?var:string -> unit -> (Unix.file_descr option, error) result

val ready_pipe_from_env :
  ?var:string -> unit -> (Unix.file_descr option, error) result

val signal_ready_and_close : Unix.file_descr -> unit
(** Writes ["READY\n"] and closes the readiness pipe descriptor cleanly. *)
