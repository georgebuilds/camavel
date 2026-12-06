(** Interactive REPL helpers for [camavel tinker] and [dune utop]. Evaluating
    this module does not perform any top-level I/O, environment parsing, or
    socket/database connection setup. *)

(** {1 API} *)

val with_env :
  ?dotenv_path:string -> ?database_url:string -> (Env.t -> 'a) -> 'a
(** Enters an [Eio_main.run] + [Eio.Switch.run] scope, loads [Config.load]
    (applying optional [?dotenv_path] and [?database_url] overrides and setting
    default [DB_APPLICATION_NAME="camavel_tinker"]), initializes
    [Env.with_live], executes [fn env], and drains [env.db] inside [Fun.protect]
    with a 3.0s timeout so interactive REPL calls do not leak database sessions.
    Raises [Invalid_argument] with formatted [Config.Boot_error.to_human_string]
    if configuration decoding fails. *)

val with_tx :
  ?dotenv_path:string -> ?database_url:string -> (Camavel_db.Tx.t -> 'a) -> 'a
(** Convenience wrapper around [with_env] that opens a cancellation-safe
    [Camavel_db.Tx.transaction] and commits on normal return or rolls back on
    any raised exception. *)
