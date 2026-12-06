(** Run an interactive block with a fully initialized App.Env.t inside an
    Eio_main.run switch, automatically calling Db.Pool.drain before returning
    so REPL sessions do not leak database connections. *)
val with_env :
  ?database_url:string ->
  (Env.t -> 'a) ->
  'a

(** Convenience wrapper that opens a cancellation-safe Db.Tx.t transaction
    inside with_env and rolls back cleanly on any raised exception. *)
val with_tx :
  ?database_url:string ->
  (Framework.Db.Tx.t -> 'a) ->
  'a
