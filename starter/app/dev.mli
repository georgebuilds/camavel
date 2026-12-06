(** Starter-scoped REPL helpers loading [Starter_app.Config.t] alongside
    [Camavel.Env.t]. Preloaded as [Dev] by [camavel tinker]. *)

val with_env :
  ?dotenv_path:string ->
  ?database_url:string ->
  (Config.t * Camavel.Env.t -> 'a) ->
  'a

val with_tx :
  ?dotenv_path:string -> ?database_url:string -> (Camavel_db.Tx.t -> 'a) -> 'a
