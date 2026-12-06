(** Deterministic Eio mock clock and isolated [Camavel.Env.t] test fixtures. *)

(** {1 Types and operations} *)

type harness = {
  env : Camavel.Env.t;
  mock_clock : Eio_mock.Clock.t;
  mock_net : Eio_mock.Net.t;
  mail_fake : Camavel.Mail.Fake.handle;
  storage_fake : Camavel.Storage.Fake.handle;
  temp_dir : Eio.Fs.dir_ty Eio.Path.t;
}

val with_mock_env :
  ?initial_time:float ->
  ?config:Camavel.Config.t ->
  ?sessions:Camavel_http.Session.Store.t ->
  ?db:Camavel_db.Pool.t ->
  (harness -> 'a) ->
  'a
(** Enters an isolated Eio scheduler/switch if not already inside one, seeds
    [Eio_mock.Clock.t] at [initial_time] (default [1_700_000_000.0]), creates
    [Eio_mock.Net.t] and an [Eio.Executor_pool.t] backed by
    [Eio_mock.Domain_manager.create ()], provisions a clean temporary directory
    removed on exit, and wires [Mail.Fake], [Storage.Fake], and
    [Cache.in_memory] against [mock_clock]. *)

val now : harness -> float
val set_clock : harness -> float -> unit
val advance_clock : harness -> float -> unit
