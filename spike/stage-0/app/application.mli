val default_render_root : Framework.Inertia.Root_props.t -> string

val make_inertia_config :
  ?render_root:(Framework.Inertia.Root_props.t -> string) ->
  config:Config.t ->
  asset_version:string Atomic.t ->
  unit ->
  Framework.Inertia.Config.t

val with_env :
  sw:Eio.Switch.t ->
  stdenv:Eio_unix.Stdenv.base ->
  ?config:Config.t ->
  ?render_root:(Framework.Inertia.Root_props.t -> string) ->
  (Env.t -> 'a) ->
  'a

val make_handler : Env.t -> Framework.Http.handler

val serve :
  ?engine:(module Framework.Http.ENGINE) ->
  ?server_config:Framework.Http.Server_config.t ->
  ?bind:Framework.Http.bind ->
  ?on_ready:(unit -> unit) ->
  sw:Eio.Switch.t ->
  stdenv:Eio_unix.Stdenv.base ->
  env:Env.t ->
  stop:unit Eio.Promise.t ->
  unit ->
  unit
