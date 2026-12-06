type t = {
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t;
  db : Framework.Db.Pool.t;
  sessions : Framework.Session.Store.store;
  config : Config.t;
  inertia : Framework.Inertia.Config.t;
  asset_version : string Atomic.t;
}

val make :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  net:[ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t ->
  db:Framework.Db.Pool.t ->
  ?sessions:Framework.Session.Store.store ->
  config:Config.t ->
  inertia:Framework.Inertia.Config.t ->
  asset_version:string Atomic.t ->
  unit ->
  t

val set_asset_version : t -> string -> unit
val current_asset_version : t -> string
