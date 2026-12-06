type t = {
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t;
  db : Framework.Db.Pool.t;
  sessions : Framework.Session.Store.store;
  config : Config.t;
  inertia : Framework.Inertia.Config.t;
  asset_version : string Atomic.t;
}

let make ~clock ~net ~db ?sessions ~config ~inertia ~asset_version () =
  let sessions =
    match sessions with
    | Some s -> s
    | None -> Framework.Session.Store.db db
  in
  { clock; net; db; sessions; config; inertia; asset_version }

let set_asset_version env ver = Atomic.set env.asset_version ver
let current_asset_version env = Atomic.get env.asset_version
