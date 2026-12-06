type payload = {
  post_id : Starter_shared.Ids.Post_id.t;
  author_id : Starter_shared.Ids.User_id.t;
  version : int32;
}

val contract : payload Camavel_shared.Contract.t
val make_spec : ?lease_s:float -> unit -> payload Camavel_db.Jobs.spec
val spec : payload Camavel_db.Jobs.spec
val deliveries : unit -> string list
val clear_deliveries_for_test : unit -> unit
val ensure_registered : unit -> unit
