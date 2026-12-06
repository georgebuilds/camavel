type payload = {
  post_id : Shared.Ids.Post_id.t;
  author_id : Shared.Ids.User_id.t;
  version : int32;
}

val contract : payload Shared.Contract.t
val make_spec : ?lease_s:float -> unit -> payload Framework.Jobs.spec
val spec : payload Framework.Jobs.spec
val deliveries : unit -> string list
val delivery_latencies_ms : unit -> float list
val clear_deliveries_for_test : unit -> unit
