val reset_sequences : unit -> unit

module User_factory : sig
  val create :
    ?id:Starter_shared.Ids.User_id.t ->
    ?email:string ->
    ?password_hash:string ->
    ?verified:bool ->
    Camavel_db.Pool.t ->
    Starter_app.Models.Accounts.user
end

module Post_factory : sig
  val create :
    ?id:Starter_shared.Ids.Post_id.t ->
    ?team_slug:Starter_shared.Ids.Team_slug.t ->
    ?author_id:Starter_shared.Ids.User_id.t ->
    ?slug:string ->
    ?title:string ->
    ?subtitle:string option ->
    ?body:string ->
    ?status:[ `Draft | `Published of string ] ->
    Camavel_db.Pool.t ->
    Starter_app.Models.Publishing.post
end
