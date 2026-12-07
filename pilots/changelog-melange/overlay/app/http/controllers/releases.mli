open Changelog_shared

val perform_update :
  ?on_after_update:(Camavel_db.Tx.t -> unit) ->
  ctx:Context.t ->
  principal:Camavel_http.Session.Principal.t ->
  release_id:Releases_contract.Release_id.t ->
  Releases_contract.update_release_input ->
  ( Releases_contract.release_dto,
    [ `Not_found
    | `Forbidden of Camavel.Gate.Error.t
    | `Validation of Camavel_http.Field_errors.t
    | `Conflict of Models.Changelog.version_conflict ] )
  result

val index :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val create :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val store :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val edit :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Releases_contract.Release_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val update :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Releases_contract.Release_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val index_api :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  unit ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val show_api :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Releases_contract.Release_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val update_api :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Releases_contract.Release_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t
