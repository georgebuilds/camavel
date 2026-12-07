open Helpdesk_shared

val perform_triage :
  ?on_after_triage:(Camavel_db.Tx.t -> unit) ->
  ctx:Context.t ->
  principal:Camavel_http.Session.Principal.t ->
  ticket_id:Tickets_contract.Ticket_id.t ->
  Tickets_contract.triage_ticket_input ->
  ( Tickets_contract.ticket_dto,
    [ `Not_found
    | `Forbidden of Camavel.Gate.Error.t
    | `Validation of Camavel_http.Field_errors.t
    | `Conflict of Camavel.Form_request.version_conflict ] )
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

val show :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Tickets_contract.Ticket_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val triage :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Tickets_contract.Ticket_id.t ->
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
  Tickets_contract.Ticket_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val triage_api :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Tickets_contract.Ticket_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t
