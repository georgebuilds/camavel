open Helpdesk_shared

val store_web :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Tickets_contract.Ticket_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val store_api :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Tickets_contract.Ticket_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t

val download :
  Context.t ->
  Camavel_http.Session.Principal.t ->
  Tickets_contract.Ticket_id.t * Tickets_contract.Ticket_attachment_id.t ->
  Camavel_http.Request.t ->
  Camavel_http.Response.t
