open Helpdesk_shared

type team = {
  id : Tickets_contract.Support_team_id.t;
  slug : string;
  name : string;
}

type team_membership = {
  team : team;
  user_id : Camavel_shared.Ids.User_id.t;
  role : Tickets_contract.team_role;
}

type ticket_row = {
  id : Tickets_contract.Ticket_id.t;
  team_id : Tickets_contract.Support_team_id.t;
  team_slug : string;
  reporter_id : Camavel_shared.Ids.User_id.t;
  assignee_id : Camavel_shared.Ids.User_id.t option;
  subject : string;
  description : string;
  priority : Tickets_contract.priority;
  status : Tickets_contract.status;
  resolution_summary : string option;
  escalation_seq : int64;
  version : Camavel_shared.Ids.Int32_count.t;
  sla_due_at : string;
}

type attachment_record = {
  id : Tickets_contract.Ticket_attachment_id.t;
  ticket_id : Tickets_contract.Ticket_id.t;
  uploaded_by : Camavel_shared.Ids.User_id.t;
  original_filename : string;
  mime_type : string;
  byte_size : int64;
  storage_key : Camavel.Storage.Key.t;
  sha256_hex : string;
}

type version_conflict = {
  expected_version : Camavel_shared.Ids.Int32_count.t;
  actual_version : Camavel_shared.Ids.Int32_count.t;
  latest : ticket_row;
}

type triage_error =
  [ `Not_found of Camavel_db.Error.not_found
  | `Cannot_clear_required
  | `Version_conflict of version_conflict ]

val new_team_id :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  unit ->
  Tickets_contract.Support_team_id.t

val new_ticket_id :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  unit ->
  Tickets_contract.Ticket_id.t

val new_attachment_id :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  unit ->
  Tickets_contract.Ticket_attachment_id.t

val create_team_tx :
  Camavel_db.Tx.t ->
  id:Tickets_contract.Support_team_id.t ->
  slug:string ->
  name:string ->
  team

val add_membership_tx :
  Camavel_db.Tx.t ->
  team_id:Tickets_contract.Support_team_id.t ->
  user_id:Camavel_shared.Ids.User_id.t ->
  role:Tickets_contract.team_role ->
  unit

val find_primary_membership :
  Camavel_db.Pool.t -> Camavel_shared.Ids.User_id.t -> team_membership option

val find_membership_for_team :
  Camavel_db.Pool.t ->
  team_id:Tickets_contract.Support_team_id.t ->
  user_id:Camavel_shared.Ids.User_id.t ->
  team_membership option

val list_team_agents :
  Camavel_db.Pool.t ->
  Tickets_contract.Support_team_id.t ->
  Tickets_contract.agent_summary list

val list_team_agents_tx :
  Camavel_db.Tx.t ->
  Tickets_contract.Support_team_id.t ->
  Tickets_contract.agent_summary list

val list_tickets_for_team :
  ?status:Tickets_contract.status ->
  Camavel_db.Pool.t ->
  Tickets_contract.Support_team_id.t ->
  ticket_row list

val find_ticket :
  Camavel_db.Pool.t -> Tickets_contract.Ticket_id.t -> ticket_row option

val find_ticket_tx :
  Camavel_db.Tx.t -> Tickets_contract.Ticket_id.t -> ticket_row option

val create_ticket_tx :
  Camavel_db.Tx.t ->
  id:Tickets_contract.Ticket_id.t ->
  team_id:Tickets_contract.Support_team_id.t ->
  reporter_id:Camavel_shared.Ids.User_id.t ->
  ?assignee_id:Camavel_shared.Ids.User_id.t ->
  ?escalation_seq:int64 ->
  Tickets_contract.create_ticket_input ->
  ticket_row

val triage_ticket_tx :
  Camavel_db.Tx.t ->
  now_iso:string ->
  ticket_id:Tickets_contract.Ticket_id.t ->
  Tickets_contract.triage_ticket_input ->
  (ticket_row, triage_error) result

val insert_attachment_tx :
  Camavel_db.Tx.t -> attachment_record -> attachment_record

val list_attachments_for_ticket :
  Camavel_db.Pool.t -> Tickets_contract.Ticket_id.t -> attachment_record list

val find_attachment_for_ticket_tx :
  Camavel_db.Tx.t ->
  ticket_id:Tickets_contract.Ticket_id.t ->
  attachment_id:Tickets_contract.Ticket_attachment_id.t ->
  attachment_record option

val ticket_to_dto :
  agents:Tickets_contract.agent_summary list ->
  ticket_row ->
  Tickets_contract.ticket_dto

val attachment_to_dto : attachment_record -> Tickets_contract.attachment_dto
val ensure_registered : unit -> unit
