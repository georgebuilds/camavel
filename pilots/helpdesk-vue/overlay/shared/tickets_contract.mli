open Camavel_shared
module Support_team_id : Ids.BRANDED_ID
module Ticket_id : Ids.BRANDED_ID
module Ticket_attachment_id : Ids.BRANDED_ID

type priority = Low | Normal | High | Urgent
type status = Open | Triaged | Resolved
type team_role = Agent | Lead

val priority_to_string : priority -> string
val priority_of_string : string -> (priority, string) result
val status_to_string : status -> string
val status_of_string : string -> (status, string) result
val team_role_to_string : team_role -> string
val team_role_of_string : string -> (team_role, string) result

type agent_summary = { id : Ids.User_id.t; email : string; role : team_role }

type attachment_dto = {
  id : Ticket_attachment_id.t;
  original_filename : string;
  mime_type : string;
  byte_size : int64;
  sha256_hex : string;
  download_url : string;
}

type ticket_dto = {
  id : Ticket_id.t;
  team_id : Support_team_id.t;
  team_slug : string;
  subject : string;
  description : string;
  priority : priority;
  status : status;
  assignee : agent_summary option;
  resolution_summary : string option;
  escalation_seq : int64;
  version : Ids.Int32_count.t;
  sla_due_at : string;
}

type create_ticket_input = {
  subject : string;
  description : string;
  priority : priority;
  sla_due_at : string;
}

type triage_ticket_input = {
  priority : priority Patch.t;
  status : status Patch.t;
  assignee_id : Ids.User_id.t Patch.t;
  resolution_summary : string Patch.t;
  version : Ids.Int32_count.t;
}

type tickets_index_props = {
  team_name : string;
  filter_status : status option;
  tickets : ticket_dto list;
  create_url : string;
}

type tickets_create_props = {
  team_name : string;
  store_url : string;
  index_url : string;
}

type tickets_show_props = {
  ticket : ticket_dto;
  team_agents : agent_summary list;
  attachments : attachment_dto list;
  triage_url : string;
  upload_attachment_url : string;
  can_triage : bool;
}

val priority : priority Contract.t
val status : status Contract.t
val team_role : team_role Contract.t
val agent_summary : agent_summary Contract.t
val attachment_dto : attachment_dto Contract.t
val ticket_dto : ticket_dto Contract.t
val create_ticket_input : create_ticket_input Contract.t
val triage_ticket_input : triage_ticket_input Contract.t
val tickets_index_props : tickets_index_props Contract.t
val tickets_create_props : tickets_create_props Contract.t
val tickets_show_props : tickets_show_props Contract.t
val all : Contract.any list
