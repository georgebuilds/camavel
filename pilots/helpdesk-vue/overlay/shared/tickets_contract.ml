open Camavel_shared

module Support_team_id = Ids.Make (struct
  let brand = "SupportTeamId"
end)

module Ticket_id = Ids.Make (struct
  let brand = "TicketId"
end)

module Ticket_attachment_id = Ids.Make (struct
  let brand = "TicketAttachmentId"
end)

type priority = Low | Normal | High | Urgent
type status = Open | Triaged | Resolved
type team_role = Agent | Lead

let priority_to_string = function
  | Low -> "low"
  | Normal -> "normal"
  | High -> "high"
  | Urgent -> "urgent"

let priority_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "low" -> Ok Low
  | "normal" -> Ok Normal
  | "high" -> Ok High
  | "urgent" -> Ok Urgent
  | other ->
      Error
        (Printf.sprintf "Priority %S must be one of: low, normal, high, urgent."
           other)

let status_to_string = function
  | Open -> "open"
  | Triaged -> "triaged"
  | Resolved -> "resolved"

let status_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "open" -> Ok Open
  | "triaged" -> Ok Triaged
  | "resolved" -> Ok Resolved
  | other ->
      Error
        (Printf.sprintf "Status %S must be one of: open, triaged, resolved."
           other)

let team_role_to_string = function Agent -> "agent" | Lead -> "lead"

let team_role_of_string raw =
  match String.lowercase_ascii (String.trim raw) with
  | "agent" -> Ok Agent
  | "lead" -> Ok Lead
  | other -> Error (Printf.sprintf "Team role %S must be agent or lead." other)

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

let priority =
  Contract.variant ~name:"TicketPriority" ~discriminator:"kind"
    [
      Contract.case ~tag:"low" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Low)
        ~project:(function Low -> Some () | _ -> None);
      Contract.case ~tag:"normal" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Normal)
        ~project:(function Normal -> Some () | _ -> None);
      Contract.case ~tag:"high" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> High)
        ~project:(function High -> Some () | _ -> None);
      Contract.case ~tag:"urgent" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Urgent)
        ~project:(function Urgent -> Some () | _ -> None);
    ]

let status =
  Contract.variant ~name:"TicketStatus" ~discriminator:"kind"
    [
      Contract.case ~tag:"open" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Open)
        ~project:(function Open -> Some () | _ -> None);
      Contract.case ~tag:"triaged" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Triaged)
        ~project:(function Triaged -> Some () | _ -> None);
      Contract.case ~tag:"resolved" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Resolved)
        ~project:(function Resolved -> Some () | _ -> None);
    ]

let team_role =
  Contract.variant ~name:"SupportTeamRole" ~discriminator:"kind"
    [
      Contract.case ~tag:"agent" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Agent)
        ~project:(function Agent -> Some () | Lead -> None);
      Contract.case ~tag:"lead" ~fields:(Contract.Obj.make ())
        ~inject:(fun () -> Lead)
        ~project:(function Lead -> Some () | Agent -> None);
    ]

let agent_summary =
  Contract.object_ ~name:"AgentSummary"
    (Contract.Obj.make (fun id email role -> { id; email; role })
    |> Contract.Obj.field "id"
         (Contract.id (module Ids.User_id))
         (fun (a : agent_summary) -> a.id)
    |> Contract.Obj.field "email" Contract.string (fun (a : agent_summary) ->
        a.email)
    |> Contract.Obj.field "role" team_role (fun (a : agent_summary) -> a.role))

let attachment_dto =
  Contract.object_ ~name:"TicketAttachmentDto"
    (Contract.Obj.make
       (fun id original_filename mime_type byte_size sha256_hex download_url ->
         {
           id;
           original_filename;
           mime_type;
           byte_size;
           sha256_hex;
           download_url;
         })
    |> Contract.Obj.field "id"
         (Contract.id (module Ticket_attachment_id))
         (fun (a : attachment_dto) -> a.id)
    |> Contract.Obj.field "original_filename" Contract.string
         (fun (a : attachment_dto) -> a.original_filename)
    |> Contract.Obj.field "mime_type" Contract.string
         (fun (a : attachment_dto) -> a.mime_type)
    |> Contract.Obj.field "byte_size" Contract.int64_bigint
         (fun (a : attachment_dto) -> a.byte_size)
    |> Contract.Obj.field "sha256_hex" Contract.string
         (fun (a : attachment_dto) -> a.sha256_hex)
    |> Contract.Obj.field "download_url" Contract.string
         (fun (a : attachment_dto) -> a.download_url))

let ticket_dto =
  Contract.object_ ~name:"TicketDto"
    (Contract.Obj.make
       (fun
         id
         team_id
         team_slug
         subject
         description
         priority
         status
         assignee
         resolution_summary
         escalation_seq
         version
         sla_due_at
       ->
         {
           id;
           team_id;
           team_slug;
           subject;
           description;
           priority;
           status;
           assignee;
           resolution_summary;
           escalation_seq;
           version;
           sla_due_at;
         })
    |> Contract.Obj.field "id"
         (Contract.id (module Ticket_id))
         (fun (t : ticket_dto) -> t.id)
    |> Contract.Obj.field "team_id"
         (Contract.id (module Support_team_id))
         (fun (t : ticket_dto) -> t.team_id)
    |> Contract.Obj.field "team_slug" Contract.string (fun (t : ticket_dto) ->
        t.team_slug)
    |> Contract.Obj.field "subject" Contract.string (fun (t : ticket_dto) ->
        t.subject)
    |> Contract.Obj.field "description" Contract.string (fun (t : ticket_dto) ->
        t.description)
    |> Contract.Obj.field "priority" priority (fun (t : ticket_dto) ->
        t.priority)
    |> Contract.Obj.field "status" status (fun (t : ticket_dto) -> t.status)
    |> Contract.Obj.field "assignee" (Contract.option agent_summary)
         (fun (t : ticket_dto) -> t.assignee)
    |> Contract.Obj.field "resolution_summary" (Contract.option Contract.string)
         (fun (t : ticket_dto) -> t.resolution_summary)
    |> Contract.Obj.field "escalation_seq" Contract.int64_bigint
         (fun (t : ticket_dto) -> t.escalation_seq)
    |> Contract.Obj.field "version" Contract.int32_count
         (fun (t : ticket_dto) -> t.version)
    |> Contract.Obj.field "sla_due_at" Contract.rfc3339_utc
         (fun (t : ticket_dto) -> t.sla_due_at))

let create_ticket_input =
  Contract.object_ ~name:"CreateTicketInput"
    (Contract.Obj.make (fun subject description priority sla_due_at ->
         { subject; description; priority; sla_due_at })
    |> Contract.Obj.field "subject" Contract.string
         (fun (i : create_ticket_input) -> i.subject)
    |> Contract.Obj.field "description" Contract.string
         (fun (i : create_ticket_input) -> i.description)
    |> Contract.Obj.field "priority" priority (fun (i : create_ticket_input) ->
        i.priority)
    |> Contract.Obj.field "sla_due_at" Contract.rfc3339_utc
         (fun (i : create_ticket_input) -> i.sla_due_at))

let triage_ticket_input =
  Contract.object_ ~name:"TriageTicketInput"
    (Contract.Obj.make
       (fun priority status assignee_id resolution_summary version ->
         { priority; status; assignee_id; resolution_summary; version })
    |> Contract.Obj.patch_field "priority" priority
         (fun (i : triage_ticket_input) -> i.priority)
    |> Contract.Obj.patch_field "status" status
         (fun (i : triage_ticket_input) -> i.status)
    |> Contract.Obj.patch_field "assignee_id"
         (Contract.id (module Ids.User_id))
         (fun (i : triage_ticket_input) -> i.assignee_id)
    |> Contract.Obj.patch_field "resolution_summary" Contract.string
         (fun (i : triage_ticket_input) -> i.resolution_summary)
    |> Contract.Obj.field "version" Contract.int32_count
         (fun (i : triage_ticket_input) -> i.version))

let tickets_index_props =
  Contract.object_ ~name:"TicketsIndexProps"
    (Contract.Obj.make (fun team_name filter_status tickets create_url ->
         { team_name; filter_status; tickets; create_url })
    |> Contract.Obj.field "team_name" Contract.string
         (fun (p : tickets_index_props) -> p.team_name)
    |> Contract.Obj.field "filter_status" (Contract.option status)
         (fun (p : tickets_index_props) -> p.filter_status)
    |> Contract.Obj.field "tickets" (Contract.list ticket_dto)
         (fun (p : tickets_index_props) -> p.tickets)
    |> Contract.Obj.field "create_url" Contract.string
         (fun (p : tickets_index_props) -> p.create_url))

let tickets_create_props =
  Contract.object_ ~name:"TicketsCreateProps"
    (Contract.Obj.make (fun team_name store_url index_url ->
         { team_name; store_url; index_url })
    |> Contract.Obj.field "team_name" Contract.string
         (fun (p : tickets_create_props) -> p.team_name)
    |> Contract.Obj.field "store_url" Contract.string
         (fun (p : tickets_create_props) -> p.store_url)
    |> Contract.Obj.field "index_url" Contract.string
         (fun (p : tickets_create_props) -> p.index_url))

let tickets_show_props =
  Contract.object_ ~name:"TicketsShowProps"
    (Contract.Obj.make
       (fun
         ticket
         team_agents
         attachments
         triage_url
         upload_attachment_url
         can_triage
       ->
         {
           ticket;
           team_agents;
           attachments;
           triage_url;
           upload_attachment_url;
           can_triage;
         })
    |> Contract.Obj.field "ticket" ticket_dto (fun (p : tickets_show_props) ->
        p.ticket)
    |> Contract.Obj.field "team_agents" (Contract.list agent_summary)
         (fun (p : tickets_show_props) -> p.team_agents)
    |> Contract.Obj.field "attachments" (Contract.list attachment_dto)
         (fun (p : tickets_show_props) -> p.attachments)
    |> Contract.Obj.field "triage_url" Contract.string
         (fun (p : tickets_show_props) -> p.triage_url)
    |> Contract.Obj.field "upload_attachment_url" Contract.string
         (fun (p : tickets_show_props) -> p.upload_attachment_url)
    |> Contract.Obj.field "can_triage" Contract.bool
         (fun (p : tickets_show_props) -> p.can_triage))

let all =
  [
    Contract.Any priority;
    Contract.Any status;
    Contract.Any team_role;
    Contract.Any agent_summary;
    Contract.Any attachment_dto;
    Contract.Any ticket_dto;
    Contract.Any create_ticket_input;
    Contract.Any triage_ticket_input;
    Contract.Any tickets_index_props;
    Contract.Any tickets_create_props;
    Contract.Any tickets_show_props;
  ]
