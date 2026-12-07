open Helpdesk_shared

type membership = {
  user_id : Camavel_shared.Ids.User_id.t;
  team_id : Tickets_contract.Support_team_id.t;
  role : Tickets_contract.team_role;
}

val view :
  membership option -> Tickets_contract.ticket_dto -> Camavel.Gate.decision
(** Allows viewing strictly when [membership] belongs to [ticket.team_id];
    denies cross-team and non-member principals with [403 Forbidden]. *)

val triage :
  membership option -> Tickets_contract.ticket_dto -> Camavel.Gate.decision
(** Allows triage when [membership] belongs to [ticket.team_id] and either
    [role = Lead] or [ticket.assignee] is [None] or matches
    [membership.user_id]. *)
