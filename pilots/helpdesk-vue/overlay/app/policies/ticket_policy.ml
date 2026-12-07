open Helpdesk_shared

type membership = {
  user_id : Camavel_shared.Ids.User_id.t;
  team_id : Tickets_contract.Support_team_id.t;
  role : Tickets_contract.team_role;
}

let same_team (m : membership) (ticket : Tickets_contract.ticket_dto) =
  Tickets_contract.Support_team_id.equal m.team_id ticket.team_id

let view membership_opt (ticket : Tickets_contract.ticket_dto) =
  match membership_opt with
  | None ->
      Camavel.Gate.deny "Support team membership is required to view tickets."
  | Some m ->
      Camavel.Gate.allow_if (same_team m ticket)
        ~reason:"Cross-team ticket access is forbidden."

let triage membership_opt (ticket : Tickets_contract.ticket_dto) =
  match membership_opt with
  | None ->
      Camavel.Gate.deny "Support team membership is required to triage tickets."
  | Some m ->
      if not (same_team m ticket) then
        Camavel.Gate.deny "Cross-team ticket triage is forbidden."
      else
        let allowed =
          match (m.role, ticket.assignee) with
          | Tickets_contract.Lead, _ -> true
          | Tickets_contract.Agent, None -> true
          | Tickets_contract.Agent, Some assignee ->
              Camavel_shared.Ids.User_id.equal assignee.id m.user_id
        in
        Camavel.Gate.allow_if allowed
          ~reason:
            "Only a team lead or the current assignee can triage this ticket."
