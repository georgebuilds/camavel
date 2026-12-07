type payload = {
  ticket_id : Helpdesk_shared.Tickets_contract.Ticket_id.t;
  ticket_subject : string;
  assignee_email : string;
  team_name : string;
  ticket_url : string;
}

val mailable : payload Camavel.Mail.Mailable.t
(** Renders escaped [Camavel_html] HTML + required plain-text notification body
    and enqueues transactionally inside [Camavel_db.Tx.t] whenever triage sets a
    new [assignee_id]. *)
