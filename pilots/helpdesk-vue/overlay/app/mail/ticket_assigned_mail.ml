module Html = Camavel_html
module Contract = Camavel_shared.Contract
module Tickets_contract = Helpdesk_shared.Tickets_contract

type payload = {
  ticket_id : Tickets_contract.Ticket_id.t;
  ticket_subject : string;
  assignee_email : string;
  team_name : string;
  ticket_url : string;
}

let contract : payload Contract.t =
  Contract.object_ ~name:"TicketAssignedMailPayload"
    (Contract.Obj.make
       (fun ticket_id ticket_subject assignee_email team_name ticket_url ->
         { ticket_id; ticket_subject; assignee_email; team_name; ticket_url })
    |> Contract.Obj.field "ticket_id"
         (Contract.id (module Tickets_contract.Ticket_id))
         (fun p -> p.ticket_id)
    |> Contract.Obj.field "ticket_subject" Contract.string (fun p ->
        p.ticket_subject)
    |> Contract.Obj.field "assignee_email" Contract.string (fun p ->
        p.assignee_email)
    |> Contract.Obj.field "team_name" Contract.string (fun p -> p.team_name)
    |> Contract.Obj.field "ticket_url" Contract.string (fun p -> p.ticket_url))

let full_url (ctx : Camavel.Mail.Render_context.t) (p : payload) =
  if
    String.starts_with ~prefix:"http://" p.ticket_url
    || String.starts_with ~prefix:"https://" p.ticket_url
  then p.ticket_url
  else
    Mail_layout.join_base_url ~base_url:ctx.app_url ~path_and_query:p.ticket_url

let mailable : payload Camavel.Mail.Mailable.t =
  Camavel.Mail.Mailable.make ~name:"helpdesk.ticket_assigned" ~contract
    ~idempotency_key:(fun p ->
      Printf.sprintf "ticket_assigned:%s:%s"
        (Tickets_contract.Ticket_id.to_string p.ticket_id)
        p.assignee_email)
    ~envelope:(fun p ->
      match Camavel.Mail.Address.make p.assignee_email with
      | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
      | Ok recipient ->
          Camavel.Mail.Envelope.make ~to_:[ recipient ]
            ~subject:
              (Printf.sprintf "[%s] Assigned ticket: %s" p.team_name
                 p.ticket_subject)
            ())
    ~render_html:(fun ctx p ->
      let link = full_url ctx p in
      Mail_layout.render_card ~app_name:ctx.app_name
        ~eyebrow:("Support Team " ^ p.team_name)
        ~heading:p.ticket_subject
        ~paragraphs:
          [
            Html.p []
              [
                Html.text
                  (Printf.sprintf
                     "Ticket %s has been assigned to %s in team %s."
                     (Tickets_contract.Ticket_id.to_string p.ticket_id)
                     p.assignee_email p.team_name);
              ];
          ]
        ~cta_label:"Open ticket" ~cta_href:link
        ~footer_note:
          "You received this notification because a helpdesk ticket was \
           assigned to you.")
    ~render_text:(fun ctx p ->
      let link = full_url ctx p in
      Printf.sprintf
        "Team %s: Ticket assigned\n\n\
         Subject: %s\n\
         Ticket ID: %s\n\
         Assignee: %s\n\n\
         Open ticket:\n\
         %s\n"
        p.team_name p.ticket_subject
        (Tickets_contract.Ticket_id.to_string p.ticket_id)
        p.assignee_email link)
    ()
