(* MIT License. Multi-team Helpdesk ticket CRUD and 3-state Patch.t triage controllers. *)

open Helpdesk_shared
module Http = Camavel_http
module Inertia = Camavel_inertia
module Fr = Camavel.Form_request
module Route = Camavel_shared.Route
module Patch = Camavel_shared.Patch
module Fe = Camavel_http.Field_errors
module Ids = Camavel_shared.Ids

let max_ticket_body_bytes = Requests.Store_ticket.max_body_bytes

let tickets_index_page =
  Inertia.Page.make ~component:"Tickets/Index"
    ~props:Tickets_contract.tickets_index_props

let tickets_create_page =
  Inertia.Page.make ~component:"Tickets/Create"
    ~props:Tickets_contract.tickets_create_props

let tickets_show_page =
  Inertia.Page.make ~component:"Tickets/Show"
    ~props:Tickets_contract.tickets_show_props

let policy_membership_of (m : Models.Helpdesk.team_membership) :
    Policies.Ticket_policy.membership =
  { user_id = m.user_id; team_id = m.team.id; role = m.role }

let now_rfc3339_utc clock = Domain.Posts.now_rfc3339_utc (Eio.Time.now clock)

let require_primary_membership (ctx : Context.t)
    (principal : Http.Session.Principal.t) =
  match
    Models.Helpdesk.find_primary_membership ctx.env.db principal.user_id
  with
  | Some m -> Ok m
  | None ->
      Camavel.Gate.authorize
        (Camavel.Gate.deny
           "Support team membership is required to access the helpdesk.")
      |> Result.map (fun () -> assert false)

let make_version_conflict ~ticket_id ~agents
    ~(c : Models.Helpdesk.version_conflict) : Fr.version_conflict =
  let exp_i32 = Ids.Int32_count.to_int32 c.expected_version in
  let act_i32 = Ids.Int32_count.to_int32 c.actual_version in
  let latest_dto = Models.Helpdesk.ticket_to_dto ~agents c.latest in
  let latest_json =
    Http.Contract_yojson.encode Tickets_contract.ticket_dto latest_dto
  in
  {
    resource = "ticket";
    id = Tickets_contract.Ticket_id.to_string ticket_id;
    expected_version = c.expected_version;
    actual_version = c.actual_version;
    latest_json;
    message =
      Printf.sprintf
        "This ticket was updated elsewhere (expected version %ld, current \
         version %ld)."
        exp_i32 act_i32;
  }

let parse_filter_status req =
  match Http.Request.query_param req "status" with
  | None -> None
  | Some raw -> (
      match Tickets_contract.status_of_string raw with
      | Ok s -> Some s
      | Error _ -> None)

let index (ctx : Context.t) principal () req =
  let session = Context.session_exn req in
  match require_primary_membership ctx principal with
  | Error err -> Camavel.Gate.to_response req err
  | Ok m ->
      let filter_status = parse_filter_status req in
      let rows =
        Models.Helpdesk.list_tickets_for_team ?status:filter_status ctx.env.db
          m.team.id
      in
      let agents = Models.Helpdesk.list_team_agents ctx.env.db m.team.id in
      let tickets = List.map (Models.Helpdesk.ticket_to_dto ~agents) rows in
      Inertia.render ~config:ctx.inertia ~session ~req
        ~title:(m.team.name ^ " Queue") tickets_index_page
        {
          team_name = m.team.name;
          filter_status;
          tickets;
          create_url = Route.url Web_paths.tickets_create ();
        }

let index_api (ctx : Context.t) principal () req =
  match require_primary_membership ctx principal with
  | Error err -> Camavel.Gate.to_response req err
  | Ok m ->
      let filter_status = parse_filter_status req in
      let rows =
        Models.Helpdesk.list_tickets_for_team ?status:filter_status ctx.env.db
          m.team.id
      in
      let agents = Models.Helpdesk.list_team_agents ctx.env.db m.team.id in
      let tickets = List.map (Models.Helpdesk.ticket_to_dto ~agents) rows in
      let props : Tickets_contract.tickets_index_props =
        {
          team_name = m.team.name;
          filter_status;
          tickets;
          create_url = Route.url Web_paths.tickets_create ();
        }
      in
      Http.Response.json Http.Status.ok
        (Http.Contract_yojson.encode Tickets_contract.tickets_index_props props)

let create (ctx : Context.t) principal () req =
  let session = Context.session_exn req in
  match require_primary_membership ctx principal with
  | Error err -> Camavel.Gate.to_response req err
  | Ok m ->
      Inertia.render ~config:ctx.inertia ~session ~req ~title:"New Ticket"
        tickets_create_page
        {
          team_name = m.team.name;
          store_url = Route.url Web_paths.tickets_store ();
          index_url = Route.url Web_paths.tickets_index ();
        }

let store (ctx : Context.t) principal () req =
  let session = Context.session_exn req in
  let fallback = Route.url Web_paths.tickets_create () in
  match require_primary_membership ctx principal with
  | Error err -> Camavel.Gate.to_response req err
  | Ok m -> (
      match Requests.Store_ticket.decode_request req with
      | Error (`Payload_too_large _) ->
          Http.Response.content_too_large_for_request
            ~max_bytes:max_ticket_body_bytes req
      | Error (`Unsupported_media_type _) ->
          Http.Response.text Http.Status.unsupported_media_type
            "Unsupported media type"
      | Error (`Invalid errs) ->
          Fr.invalid_response ~session ~fallback_url:fallback req errs
      | Ok input ->
          let ticket_id =
            Models.Helpdesk.new_ticket_id ~clock:ctx.env.clock ()
          in
          let created =
            match
              Camavel_db.Tx.transaction ctx.env.db (fun tx ->
                  Ok
                    (Models.Helpdesk.create_ticket_tx tx ~id:ticket_id
                       ~team_id:m.team.id ~reporter_id:principal.user_id input))
            with
            | Ok r -> r
            | Error () -> failwith "Helpdesk.Tickets.store: unexpected error"
          in
          Http.Session.put_flash_message session ~level:`Success
            "Ticket created.";
          Inertia.redirect_to ~req Web_paths.tickets_show created.id)

let load_authorized_ticket (ctx : Context.t)
    (principal : Http.Session.Principal.t) ticket_id =
  match Models.Helpdesk.find_ticket ctx.env.db ticket_id with
  | None -> Error `Not_found
  | Some row -> (
      let agents = Models.Helpdesk.list_team_agents ctx.env.db row.team_id in
      let dto = Models.Helpdesk.ticket_to_dto ~agents row in
      let membership =
        Models.Helpdesk.find_membership_for_team ctx.env.db ~team_id:row.team_id
          ~user_id:principal.user_id
      in
      let pol_m = Option.map policy_membership_of membership in
      match Camavel.Gate.authorize (Policies.Ticket_policy.view pol_m dto) with
      | Error err -> Error (`Forbidden err)
      | Ok () -> Ok (row, dto, agents, membership, pol_m))

let show (ctx : Context.t) principal ticket_id req =
  let session = Context.session_exn req in
  match load_authorized_ticket ctx principal ticket_id with
  | Error `Not_found ->
      Http.Response.text Http.Status.not_found "Ticket not found"
  | Error (`Forbidden err) -> Camavel.Gate.to_response req err
  | Ok (_row, dto, team_agents, _membership, pol_m) ->
      let attachments =
        Models.Helpdesk.list_attachments_for_ticket ctx.env.db ticket_id
        |> List.map Models.Helpdesk.attachment_to_dto
      in
      let can_triage =
        Camavel.Gate.is_allowed (Policies.Ticket_policy.triage pol_m dto)
      in
      Inertia.render ~config:ctx.inertia ~session ~req
        ~title:("Ticket: " ^ dto.subject) tickets_show_page
        {
          ticket = dto;
          team_agents;
          attachments;
          triage_url = Route.url Web_paths.tickets_triage ticket_id;
          upload_attachment_url =
            Route.url Web_paths.ticket_attachments_store ticket_id;
          can_triage;
        }

let show_api (ctx : Context.t) principal ticket_id req =
  match load_authorized_ticket ctx principal ticket_id with
  | Error `Not_found ->
      Http.Response.json Http.Status.not_found
        (`Assoc [ ("error", `String "not_found") ])
  | Error (`Forbidden err) -> Camavel.Gate.to_response req err
  | Ok (_row, dto, _agents, _membership, _pol_m) ->
      Http.Response.json Http.Status.ok
        (Http.Contract_yojson.encode Tickets_contract.ticket_dto dto)

let perform_triage ?on_after_triage ~(ctx : Context.t)
    ~(principal : Http.Session.Principal.t) ~ticket_id
    (input : Tickets_contract.triage_ticket_input) =
  match Models.Helpdesk.find_ticket ctx.env.db ticket_id with
  | None -> Error `Not_found
  | Some before_row -> (
      let agents =
        Models.Helpdesk.list_team_agents ctx.env.db before_row.team_id
      in
      let before_dto = Models.Helpdesk.ticket_to_dto ~agents before_row in
      let membership =
        Models.Helpdesk.find_membership_for_team ctx.env.db
          ~team_id:before_row.team_id ~user_id:principal.user_id
      in
      let pol_m = Option.map policy_membership_of membership in
      match
        Camavel.Gate.authorize (Policies.Ticket_policy.triage pol_m before_dto)
      with
      | Error err -> Error (`Forbidden err)
      | Ok () -> (
          let assignee_target =
            match input.assignee_id with
            | Patch.Keep | Patch.Clear -> Ok None
            | Patch.Set uid -> (
                match
                  List.find_opt
                    (fun (a : Tickets_contract.agent_summary) ->
                      Ids.User_id.equal a.id uid)
                    agents
                with
                | Some agent -> Ok (Some agent)
                | None ->
                    Error
                      (Fe.singleton "assignee_id"
                         "Assignee must be a member of this support team."))
          in
          match assignee_target with
          | Error errs -> Error (`Validation errs)
          | Ok new_agent_opt ->
              let now_iso = now_rfc3339_utc ctx.env.clock in
              let team_name =
                match membership with
                | Some m -> m.team.name
                | None -> before_row.team_slug
              in
              Camavel_db.Tx.transaction ctx.env.db (fun tx ->
                  match
                    Models.Helpdesk.triage_ticket_tx tx ~now_iso ~ticket_id
                      input
                  with
                  | Error (`Not_found _) -> Error `Not_found
                  | Error `Cannot_clear_required ->
                      Error
                        (`Validation
                           (Fe.singleton "status"
                              "Required triage fields cannot be cleared."))
                  | Error (`Version_conflict c) ->
                      Error
                        (`Conflict (make_version_conflict ~ticket_id ~agents ~c))
                  | Ok updated ->
                      (match new_agent_opt with
                      | Some agent
                        when not
                               (Option.equal Ids.User_id.equal
                                  before_row.assignee_id (Some agent.id)) ->
                          let payload : Mail.Ticket_assigned_mail.payload =
                            {
                              ticket_id = updated.id;
                              ticket_subject = updated.subject;
                              assignee_email = agent.email;
                              team_name;
                              ticket_url =
                                Route.url Web_paths.tickets_show updated.id;
                            }
                          in
                          ignore
                            (Camavel.Mail.queue tx
                               Mail.Ticket_assigned_mail.mailable payload)
                      | _ -> ());
                      Option.iter (fun hook -> hook tx) on_after_triage;
                      Ok (Models.Helpdesk.ticket_to_dto ~agents updated))))

let triage (ctx : Context.t) principal ticket_id req =
  let session = Context.session_exn req in
  let fallback = Route.url Web_paths.tickets_show ticket_id in
  match Requests.Triage_ticket.decode_request req with
  | Error (`Payload_too_large _) ->
      Http.Response.content_too_large_for_request
        ~max_bytes:max_ticket_body_bytes req
  | Error (`Unsupported_media_type _) ->
      Http.Response.text Http.Status.unsupported_media_type
        "Unsupported media type"
  | Error (`Invalid errs) ->
      Fr.invalid_response ~session ~fallback_url:fallback req errs
  | Ok input -> (
      match perform_triage ~ctx ~principal ~ticket_id input with
      | Error `Not_found ->
          Http.Response.text Http.Status.not_found "Ticket not found"
      | Error (`Forbidden err) -> Camavel.Gate.to_response req err
      | Error (`Validation errs) ->
          Fr.invalid_response ~session ~fallback_url:fallback req errs
      | Error (`Conflict c) ->
          Fr.conflict_response ~session ~fallback_url:fallback req c
      | Ok _updated ->
          Http.Session.put_flash_message session ~level:`Success
            "Ticket triaged.";
          Inertia.redirect_to ~req Web_paths.tickets_show ticket_id)

let triage_api (ctx : Context.t) principal ticket_id req =
  match Requests.Triage_ticket.decode_request req with
  | Error (`Payload_too_large _) ->
      Http.Response.content_too_large_for_request
        ~max_bytes:max_ticket_body_bytes req
  | Error (`Unsupported_media_type _) ->
      Http.Response.json Http.Status.unsupported_media_type
        (`Assoc [ ("error", `String "unsupported_media_type") ])
  | Error (`Invalid errs) -> Fr.invalid_response req errs
  | Ok input -> (
      match perform_triage ~ctx ~principal ~ticket_id input with
      | Error `Not_found ->
          Http.Response.json Http.Status.not_found
            (`Assoc [ ("error", `String "not_found") ])
      | Error (`Forbidden err) -> Camavel.Gate.to_response req err
      | Error (`Validation errs) -> Fr.invalid_response req errs
      | Error (`Conflict c) -> Fr.conflict_response req c
      | Ok updated ->
          Http.Response.json Http.Status.ok
            (Http.Contract_yojson.encode Tickets_contract.ticket_dto updated))
