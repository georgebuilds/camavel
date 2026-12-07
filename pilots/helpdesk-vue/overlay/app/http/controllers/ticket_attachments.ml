(* MIT License. Streaming 5 MiB ticket attachment upload and hardened download controllers. *)

open Helpdesk_shared
module Http = Camavel_http
module Fr = Camavel.Form_request
module Fe = Camavel_http.Field_errors
module Route = Camavel_shared.Route

type surface = Web | Api

let policy_membership_of (m : Models.Helpdesk.team_membership) :
    Policies.Ticket_policy.membership =
  { user_id = m.user_id; team_id = m.team.id; role = m.role }

let not_found_response ~surface =
  match surface with
  | Api ->
      Http.Response.json Http.Status.not_found
        (`Assoc [ ("error", `String "not_found") ])
  | Web -> Http.Response.text Http.Status.not_found "Not found"

let validation_error_response ~surface ~ticket_id req errs =
  match surface with
  | Api -> Fr.invalid_response req errs
  | Web ->
      let session = Context.session_exn req in
      let fallback = Route.url Web_paths.tickets_show ticket_id in
      let bag =
        match Http.Request.header req "X-Inertia-Error-Bag" with
        | Some b when String.trim b <> "" -> String.trim b
        | _ -> "ticketAttachment"
      in
      Http.Session.put_errors session ~bag errs;
      Http.Response.redirect ~status:Http.Status.see_other fallback
      |> Http.Response.add_vary "X-Inertia"

let payload_too_large_response (err : Http.Multipart.error) =
  let msg = Http.Multipart.error_to_message err in
  Http.Response.json Http.Status.content_too_large
    (`Assoc
       [
         ("error", `String "payload_too_large");
         ("code", `String (Http.Multipart.error_to_code err));
         ("message", `String msg);
       ])
  |> Http.Response.with_header "Connection" "close"
  |> Http.Response.with_header "Cache-Control" "no-store, private"

let bad_multipart_response (err : Http.Multipart.error) =
  Http.Response.json Http.Status.bad_request
    (`Assoc
       [
         ("error", `String "malformed_multipart");
         ("code", `String (Http.Multipart.error_to_code err));
         ("message", `String (Http.Multipart.error_to_message err));
       ])

let handle_store ~surface (ctx : Context.t)
    (principal : Http.Session.Principal.t) ticket_id req =
  match Models.Helpdesk.find_ticket ctx.env.db ticket_id with
  | None -> not_found_response ~surface
  | Some row -> (
      let agents = Models.Helpdesk.list_team_agents ctx.env.db row.team_id in
      let dto = Models.Helpdesk.ticket_to_dto ~agents row in
      let membership =
        Models.Helpdesk.find_membership_for_team ctx.env.db ~team_id:row.team_id
          ~user_id:principal.user_id
        |> Option.map policy_membership_of
      in
      match
        Camavel.Gate.authorize (Policies.Ticket_policy.view membership dto)
      with
      | Error err -> Camavel.Gate.to_response req err
      | Ok () -> (
          match
            Camavel.Storage.staging_dir ctx.env.storage ~fallback_fs:ctx.env.fs
          with
          | Error _ ->
              Http.Response.text Http.Status.internal_server_error
                "Unable to prepare upload staging directory"
          | Ok temp_dir -> (
              match
                Http.Multipart.parse_request
                  ~limits:Requests.Upload_ticket_attachment.upload_limits
                  ~temp_dir req
              with
              | Error err when Http.Multipart.is_payload_too_large err ->
                  payload_too_large_response err
              | Error
                  (Http.Multipart.Mime_rejected { field_name; rejection; _ }) ->
                  let field = if field_name = "" then "file" else field_name in
                  validation_error_response ~surface ~ticket_id req
                    (Fe.singleton field
                       (Http.Mime_sniff.rejection_to_user_message rejection))
              | Error err -> bad_multipart_response err
              | Ok parsed -> (
                  match Requests.Upload_ticket_attachment.validate parsed with
                  | Error errs ->
                      Http.Multipart.cleanup_all parsed;
                      validation_error_response ~surface ~ticket_id req errs
                  | Ok validated -> (
                      match
                        Camavel.Storage.store_staged ctx.env.storage
                          ~namespace:"ticket-attachments" validated.file
                      with
                      | Error (`Quota_exceeded limit) ->
                          Http.Multipart.cleanup_all parsed;
                          payload_too_large_response
                            (Http.Multipart.File_too_large
                               { field_name = "file"; max_file_bytes = limit })
                      | Error _ ->
                          Http.Multipart.cleanup_all parsed;
                          Http.Response.text Http.Status.internal_server_error
                            "Failed to store uploaded file"
                      | Ok (storage_key, _meta) -> (
                          let compensate () =
                            Eio.Cancel.protect (fun () ->
                                ignore
                                  (ctx.env.storage.delete
                                     ~key:
                                       (Camavel.Storage.Key.to_string
                                          storage_key)))
                          in
                          let record : Models.Helpdesk.attachment_record =
                            {
                              id =
                                Models.Helpdesk.new_attachment_id
                                  ~clock:ctx.env.clock ();
                              ticket_id;
                              uploaded_by = principal.user_id;
                              original_filename =
                                validated.file.original_filename;
                              mime_type = validated.file.mime_type;
                              byte_size = validated.file.byte_size;
                              storage_key;
                              sha256_hex = validated.file.sha256_hex;
                            }
                          in
                          let inserted =
                            try
                              Camavel_db.Tx.transaction ctx.env.db (fun tx ->
                                  Ok
                                    (Models.Helpdesk.insert_attachment_tx tx
                                       record))
                            with exn ->
                              compensate ();
                              raise exn
                          in
                          match inserted with
                          | Error () ->
                              compensate ();
                              Http.Response.text
                                Http.Status.internal_server_error
                                "Failed to persist attachment"
                          | Ok created -> (
                              match surface with
                              | Api ->
                                  Http.Response.json Http.Status.created
                                    (Http.Contract_yojson.encode
                                       Tickets_contract.attachment_dto
                                       (Models.Helpdesk.attachment_to_dto
                                          created))
                              | Web ->
                                  let session = Context.session_exn req in
                                  Http.Session.put_flash_message session
                                    ~level:`Success "Evidence uploaded.";
                                  Http.Response.redirect
                                    ~status:Http.Status.see_other
                                    (Route.url Web_paths.tickets_show ticket_id)
                                  |> Http.Response.add_vary "X-Inertia")))))))

let store_web ctx principal ticket_id req =
  handle_store ~surface:Web ctx principal ticket_id req

let store_api ctx principal ticket_id req =
  handle_store ~surface:Api ctx principal ticket_id req

let download (ctx : Context.t) (principal : Http.Session.Principal.t)
    (ticket_id, attachment_id) req =
  let surface =
    if String.starts_with ~prefix:"/api/" (Http.Request.path req) then Api
    else Web
  in
  let lookup =
    match Models.Helpdesk.find_ticket ctx.env.db ticket_id with
    | None -> Error `Not_found
    | Some row -> (
        let agents = Models.Helpdesk.list_team_agents ctx.env.db row.team_id in
        let dto = Models.Helpdesk.ticket_to_dto ~agents row in
        let membership =
          Models.Helpdesk.find_membership_for_team ctx.env.db
            ~team_id:row.team_id ~user_id:principal.user_id
          |> Option.map policy_membership_of
        in
        match
          Camavel.Gate.authorize (Policies.Ticket_policy.view membership dto)
        with
        | Error err -> Error (`Forbidden err)
        | Ok () ->
            Camavel_db.Tx.transaction ctx.env.db (fun tx ->
                match
                  Models.Helpdesk.find_attachment_for_ticket_tx tx ~ticket_id
                    ~attachment_id
                with
                | None -> Error `Not_found
                | Some att -> Ok att))
  in
  match lookup with
  | Error `Not_found -> not_found_response ~surface
  | Error (`Forbidden err) -> Camavel.Gate.to_response req err
  | Ok att -> (
      let key_str = Camavel.Storage.Key.to_string att.storage_key in
      match ctx.env.storage.exists ~key:key_str with
      | Ok false | Error (`Not_found _) -> not_found_response ~surface
      | Error _ ->
          Http.Response.text Http.Status.internal_server_error
            "Unable to access attachment storage"
      | Ok true ->
          let headers =
            Http.Content_disposition.download_headers
              ~filename:att.original_filename ~mime_type:att.mime_type
              ~byte_size:att.byte_size ~sha256_hex:att.sha256_hex
          in
          let storage = ctx.env.storage in
          Http.Response.stream ~headers ~length:att.byte_size Http.Status.ok
            (fun sink ->
              match
                storage.with_stream ~key:key_str (fun src _meta ->
                    Eio.Flow.copy src sink)
              with
              | Ok () -> ()
              | Error err ->
                  let msg = Format.asprintf "%a" Camavel.Storage.pp_error err in
                  failwith ("Ticket attachment stream error: " ^ msg)))
