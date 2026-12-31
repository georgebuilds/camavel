(* MIT License. Streaming attachment upload, listing, deletion, and hardened RFC 5987 download controllers. *)

module Http = Camavel_http
module Html = Camavel_html
module Fr = Camavel.Form_request
module Fe = Camavel_http.Field_errors
module Route = Camavel_shared.Route
module Web_paths = Starter_shared.Web_paths
module Posts_contract = Starter_shared.Posts_contract

type surface = Web | Html_htmx | Api

let not_found_response ~surface =
  match surface with
  | Api ->
      Http.Response.json Http.Status.not_found
        (`Assoc [ ("error", `String "not_found") ])
  | Web | Html_htmx -> Http.Response.text Http.Status.not_found "Not found"

let visible_attachments_for_post (ctx : Context.t) ~principal
    (post : Domain.Posts.post) =
  Models.Attachments.list_for_post ctx.env.db post.id
  |> List.filter (fun (att : Models.Attachments.record) ->
      let subj =
        Policies.Attachment_policy.subject_of_post ~post ~attachment_id:att.id
          ~uploaded_by:att.uploaded_by ~visibility:att.visibility
      in
      Camavel.Gate.is_allowed
        (Policies.Attachment_policy.download ~principal:(Some principal)
           ~active_team:ctx.default_team_slug subj))
  |> List.map Models.Attachments.to_dto

let attachments_vm_for_post (ctx : Context.t) ~principal ~session
    ?(errors = Fe.empty) ?flash_success (post : Domain.Posts.post) :
    Views.Posts_html.attachments_vm =
  {
    post_id = post.id;
    attachments = visible_attachments_for_post ctx ~principal post;
    csrf_token = Http.Csrf.token session;
    errors;
    flash_success;
  }

let edit_vm_for_post (ctx : Context.t) ~principal ~session
    (post : Domain.Posts.post) : Views.Posts_html.edit_vm =
  let dto = Domain.Posts.to_dto post in
  {
    post = dto;
    attachments = visible_attachments_for_post ctx ~principal post;
    principal;
    csrf_token = Http.Csrf.token session;
    title_value = dto.title;
    slug_value = dto.slug;
    body_value = dto.body;
    subtitle_state = Html.Forms.Keep dto.subtitle;
    errors = Fe.empty;
    flash_success = None;
    conflict_message = None;
  }

let html_attachment_error_response (ctx : Context.t) ~principal ~post ~status
    req errs =
  let session = Context.session_exn req in
  if Html.is_htmx_fragment req then
    let vm =
      attachments_vm_for_post ctx ~principal ~session ~errors:errs post
    in
    Http.Response.html status (Views.Posts_html.render_attachments_partial vm)
    |> Html.Hx.with_reswap `Outer_html
  else
    let edit_vm = edit_vm_for_post ctx ~principal ~session post in
    Http.Response.html status
      (Views.Posts_html.render_edit_page ~attachment_errors:errs edit_vm)

let payload_too_large_response ~surface (ctx : Context.t) ~principal ~post req
    (err : Http.Multipart.error) =
  let max_bytes_opt =
    match err with
    | Http.Multipart.File_too_large { max_file_bytes; _ } ->
        Some (Int64.to_int (min max_file_bytes (Int64.of_int max_int)))
    | Http.Multipart.Total_bytes_exceeded { max_total_bytes } ->
        Some max_total_bytes
    | Http.Multipart.Field_too_large { max_field_bytes; _ } ->
        Some max_field_bytes
    | _ -> None
  in
  let msg = Http.Multipart.error_to_message err in
  let resp =
    match surface with
    | Api ->
        let fields =
          [
            ("error", `String "payload_too_large");
            ("code", `String (Http.Multipart.error_to_code err));
            ("message", `String msg);
          ]
          @
          match max_bytes_opt with
          | Some n -> [ ("maxBytes", `Int n) ]
          | None -> []
        in
        Http.Response.json Http.Status.content_too_large (`Assoc fields)
    | Web ->
        if Http.Request.prefers_json req then
          let fields =
            [
              ("error", `String "payload_too_large");
              ("code", `String (Http.Multipart.error_to_code err));
              ("message", `String msg);
            ]
            @
            match max_bytes_opt with
            | Some n -> [ ("maxBytes", `Int n) ]
            | None -> []
          in
          Http.Response.json Http.Status.content_too_large (`Assoc fields)
        else
          html_attachment_error_response ctx ~principal ~post
            ~status:Http.Status.content_too_large req (Fe.singleton "file" msg)
    | Html_htmx ->
        html_attachment_error_response ctx ~principal ~post
          ~status:Http.Status.content_too_large req (Fe.singleton "file" msg)
  in
  resp
  |> Http.Response.with_header "Connection" "close"
  |> Http.Response.with_header "Cache-Control" "no-store, private"

let bad_multipart_response ~surface (ctx : Context.t) ~principal ~post req
    (err : Http.Multipart.error) =
  let msg = Http.Multipart.error_to_message err in
  match surface with
  | Api ->
      Http.Response.json Http.Status.bad_request
        (`Assoc
           [
             ("error", `String "malformed_multipart");
             ("code", `String (Http.Multipart.error_to_code err));
             ("message", `String msg);
           ])
  | Web ->
      if Http.Request.prefers_json req then
        Http.Response.json Http.Status.bad_request
          (`Assoc
             [
               ("error", `String "malformed_multipart");
               ("code", `String (Http.Multipart.error_to_code err));
               ("message", `String msg);
             ])
      else
        html_attachment_error_response ctx ~principal ~post
          ~status:Http.Status.bad_request req (Fe.singleton "file" msg)
  | Html_htmx ->
      html_attachment_error_response ctx ~principal ~post
        ~status:Http.Status.bad_request req (Fe.singleton "file" msg)

let validation_error_response ~surface (ctx : Context.t) ~principal ~post req
    errs =
  match surface with
  | Api -> Fr.invalid_response req errs
  | Web ->
      let session = Context.session_exn req in
      let fallback = Route.url Web_paths.posts_edit post.Domain.Posts.id in
      let bag =
        match Http.Request.header req "X-Inertia-Error-Bag" with
        | Some b when String.trim b <> "" -> String.trim b
        | _ -> "default"
      in
      Http.Session.put_errors session ~bag errs;
      Http.Response.redirect ~status:Http.Status.see_other fallback
      |> Http.Response.add_vary "X-Inertia"
  | Html_htmx ->
      if Html.is_htmx_fragment req then
        let session = Context.session_exn req in
        let vm =
          attachments_vm_for_post ctx ~principal ~session ~errors:errs post
        in
        Fr.invalid_response
          ~htmx_render:(fun _ -> Views.Posts_html.attachments_panel_node vm)
          req errs
      else
        html_attachment_error_response ctx ~principal ~post
          ~status:Http.Status.unprocessable req errs

let persist_promoted_attachment ?on_after_insert ~(env : Camavel.Env.t)
    ~principal ~active_team ~post_id ~storage_key
    ~(validated : Requests.Upload_attachment.validated) () =
  let compensate () =
    Eio.Cancel.protect (fun () ->
        ignore
          (env.storage.delete ~key:(Camavel.Storage.Key.to_string storage_key)))
  in
  let tx_res =
    try
      Camavel_db.Tx.transaction env.db (fun tx ->
          match Models.Publishing.find_post_for_update_tx tx post_id with
          | None -> Error `Not_found
          | Some fresh_post -> (
              match
                Camavel.Gate.authorize
                  (Policies.Attachment_policy.upload ~principal ~active_team
                     fresh_post)
              with
              | Error err -> Error (`Forbidden err)
              | Ok () ->
                  let existing_count =
                    Models.Attachments.count_for_post_tx tx post_id
                  in
                  if
                    existing_count
                    >= Models.Attachments.max_attachments_per_post
                  then
                    Error
                      (`Validation
                         (Fe.singleton "file"
                            (Printf.sprintf
                               "A post cannot have more than %d attachments."
                               Models.Attachments.max_attachments_per_post)))
                  else
                    let created =
                      Models.Attachments.insert_tx tx
                        {
                          id = Models.Attachments.new_attachment_id ();
                          post_id;
                          storage_key;
                          original_filename = validated.file.original_filename;
                          mime_type = validated.file.mime_type;
                          byte_size = validated.file.byte_size;
                          sha256_hex = validated.file.sha256_hex;
                          visibility = validated.visibility;
                          uploaded_by = principal.user_id;
                        }
                    in
                    Option.iter (fun hook -> hook tx) on_after_insert;
                    Ok created))
    with exn ->
      compensate ();
      raise exn
  in
  match tx_res with
  | Ok created -> Ok created
  | Error _ as err ->
      compensate ();
      err

let handle_store ~surface (ctx : Context.t) principal post_id req =
  (* 1. Pre-intake authorization before reading any multipart body bytes *)
  match Models.Publishing.find_post ctx.env.db post_id with
  | None -> not_found_response ~surface
  | Some post -> (
      match
        Camavel.Gate.authorize
          (Policies.Attachment_policy.upload ~principal
             ~active_team:ctx.default_team_slug post)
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
                  ~limits:Requests.Upload_attachment.upload_limits ~temp_dir req
              with
              | Error err when Http.Multipart.is_payload_too_large err ->
                  payload_too_large_response ~surface ctx ~principal ~post req
                    err
              | Error
                  (Http.Multipart.Mime_rejected { field_name; rejection; _ }) ->
                  let field = if field_name = "" then "file" else field_name in
                  validation_error_response ~surface ctx ~principal ~post req
                    (Fe.singleton field
                       (Http.Mime_sniff.rejection_to_user_message rejection))
              | Error (Http.Multipart.Missing_or_invalid_content_type _ as err)
              | Error (Http.Multipart.Malformed_multipart _ as err) ->
                  bad_multipart_response ~surface ctx ~principal ~post req err
              | Error (Http.Multipart.Storage_io_error _) ->
                  Http.Response.text Http.Status.internal_server_error
                    "Upload staging failed"
              | Error err ->
                  bad_multipart_response ~surface ctx ~principal ~post req err
              | Ok parsed -> (
                  let csrf =
                    match surface with
                    | Web | Api -> Ok ()
                    | Html_htmx ->
                        let form_token =
                          List.assoc_opt Http.Csrf.form_field_name parsed.fields
                        in
                        Http.Csrf.verify ~session:(Context.session_exn req)
                          ~allowed_origins:ctx.env.config.allowed_origins
                          ?form_token req
                  in
                  match csrf with
                  | Error err ->
                      Http.Multipart.cleanup_all parsed;
                      Http.Csrf.error_response req err
                  | Ok () -> (
                      match Requests.Upload_attachment.validate parsed with
                      | Error errs ->
                          Http.Multipart.cleanup_all parsed;
                          validation_error_response ~surface ctx ~principal
                            ~post req errs
                      | Ok validated -> (
                          match
                            Camavel.Storage.store_staged ctx.env.storage
                              ~namespace:"attachments" validated.file
                          with
                          | Error (`Quota_exceeded limit) ->
                              Http.Multipart.cleanup_all parsed;
                              payload_too_large_response ~surface ctx ~principal
                                ~post req
                                (Http.Multipart.File_too_large
                                   {
                                     field_name = "file";
                                     max_file_bytes = limit;
                                   })
                          | Error _ ->
                              Http.Multipart.cleanup_all parsed;
                              Http.Response.text
                                Http.Status.internal_server_error
                                "Failed to store uploaded file"
                          | Ok (storage_key, _meta) -> (
                              match
                                persist_promoted_attachment ~env:ctx.env
                                  ~principal ~active_team:ctx.default_team_slug
                                  ~post_id ~storage_key ~validated ()
                              with
                              | Error `Not_found -> not_found_response ~surface
                              | Error (`Forbidden err) ->
                                  Camavel.Gate.to_response req err
                              | Error (`Validation errs) ->
                                  validation_error_response ~surface ctx
                                    ~principal ~post req errs
                              | Ok created -> (
                                  match surface with
                                  | Api ->
                                      let dto =
                                        Models.Attachments.to_dto created
                                      in
                                      Http.Response.json Http.Status.created
                                        (Http.Contract_yojson.encode
                                           Posts_contract.attachment_dto dto)
                                  | Web ->
                                      let session = Context.session_exn req in
                                      Http.Session.put_flash_message session
                                        ~level:`Success "Attachment uploaded.";
                                      Http.Response.redirect
                                        ~status:Http.Status.see_other
                                        (Route.url Web_paths.posts_edit post_id)
                                      |> Http.Response.add_vary "X-Inertia"
                                  | Html_htmx ->
                                      let session = Context.session_exn req in
                                      if Html.is_htmx_fragment req then
                                        let vm =
                                          attachments_vm_for_post ctx ~principal
                                            ~session
                                            ~flash_success:
                                              "Attachment uploaded."
                                            post
                                        in
                                        Http.Response.html Http.Status.ok
                                          (Views.Posts_html
                                           .render_attachments_partial vm)
                                      else (
                                        Http.Session.put_flash_message session
                                          ~level:`Success "Attachment uploaded.";
                                        Http.Response.redirect
                                          ~status:Http.Status.see_other
                                          (Route.url Web_paths.html_posts_edit
                                             post_id))))))))))

let store_web ctx principal post_id req =
  handle_store ~surface:Web ctx principal post_id req

let store_html ctx principal post_id req =
  handle_store ~surface:Html_htmx ctx principal post_id req

let store_api ctx principal post_id req =
  handle_store ~surface:Api ctx principal post_id req

let index_api (ctx : Context.t) principal post_id req =
  match Models.Publishing.find_post ctx.env.db post_id with
  | None -> not_found_response ~surface:Api
  | Some post -> (
      match
        Camavel.Gate.authorize
          (Policies.Attachment_policy.view_list ~principal:(Some principal)
             ~active_team:ctx.default_team_slug post)
      with
      | Error err -> Camavel.Gate.to_response req err
      | Ok () ->
          let attachments = visible_attachments_for_post ctx ~principal post in
          let payload : Posts_contract.post_attachments_list_dto =
            { post_id; attachments }
          in
          Http.Response.json Http.Status.ok
            (Http.Contract_yojson.encode
               Posts_contract.post_attachments_list_dto payload))

let is_api_request req =
  let p = Http.Request.path req in
  String.equal p "/api" || String.starts_with ~prefix:"/api/" p

let download (ctx : Context.t) principal (post_id, attachment_id) req =
  let surface = if is_api_request req then Api else Web in
  let lookup =
    Camavel_db.Tx.transaction ctx.env.db (fun tx ->
        match Models.Publishing.find_post_tx tx post_id with
        | None -> Error `Not_found
        | Some post -> (
            match
              Models.Attachments.find_for_post_or_fail_tx tx ~post_id
                ~attachment_id
            with
            | Error (`Not_found _) -> Error `Not_found
            | Ok attachment -> (
                let subj =
                  Policies.Attachment_policy.subject_of_post ~post
                    ~attachment_id:attachment.id
                    ~uploaded_by:attachment.uploaded_by
                    ~visibility:attachment.visibility
                in
                match
                  Camavel.Gate.authorize
                    (Policies.Attachment_policy.download
                       ~principal:(Some principal)
                       ~active_team:ctx.default_team_slug subj)
                with
                | Error err -> Error (`Forbidden err)
                | Ok () -> Ok attachment)))
  in
  match lookup with
  | Error `Not_found -> not_found_response ~surface
  | Error (`Forbidden err) -> Camavel.Gate.to_response req err
  | Ok attachment -> (
      let key_str = Camavel.Storage.Key.to_string attachment.storage_key in
      match ctx.env.storage.exists ~key:key_str with
      | Ok false | Error (`Not_found _) -> (
          match surface with
          | Api ->
              Http.Response.json Http.Status.not_found
                (`Assoc [ ("error", `String "attachment_blob_missing") ])
          | Web | Html_htmx ->
              Http.Response.text Http.Status.not_found "Attachment blob missing"
          )
      | Error _ ->
          Http.Response.text Http.Status.internal_server_error
            "Unable to access attachment storage"
      | Ok true ->
          let headers =
            Http.Content_disposition.download_headers
              ~filename:attachment.original_filename
              ~mime_type:attachment.mime_type ~byte_size:attachment.byte_size
              ~sha256_hex:attachment.sha256_hex
          in
          let storage = ctx.env.storage in
          Http.Response.stream ~headers ~length:attachment.byte_size
            Http.Status.ok (fun sink ->
              match
                storage.with_stream ~key:key_str (fun src _meta ->
                    Eio.Flow.copy src sink)
              with
              | Ok () -> ()
              | Error err ->
                  let msg = Format.asprintf "%a" Camavel.Storage.pp_error err in
                  Printf.eprintf
                    "[camavel] attachment download stream failed (key=%s): %s\n\
                     %!"
                    key_str msg;
                  failwith ("Attachment stream error: " ^ msg)))

let delete_attachment_with_post_commit_unlink ?on_after_delete
    ~(env : Camavel.Env.t) ~principal ~active_team ~post_id ~attachment_id () =
  let tx_res =
    Camavel_db.Tx.transaction env.db (fun tx ->
        match Models.Publishing.find_post_tx tx post_id with
        | None -> Error `Not_found
        | Some post -> (
            match
              Models.Attachments.find_for_post_or_fail_tx tx ~post_id
                ~attachment_id
            with
            | Error (`Not_found _) -> Error `Not_found
            | Ok attachment -> (
                let subj =
                  Policies.Attachment_policy.subject_of_post ~post
                    ~attachment_id:attachment.id
                    ~uploaded_by:attachment.uploaded_by
                    ~visibility:attachment.visibility
                in
                match
                  Camavel.Gate.authorize
                    (Policies.Attachment_policy.delete ~principal ~active_team
                       subj)
                with
                | Error err -> Error (`Forbidden err)
                | Ok () -> (
                    match
                      Models.Attachments.delete_returning_key_tx tx ~post_id
                        ~attachment_id
                    with
                    | Error (`Not_found _) -> Error `Not_found
                    | Ok storage_key ->
                        Option.iter (fun hook -> hook tx) on_after_delete;
                        Ok storage_key))))
  in
  match tx_res with
  | Error _ as err -> err
  | Ok storage_key ->
      ignore
        (env.storage.delete ~key:(Camavel.Storage.Key.to_string storage_key));
      Ok ()

let handle_delete ~surface (ctx : Context.t) principal (post_id, attachment_id)
    req =
  match
    delete_attachment_with_post_commit_unlink ~env:ctx.env ~principal
      ~active_team:ctx.default_team_slug ~post_id ~attachment_id ()
  with
  | Error `Not_found -> not_found_response ~surface
  | Error (`Forbidden err) -> Camavel.Gate.to_response req err
  | Ok () -> (
      match surface with
      | Api -> Http.Response.empty Http.Status.no_content
      | Web ->
          let session = Context.session_exn req in
          Http.Session.put_flash_message session ~level:`Success
            "Attachment deleted.";
          Http.Response.redirect ~status:Http.Status.see_other
            (Route.url Web_paths.posts_edit post_id)
          |> Http.Response.add_vary "X-Inertia"
      | Html_htmx ->
          let session = Context.session_exn req in
          if Html.is_htmx_fragment req then
            match Models.Publishing.find_post ctx.env.db post_id with
            | None -> not_found_response ~surface:Html_htmx
            | Some post ->
                let vm =
                  attachments_vm_for_post ctx ~principal ~session
                    ~flash_success:"Attachment deleted." post
                in
                Http.Response.html Http.Status.ok
                  (Views.Posts_html.render_attachments_partial vm)
          else (
            Http.Session.put_flash_message session ~level:`Success
              "Attachment deleted.";
            Http.Response.redirect ~status:Http.Status.see_other
              (Route.url Web_paths.html_posts_edit post_id)))

let delete_web ctx principal params req =
  handle_delete ~surface:Web ctx principal params req

let delete_html ctx principal params req =
  handle_delete ~surface:Html_htmx ctx principal params req

let delete_api ctx principal params req =
  handle_delete ~surface:Api ctx principal params req
