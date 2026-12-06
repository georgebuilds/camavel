(* MIT License. Posts CRUD controllers across Inertia v3, HTML/HTMX, and JSON API. *)

module Http = Camavel_http
module Html = Camavel_html
module Inertia = Camavel_inertia
module Fr = Camavel.Form_request
module Route = Camavel_shared.Route
module Patch = Camavel_shared.Patch
module Fe = Camavel_http.Field_errors
module Web_paths = Starter_shared.Web_paths
module Posts_contract = Starter_shared.Posts_contract

let max_post_body_bytes = Requests.Store_post.max_body_bytes
let dev_revision = "1"

let duplicate_slug_message =
  "A post with this slug is already taken in this workspace."

let with_dev_revision resp =
  Http.Response.with_header "X-Camavel-Gen" dev_revision resp

let maybe_dev_work (ctx : Context.t) req =
  if ctx.env.config.app_env = Camavel.Config.App_env.Development then
    match Http.Request.query_param req "work_ms" with
    | Some raw -> (
        match int_of_string_opt (String.trim raw) with
        | Some ms when ms > 0 ->
            let bounded = min ms 500 in
            Eio.Time.sleep ctx.env.clock (float_of_int bounded /. 1000.0)
        | _ -> ())
    | None -> ()

let posts_index_page =
  Inertia.Page.make ~component:"Posts/Index"
    ~props:Posts_contract.posts_index_props

let posts_create_page =
  Inertia.Page.make ~component:"Posts/Create"
    ~props:Posts_contract.posts_create_props

let posts_edit_page =
  Inertia.Page.make ~component:"Posts/Edit"
    ~props:Posts_contract.posts_edit_props

let form_field fields name =
  match List.assoc_opt name fields with Some (v :: _) -> Some v | _ -> None

let pop_flash_string session key =
  let items = Http.Session.pop_flash session in
  match List.assoc_opt key items with Some (`String s) -> Some s | _ -> None

let pop_merged_errors session =
  Http.Session.pop_errors session
  |> List.fold_left (fun acc (_bag, fe) -> Fe.merge acc fe) Fe.empty

let default_team_domain (ctx : Context.t) =
  match Domain.Team_slug.of_shared_id ctx.default_team_slug with
  | Ok s -> s
  | Error msg -> failwith ("Starter_app.Http.Controllers.Posts: " ^ msg)

let make_version_conflict ~post_id ~expected_version ~actual_version ~latest :
    Fr.version_conflict =
  let exp_i32 = Starter_shared.Ids.Int32_count.to_int32 expected_version in
  let act_i32 = Starter_shared.Ids.Int32_count.to_int32 actual_version in
  let latest_dto = Domain.Posts.to_dto latest in
  let latest_json =
    Http.Contract_yojson.encode Posts_contract.post_dto latest_dto
  in
  {
    resource = "post";
    id = Starter_shared.Ids.Post_id.to_string post_id;
    expected_version;
    actual_version;
    latest_json;
    message =
      Printf.sprintf
        "This post was updated elsewhere (expected version %ld, current \
         version %ld). Reload or rebase to apply your changes."
        exp_i32 act_i32;
  }

let index (ctx : Context.t) _principal () req =
  let session = Context.session_exn req in
  let posts =
    Models.Publishing.list_posts_by_team ~limit:ctx.posts_per_page ctx.env.db
      ctx.default_team_slug
    |> List.map Domain.Posts.to_dto
  in
  let total_count =
    match Starter_shared.Ids.Int32_count.of_int (List.length posts) with
    | Ok c -> c
    | Error _ -> Starter_shared.Ids.Int32_count.zero
  in
  Inertia.render ~config:ctx.inertia ~session ~req ~title:"Posts"
    posts_index_page
    {
      posts;
      total_count;
      create_url = Route.url Web_paths.posts_create ();
      html_companion_url = Route.url Web_paths.html_posts_index ();
    }
  |> with_dev_revision

let create (ctx : Context.t) _principal () req =
  let session = Context.session_exn req in
  Inertia.render ~config:ctx.inertia ~session ~req ~title:"Create Post"
    posts_create_page
    {
      team_slug = ctx.default_team_slug;
      store_url = Route.url Web_paths.posts_store ();
    }

let perform_create (ctx : Context.t) (principal : Http.Session.Principal.t)
    (input : Domain.Posts.create_input) =
  let active_team = ctx.default_team_slug in
  match
    Camavel.Gate.authorize
      (Policies.Post_policy.create ~principal ~active_team
         ~target_team:active_team)
  with
  | Error err -> Error (`Forbidden err)
  | Ok () -> (
      let post_id = Domain.Posts.new_post_id ~clock:ctx.env.clock () in
      let now_iso = Domain.Posts.now_rfc3339_utc (Eio.Time.now ctx.env.clock) in
      let team_slug = default_team_domain ctx in
      match
        Camavel_db.Tx.transaction ctx.env.db (fun tx ->
            match
              Models.Publishing.create_post_tx tx ~now_iso ~id:post_id
                ~team_slug ~author_id:principal.user_id input
            with
            | Error errs -> Error errs
            | Ok created ->
                if input.publish_now then
                  Services.Publishing_service.enqueue_post_published_mail_tx tx
                    ~author_email:principal.email created;
                Ok created)
      with
      | Ok created -> Ok created
      | Error errs -> Error (`Validation errs))

let store (ctx : Context.t) principal () req =
  let session = Context.session_exn req in
  let fallback = Route.url Web_paths.posts_create () in
  match Requests.Store_post.decode_request req with
  | Error (`Payload_too_large _) ->
      Http.Response.content_too_large_for_request ~max_bytes:max_post_body_bytes
        req
  | Error (`Unsupported_media_type _) ->
      Http.Response.text Http.Status.unsupported_media_type
        "Unsupported media type"
  | Error (`Invalid errs) ->
      Fr.invalid_response ~session ~fallback_url:fallback req errs
  | Ok input -> (
      match perform_create ctx principal input with
      | Error (`Forbidden err) -> Camavel.Gate.to_response req err
      | Error (`Validation errs) ->
          Fr.invalid_response ~session ~fallback_url:fallback req errs
      | Ok created ->
          Http.Session.put_flash_message session ~level:`Success "Post created.";
          Inertia.redirect_to ~req Web_paths.posts_edit created.id)

let edit (ctx : Context.t) principal post_id req =
  let session = Context.session_exn req in
  match Models.Publishing.find_post ctx.env.db post_id with
  | None -> Http.Response.text Http.Status.not_found "Post not found"
  | Some post -> (
      match
        Camavel.Gate.authorize
          (Policies.Post_policy.update ~principal
             ~active_team:ctx.default_team_slug post)
      with
      | Error err -> Camavel.Gate.to_response req err
      | Ok () ->
          let dto = Domain.Posts.to_dto post in
          let attachments =
            Models.Attachments.list_for_post ctx.env.db post_id
            |> List.filter (fun (att : Models.Attachments.record) ->
                let subj =
                  Policies.Attachment_policy.subject_of_post ~post
                    ~attachment_id:att.id ~uploaded_by:att.uploaded_by
                    ~visibility:att.visibility
                in
                Camavel.Gate.is_allowed
                  (Policies.Attachment_policy.download
                     ~principal:(Some principal)
                     ~active_team:ctx.default_team_slug subj))
            |> List.map Models.Attachments.to_dto
          in
          Inertia.render ~config:ctx.inertia ~session ~req
            ~title:("Edit: " ^ dto.title) posts_edit_page
            {
              post = dto;
              attachments;
              update_url = Route.url Web_paths.posts_update post_id;
              upload_attachment_url =
                Route.url Web_paths.post_attachments_store post_id;
            })

let perform_update (ctx : Context.t) (principal : Http.Session.Principal.t)
    post_id (patch : Domain.Posts.validated_patch) =
  Services.Publishing_service.update_post ~clock:ctx.env.clock ~db:ctx.env.db
    ~principal ~active_team:ctx.default_team_slug ~post_id patch

let update (ctx : Context.t) principal post_id req =
  let session = Context.session_exn req in
  let fallback = Route.url Web_paths.posts_edit post_id in
  match Requests.Update_post.decode_request req with
  | Error (`Payload_too_large _) ->
      Http.Response.content_too_large_for_request ~max_bytes:max_post_body_bytes
        req
  | Error (`Unsupported_media_type _) ->
      Http.Response.text Http.Status.unsupported_media_type
        "Unsupported media type"
  | Error (`Invalid errs) ->
      Fr.invalid_response ~session ~fallback_url:fallback req errs
  | Ok patch -> (
      match perform_update ctx principal post_id patch with
      | Error `Not_found ->
          Http.Response.text Http.Status.not_found "Post not found"
      | Error (`Forbidden err) -> Camavel.Gate.to_response req err
      | Error `Cannot_clear_required ->
          Fr.invalid_response ~session ~fallback_url:fallback req
            (Fe.singleton "_body" "Required fields cannot be cleared.")
      | Error (`Version_conflict { expected_version; actual_version; latest })
        ->
          let conflict =
            make_version_conflict ~post_id ~expected_version ~actual_version
              ~latest
          in
          Fr.conflict_response ~session ~fallback_url:fallback req conflict
      | Error `Duplicate_slug ->
          Fr.invalid_response ~session ~fallback_url:fallback req
            (Fe.singleton "slug" duplicate_slug_message)
      | Ok _updated ->
          Http.Session.put_flash_message session ~level:`Success "Post updated.";
          Inertia.redirect_to ~req Web_paths.posts_edit post_id)

let publish (ctx : Context.t) verified post_id req =
  let session = Context.session_exn req in
  match
    Services.Publishing_service.publish_post ~clock:ctx.env.clock ~db:ctx.env.db
      ~verified ~active_team:ctx.default_team_slug ~post_id
  with
  | Error `Not_found ->
      Http.Response.text Http.Status.not_found "Post not found"
  | Error (`Forbidden err) -> Camavel.Gate.to_response req err
  | Ok published ->
      Http.Session.put_flash_message session ~level:`Success "Post published.";
      Inertia.redirect_to ~req Web_paths.posts_edit published.id

let delete (ctx : Context.t) principal post_id req =
  let session = Context.session_exn req in
  match
    Services.Publishing_service.delete_post_with_storage
      ~storage:ctx.env.storage ~db:ctx.env.db ~principal
      ~active_team:ctx.default_team_slug ~post_id
  with
  | Error `Not_found ->
      Http.Response.text Http.Status.not_found "Post not found"
  | Error (`Forbidden err) -> Camavel.Gate.to_response req err
  | Ok () ->
      Http.Session.put_flash_message session ~level:`Success "Post deleted.";
      Inertia.redirect_to ~req Web_paths.posts_index ()

let make_index_vm (ctx : Context.t) ~principal ~session ?(title_value = "")
    ?(slug_value = "") ?(subtitle_value = "") ?(body_value = "")
    ?(publish_now = false) ?(errors = Fe.empty) ?flash_success ?flash_error () :
    Views.Posts_html.index_vm =
  let posts =
    Models.Publishing.list_posts_by_team ~limit:ctx.posts_per_page ctx.env.db
      ctx.default_team_slug
    |> List.map Domain.Posts.to_dto
  in
  {
    posts;
    principal;
    csrf_token = Http.Csrf.token session;
    title_value;
    slug_value;
    subtitle_value;
    body_value;
    publish_now;
    errors;
    flash_success;
    flash_error;
  }

let html_index (ctx : Context.t) principal () req =
  let session = Context.session_exn req in
  let flash_success = pop_flash_string session "success" in
  let errors = pop_merged_errors session in
  let vm = make_index_vm ctx ~principal ~session ~errors ?flash_success () in
  let body =
    if Html.is_htmx_fragment req then Views.Posts_html.render_index_partial vm
    else Views.Posts_html.render_index_page vm
  in
  Http.Response.html Http.Status.ok body

let html_store (ctx : Context.t) principal () req =
  let session = Context.session_exn req in
  let fields = Context.form_fields req in
  let title_value = Option.value ~default:"" (form_field fields "title") in
  let slug_value = Option.value ~default:"" (form_field fields "slug") in
  let subtitle_value =
    Option.value ~default:"" (form_field fields "subtitle")
  in
  let body_value = Option.value ~default:"" (form_field fields "body") in
  let publish_now =
    match
      Option.map
        (fun s -> String.lowercase_ascii (String.trim s))
        (form_field fields "publish_now")
    with
    | Some ("true" | "1" | "on" | "yes") -> true
    | _ -> false
  in
  let render_invalid errs =
    let vm =
      make_index_vm ctx ~principal ~session ~title_value ~slug_value
        ~subtitle_value ~body_value ~publish_now ~errors:errs ()
    in
    if Html.is_htmx_fragment req then
      Fr.invalid_response
        ~htmx_render:(fun _ -> Views.Posts_html.index_workspace_node vm)
        req errs
    else
      Http.Response.html Http.Status.unprocessable
        (Views.Posts_html.render_index_page vm)
  in
  match Requests.Store_post.decode_request req with
  | Error (`Payload_too_large _) ->
      Http.Response.content_too_large_for_request ~max_bytes:max_post_body_bytes
        req
  | Error (`Unsupported_media_type _) ->
      render_invalid (Fe.singleton "_body" "Unsupported media type.")
  | Error (`Invalid errs) -> render_invalid errs
  | Ok input -> (
      match perform_create ctx principal input with
      | Error (`Forbidden err) -> Camavel.Gate.to_response req err
      | Error (`Validation errs) -> render_invalid errs
      | Ok created ->
          if Html.is_htmx_fragment req then
            let vm =
              make_index_vm ctx ~principal ~session
                ~flash_success:"Post created." ()
            in
            Http.Response.html Http.Status.ok
              (Views.Posts_html.render_index_partial vm)
          else (
            Http.Session.put_flash_message session ~level:`Success
              "Post created.";
            Http.Response.redirect ~status:Http.Status.found
              (Route.url Web_paths.html_posts_edit created.id)))

let html_edit (ctx : Context.t) principal post_id req =
  let session = Context.session_exn req in
  match Models.Publishing.find_post ctx.env.db post_id with
  | None -> Http.Response.text Http.Status.not_found "Post not found"
  | Some post -> (
      match
        Camavel.Gate.authorize
          (Policies.Post_policy.update ~principal
             ~active_team:ctx.default_team_slug post)
      with
      | Error err -> Camavel.Gate.to_response req err
      | Ok () ->
          let dto = Domain.Posts.to_dto post in
          let attachments =
            Models.Attachments.list_for_post ctx.env.db post_id
            |> List.filter (fun (att : Models.Attachments.record) ->
                let subj =
                  Policies.Attachment_policy.subject_of_post ~post
                    ~attachment_id:att.id ~uploaded_by:att.uploaded_by
                    ~visibility:att.visibility
                in
                Camavel.Gate.is_allowed
                  (Policies.Attachment_policy.download
                     ~principal:(Some principal)
                     ~active_team:ctx.default_team_slug subj))
            |> List.map Models.Attachments.to_dto
          in
          let flash_success = pop_flash_string session "success" in
          let errors = pop_merged_errors session in
          let vm : Views.Posts_html.edit_vm =
            {
              post = dto;
              attachments;
              principal;
              csrf_token = Http.Csrf.token session;
              title_value = dto.title;
              slug_value = dto.slug;
              body_value = dto.body;
              subtitle_state = Html.Forms.Keep dto.subtitle;
              errors;
              flash_success;
              conflict_message = None;
            }
          in
          let body =
            if Html.is_htmx_fragment req then
              Views.Posts_html.render_edit_partial vm
            else Views.Posts_html.render_edit_page vm
          in
          Http.Response.html Http.Status.ok body)

let subtitle_state_of_form ~current fields =
  match
    Html.Forms.parse_patch_mode
      ~mode_raw:(form_field fields "subtitle_mode")
      ~value_raw:(form_field fields "subtitle")
  with
  | Patch.Keep -> Html.Forms.Keep current
  | Patch.Clear -> Html.Forms.Clear
  | Patch.Set s -> Html.Forms.Set s

let html_update (ctx : Context.t) principal post_id req =
  let session = Context.session_exn req in
  let fallback = Route.url Web_paths.html_posts_edit post_id in
  match Models.Publishing.find_post ctx.env.db post_id with
  | None -> Http.Response.text Http.Status.not_found "Post not found"
  | Some existing -> (
      match
        Camavel.Gate.authorize
          (Policies.Post_policy.update ~principal
             ~active_team:ctx.default_team_slug existing)
      with
      | Error err -> Camavel.Gate.to_response req err
      | Ok () -> (
          let existing_dto = Domain.Posts.to_dto existing in
          let fields = Context.form_fields req in
          let title_value =
            Option.value ~default:existing_dto.title (form_field fields "title")
          in
          let slug_value =
            Option.value ~default:existing_dto.slug (form_field fields "slug")
          in
          let body_value =
            Option.value ~default:existing_dto.body (form_field fields "body")
          in
          let subtitle_state =
            subtitle_state_of_form ~current:existing_dto.subtitle fields
          in
          let make_edit_vm ?(post = existing_dto) ?(title_v = title_value)
              ?(slug_v = slug_value) ?(body_v = body_value)
              ?(sub_st = subtitle_state) ?(errors = Fe.empty) ?flash_success
              ?conflict_message () : Views.Posts_html.edit_vm =
            {
              post;
              attachments = [];
              principal;
              csrf_token = Http.Csrf.token session;
              title_value = title_v;
              slug_value = slug_v;
              body_value = body_v;
              subtitle_state = sub_st;
              errors;
              flash_success;
              conflict_message;
            }
          in
          let respond_invalid errs =
            Fr.invalid_response ~session ~fallback_url:fallback
              ~htmx_render:(fun e ->
                Views.Posts_html.edit_panel_node (make_edit_vm ~errors:e ()))
              req errs
          in
          match Requests.Update_post.decode_request req with
          | Error (`Payload_too_large _) ->
              Http.Response.content_too_large_for_request
                ~max_bytes:max_post_body_bytes req
          | Error (`Unsupported_media_type _) ->
              respond_invalid (Fe.singleton "_body" "Unsupported media type.")
          | Error (`Invalid errs) -> respond_invalid errs
          | Ok patch -> (
              match perform_update ctx principal post_id patch with
              | Error `Not_found ->
                  Http.Response.text Http.Status.not_found "Post not found"
              | Error (`Forbidden err) -> Camavel.Gate.to_response req err
              | Error `Cannot_clear_required ->
                  respond_invalid
                    (Fe.singleton "_body" "Required fields cannot be cleared.")
              | Error
                  (`Version_conflict
                     { expected_version; actual_version; latest }) ->
                  let conflict =
                    make_version_conflict ~post_id ~expected_version
                      ~actual_version ~latest
                  in
                  let latest_dto = Domain.Posts.to_dto latest in
                  Fr.conflict_response ~session ~fallback_url:fallback
                    ~htmx_render:(fun c ->
                      Views.Posts_html.edit_panel_node
                        (make_edit_vm ~post:latest_dto
                           ~conflict_message:c.message ()))
                    req conflict
              | Error `Duplicate_slug ->
                  respond_invalid (Fe.singleton "slug" duplicate_slug_message)
              | Ok updated ->
                  if Html.is_htmx_fragment req then
                    let updated_dto = Domain.Posts.to_dto updated in
                    let vm =
                      make_edit_vm ~post:updated_dto ~title_v:updated_dto.title
                        ~slug_v:updated_dto.slug ~body_v:updated_dto.body
                        ~sub_st:(Html.Forms.Keep updated_dto.subtitle)
                        ~flash_success:"Post updated." ()
                    in
                    Http.Response.html Http.Status.ok
                      (Views.Posts_html.render_edit_partial vm)
                  else (
                    Http.Session.put_flash_message session ~level:`Success
                      "Post updated.";
                    Http.Response.redirect ~status:Http.Status.see_other
                      (Route.url Web_paths.html_posts_edit updated.id)))))

let index_api (ctx : Context.t) principal () req =
  maybe_dev_work ctx req;
  let posts =
    Models.Publishing.list_posts_by_team ~limit:ctx.posts_per_page ctx.env.db
      ctx.default_team_slug
    |> List.filter (fun post ->
        Camavel.Gate.is_allowed
          (Policies.Post_policy.view ~principal:(Some principal)
             ~active_team:ctx.default_team_slug post))
    |> List.map (fun post ->
        Http.Contract_yojson.encode Posts_contract.post_dto
          (Domain.Posts.to_dto post))
  in
  Http.Response.json Http.Status.ok
    (`Assoc
       [ ("posts", `List posts); ("total_count", `Int (List.length posts)) ])
  |> with_dev_revision

let show_api (ctx : Context.t) principal post_id req =
  maybe_dev_work ctx req;
  match Models.Publishing.find_post ctx.env.db post_id with
  | None ->
      Http.Response.json Http.Status.not_found
        (`Assoc [ ("error", `String "not_found") ])
      |> with_dev_revision
  | Some post -> (
      match
        Camavel.Gate.authorize
          (Policies.Post_policy.view ~principal:(Some principal)
             ~active_team:ctx.default_team_slug post)
      with
      | Error err -> Camavel.Gate.to_response req err |> with_dev_revision
      | Ok () ->
          let dto = Domain.Posts.to_dto post in
          Http.Response.json Http.Status.ok
            (Http.Contract_yojson.encode Posts_contract.post_dto dto)
          |> with_dev_revision)

let update_api (ctx : Context.t) principal post_id req =
  maybe_dev_work ctx req;
  match Requests.Update_post.decode_request req with
  | Error (`Payload_too_large _) ->
      Http.Response.content_too_large_for_request ~max_bytes:max_post_body_bytes
        req
      |> with_dev_revision
  | Error (`Unsupported_media_type _) ->
      Http.Response.json Http.Status.unsupported_media_type
        (`Assoc [ ("error", `String "unsupported_media_type") ])
      |> with_dev_revision
  | Error (`Invalid errs) -> Fr.invalid_response req errs |> with_dev_revision
  | Ok patch -> (
      match perform_update ctx principal post_id patch with
      | Error `Not_found ->
          Http.Response.json Http.Status.not_found
            (`Assoc [ ("error", `String "not_found") ])
          |> with_dev_revision
      | Error (`Forbidden err) ->
          Camavel.Gate.to_response req err |> with_dev_revision
      | Error `Cannot_clear_required ->
          Fr.invalid_response req
            (Fe.singleton "_body" "Required fields cannot be cleared.")
          |> with_dev_revision
      | Error (`Version_conflict { expected_version; actual_version; latest })
        ->
          let conflict =
            make_version_conflict ~post_id ~expected_version ~actual_version
              ~latest
          in
          Fr.conflict_response req conflict |> with_dev_revision
      | Error `Duplicate_slug ->
          Fr.invalid_response req (Fe.singleton "slug" duplicate_slug_message)
          |> with_dev_revision
      | Ok updated ->
          let dto = Domain.Posts.to_dto updated in
          Http.Response.json Http.Status.ok
            (Http.Contract_yojson.encode Posts_contract.post_dto dto)
          |> with_dev_revision)

let publish_api (ctx : Context.t) verified post_id req =
  maybe_dev_work ctx req;
  match
    Services.Publishing_service.publish_post ~clock:ctx.env.clock ~db:ctx.env.db
      ~verified ~active_team:ctx.default_team_slug ~post_id
  with
  | Error `Not_found ->
      Http.Response.json Http.Status.not_found
        (`Assoc [ ("error", `String "not_found") ])
      |> with_dev_revision
  | Error (`Forbidden err) ->
      Camavel.Gate.to_response req err |> with_dev_revision
  | Ok published ->
      let dto = Domain.Posts.to_dto published in
      Http.Response.json Http.Status.ok
        (Http.Contract_yojson.encode Posts_contract.post_dto dto)
      |> with_dev_revision

let healthz ctx () req =
  maybe_dev_work ctx req;
  Http.Response.json Http.Status.ok
    (`Assoc [ ("status", `String "ok"); ("revision", `String dev_revision) ])
  |> with_dev_revision
