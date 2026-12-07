(* MIT License. Changelog Releases controllers with optimistic version locking and transactional mail. *)

open Changelog_shared
module Http = Camavel_http
module Inertia = Camavel_inertia
module Fr = Camavel.Form_request
module Route = Camavel_shared.Route
module Patch = Camavel_shared.Patch
module Fe = Camavel_http.Field_errors
module Ids = Camavel_shared.Ids

let max_release_body_bytes = Requests.Store_release.max_body_bytes
let conflict_latest_session_key = "changelog_conflict_latest_id"

let releases_index_page =
  Inertia.Page.make ~component:"Releases/Index"
    ~props:Releases_contract.releases_index_props

let releases_create_page =
  Inertia.Page.make ~component:"Releases/Create"
    ~props:Releases_contract.releases_create_props

let releases_edit_page =
  Inertia.Page.make ~component:"Releases/Edit"
    ~props:Releases_contract.releases_edit_props

let policy_membership_of (m : Models.Changelog.channel_membership) :
    Policies.Release_policy.membership =
  { user_id = m.user_id; channel_id = m.channel.id; role = m.role }

let now_rfc3339_utc clock = Domain.Posts.now_rfc3339_utc (Eio.Time.now clock)

let require_primary_membership (ctx : Context.t)
    (principal : Http.Session.Principal.t) =
  match
    Models.Changelog.find_primary_membership ctx.env.db principal.user_id
  with
  | Some m -> Ok m
  | None ->
      Camavel.Gate.authorize
        (Camavel.Gate.deny
           "Channel membership is required to access changelog releases.")
      |> Result.map (fun () -> assert false)

let index (ctx : Context.t) principal () req =
  let session = Context.session_exn req in
  match require_primary_membership ctx principal with
  | Error err -> Camavel.Gate.to_response req err
  | Ok m ->
      let releases =
        Models.Changelog.list_releases_for_channel ctx.env.db m.channel.id
      in
      Inertia.render ~config:ctx.inertia ~session ~req
        ~title:(m.channel.name ^ " Releases")
        releases_index_page
        {
          channel_name = m.channel.name;
          releases;
          create_url = Route.url Web_paths.releases_create ();
        }

let index_api (ctx : Context.t) principal () req =
  match require_primary_membership ctx principal with
  | Error err -> Camavel.Gate.to_response req err
  | Ok m ->
      let releases =
        Models.Changelog.list_releases_for_channel ctx.env.db m.channel.id
      in
      let props : Releases_contract.releases_index_props =
        {
          channel_name = m.channel.name;
          releases;
          create_url = Route.url Web_paths.releases_create ();
        }
      in
      Http.Response.json Http.Status.ok
        (Http.Contract_yojson.encode Releases_contract.releases_index_props
           props)

let create (ctx : Context.t) principal () req =
  let session = Context.session_exn req in
  match require_primary_membership ctx principal with
  | Error err -> Camavel.Gate.to_response req err
  | Ok m ->
      Inertia.render ~config:ctx.inertia ~session ~req ~title:"New Release"
        releases_create_page
        {
          channel_slug = m.channel.slug;
          channel_name = m.channel.name;
          store_url = Route.url Web_paths.releases_store ();
          index_url = Route.url Web_paths.releases_index ();
        }

let store (ctx : Context.t) principal () req =
  let session = Context.session_exn req in
  let fallback = Route.url Web_paths.releases_create () in
  match require_primary_membership ctx principal with
  | Error err -> Camavel.Gate.to_response req err
  | Ok m -> (
      match Requests.Store_release.decode_request req with
      | Error (`Payload_too_large _) ->
          Http.Response.content_too_large_for_request
            ~max_bytes:max_release_body_bytes req
      | Error (`Unsupported_media_type _) ->
          Http.Response.text Http.Status.unsupported_media_type
            "Unsupported media type"
      | Error (`Invalid errs) ->
          Fr.invalid_response ~session ~fallback_url:fallback req errs
      | Ok input -> (
          let release_id =
            Models.Changelog.new_release_id ~clock:ctx.env.clock ()
          in
          let res =
            Camavel_db.Tx.transaction ctx.env.db (fun tx ->
                Models.Changelog.create_release_tx tx ~id:release_id
                  ~channel_id:m.channel.id ~author_id:principal.user_id input)
          in
          match res with
          | Error errs ->
              Fr.invalid_response ~session ~fallback_url:fallback req errs
          | Ok created ->
              Http.Session.put_flash_message session ~level:`Success
                "Release created.";
              Inertia.redirect_to ~req Web_paths.releases_edit created.id))

let load_authorized_release (ctx : Context.t)
    (principal : Http.Session.Principal.t) release_id =
  match Models.Changelog.find_release ctx.env.db release_id with
  | None -> Error `Not_found
  | Some dto -> (
      let membership =
        Models.Changelog.find_membership_for_channel ctx.env.db
          ~channel_id:dto.channel_id ~user_id:principal.user_id
        |> Option.map policy_membership_of
      in
      match
        Camavel.Gate.authorize (Policies.Release_policy.view membership dto)
      with
      | Error err -> Error (`Forbidden err)
      | Ok () -> Ok (dto, membership))

let edit (ctx : Context.t) principal release_id req =
  let session = Context.session_exn req in
  match load_authorized_release ctx principal release_id with
  | Error `Not_found ->
      Http.Response.text Http.Status.not_found "Release not found"
  | Error (`Forbidden err) -> Camavel.Gate.to_response req err
  | Ok (dto, _membership) ->
      let conflict_latest =
        match Http.Session.get session ~key:conflict_latest_session_key with
        | Some cid
          when String.equal cid
                 (Releases_contract.Release_id.to_string release_id) ->
            Http.Session.remove session ~key:conflict_latest_session_key;
            Some dto
        | _ -> None
      in
      Inertia.render ~config:ctx.inertia ~session ~req
        ~title:("Edit " ^ dto.semver_tag) releases_edit_page
        {
          release = dto;
          update_url = Route.url Web_paths.releases_update release_id;
          conflict_latest;
        }

let show_api (ctx : Context.t) principal release_id req =
  match load_authorized_release ctx principal release_id with
  | Error `Not_found ->
      Http.Response.json Http.Status.not_found
        (`Assoc [ ("error", `String "not_found") ])
  | Error (`Forbidden err) -> Camavel.Gate.to_response req err
  | Ok (dto, _membership) ->
      Http.Response.json Http.Status.ok
        (Http.Contract_yojson.encode Releases_contract.release_dto dto)

let perform_update ?on_after_update ~(ctx : Context.t)
    ~(principal : Http.Session.Principal.t) ~release_id
    (input : Releases_contract.update_release_input) =
  match Models.Changelog.find_release ctx.env.db release_id with
  | None -> Error `Not_found
  | Some before_dto -> (
      let membership =
        Models.Changelog.find_membership_for_channel ctx.env.db
          ~channel_id:before_dto.channel_id ~user_id:principal.user_id
        |> Option.map policy_membership_of
      in
      let gate_check =
        match input.state with
        | Patch.Set Releases_contract.Published
          when before_dto.state <> Releases_contract.Published ->
            Policies.Release_policy.publish membership before_dto
        | _ -> Policies.Release_policy.update membership before_dto
      in
      match Camavel.Gate.authorize gate_check with
      | Error err -> Error (`Forbidden err)
      | Ok () ->
          let now_iso = now_rfc3339_utc ctx.env.clock in
          Camavel_db.Tx.transaction ctx.env.db (fun tx ->
              match
                Models.Changelog.update_release_tx tx ~now_iso ~release_id input
              with
              | Error (`Not_found _) -> Error `Not_found
              | Error `Cannot_clear_required ->
                  Error
                    (`Validation
                       (Fe.singleton "title"
                          "Required release fields cannot be cleared."))
              | Error (`Version_conflict c) -> Error (`Conflict c)
              | Ok updated ->
                  (if
                     before_dto.state <> Releases_contract.Published
                     && updated.state = Releases_contract.Published
                   then
                     let payload : Mail.Release_published_mail.payload =
                       {
                         release_id = updated.id;
                         channel_slug = updated.channel_slug;
                         semver_tag = updated.semver_tag;
                         title = updated.title;
                         recipient_email = principal.email;
                         release_url =
                           Route.url Web_paths.releases_edit updated.id;
                       }
                     in
                     ignore
                       (Camavel.Mail.queue tx
                          Mail.Release_published_mail.mailable payload));
                  Option.iter (fun hook -> hook tx) on_after_update;
                  Ok updated))

let update (ctx : Context.t) principal release_id req =
  let session = Context.session_exn req in
  let fallback = Route.url Web_paths.releases_edit release_id in
  match Requests.Update_release.decode_request req with
  | Error (`Payload_too_large _) ->
      Http.Response.content_too_large_for_request
        ~max_bytes:max_release_body_bytes req
  | Error (`Unsupported_media_type _) ->
      Http.Response.text Http.Status.unsupported_media_type
        "Unsupported media type"
  | Error (`Invalid errs) ->
      Fr.invalid_response ~session ~fallback_url:fallback req errs
  | Ok input -> (
      match perform_update ~ctx ~principal ~release_id input with
      | Error `Not_found ->
          Http.Response.text Http.Status.not_found "Release not found"
      | Error (`Forbidden err) -> Camavel.Gate.to_response req err
      | Error (`Validation errs) ->
          Fr.invalid_response ~session ~fallback_url:fallback req errs
      | Error (`Conflict c) ->
          let exp_i32 = Ids.Int32_count.to_int32 c.expected_version in
          let act_i32 = Ids.Int32_count.to_int32 c.actual_version in
          let latest_json =
            Http.Contract_yojson.encode Releases_contract.release_dto c.latest
          in
          let vc : Fr.version_conflict =
            {
              resource = "release";
              id = Releases_contract.Release_id.to_string release_id;
              expected_version = c.expected_version;
              actual_version = c.actual_version;
              latest_json;
              message =
                Printf.sprintf
                  "Release version conflict: expected v%ld, current server \
                   version is v%ld."
                  exp_i32 act_i32;
            }
          in
          Http.Session.put session ~key:conflict_latest_session_key
            (Releases_contract.Release_id.to_string release_id);
          Fr.conflict_response ~session ~fallback_url:fallback req vc
      | Ok _updated ->
          Http.Session.put_flash_message session ~level:`Success
            "Release saved.";
          Inertia.redirect_to ~req Web_paths.releases_edit release_id)

let update_api (ctx : Context.t) principal release_id req =
  match Requests.Update_release.decode_request req with
  | Error (`Payload_too_large _) ->
      Http.Response.content_too_large_for_request
        ~max_bytes:max_release_body_bytes req
  | Error (`Unsupported_media_type _) ->
      Http.Response.json Http.Status.unsupported_media_type
        (`Assoc [ ("error", `String "unsupported_media_type") ])
  | Error (`Invalid errs) -> Fr.invalid_response req errs
  | Ok input -> (
      match perform_update ~ctx ~principal ~release_id input with
      | Error `Not_found ->
          Http.Response.json Http.Status.not_found
            (`Assoc [ ("error", `String "not_found") ])
      | Error (`Forbidden err) -> Camavel.Gate.to_response req err
      | Error (`Validation errs) -> Fr.invalid_response req errs
      | Error (`Conflict c) ->
          let act_i32 = Ids.Int32_count.to_int32 c.actual_version in
          let exp_i32 = Ids.Int32_count.to_int32 c.expected_version in
          let latest_json =
            Http.Contract_yojson.encode Releases_contract.release_dto c.latest
          in
          Http.Response.json Http.Status.conflict
            (`Assoc
               [
                 ("error", `String "version_conflict");
                 ("expectedVersion", `Int (Int32.to_int exp_i32));
                 ("currentVersion", `Int (Int32.to_int act_i32));
                 ("latest", latest_json);
               ])
          |> Http.Response.with_header "Cache-Control" "no-store, private"
      | Ok updated ->
          Http.Response.json Http.Status.ok
            (Http.Contract_yojson.encode Releases_contract.release_dto updated))
