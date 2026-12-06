(* MIT License. Transactional Publishing domain service with inside-Tx policy re-verification. *)

type mutation_error =
  [ `Not_found
  | `Forbidden of Camavel.Gate.Error.t
  | `Cannot_clear_required
  | `Version_conflict of Models.Publishing.version_conflict
  | `Duplicate_slug ]

let update_post ~clock ~db ~(principal : Camavel_http.Session.Principal.t)
    ~post_id patch =
  let now_iso = Domain.Posts.now_rfc3339_utc (Eio.Time.now clock) in
  Camavel_db.Tx.transaction db (fun tx ->
      match Models.Publishing.find_post_tx tx post_id with
      | None -> Error `Not_found
      | Some existing -> (
          match
            Camavel.Gate.authorize
              (Policies.Post_policy.update ~principal existing)
          with
          | Error err -> Error (`Forbidden err)
          | Ok () -> (
              match
                Models.Publishing.update_post_tx tx ~now_iso ~post_id patch
              with
              | Ok updated ->
                  ignore
                    (Camavel_db.Jobs.enqueue tx Jobs.Notify_post_published.spec
                       {
                         Jobs.Notify_post_published.post_id = updated.id;
                         author_id = principal.user_id;
                         version =
                           Starter_shared.Ids.Int32_count.to_int32
                             updated.version;
                       });
                  Ok updated
              | Error (`Not_found _) -> Error `Not_found
              | Error (`Version_conflict c) -> Error (`Version_conflict c)
              | Error `Duplicate_slug -> Error `Duplicate_slug
              | Error `Cannot_clear_required -> Error `Cannot_clear_required)))

let publish_post ~clock ~db ~verified ~post_id =
  let now_iso = Domain.Posts.now_rfc3339_utc (Eio.Time.now clock) in
  Camavel_db.Tx.transaction db (fun tx ->
      match Models.Publishing.find_post_tx tx post_id with
      | None -> Error `Not_found
      | Some existing -> (
          match
            Camavel.Gate.authorize
              (Policies.Post_policy.publish ~verified existing)
          with
          | Error err -> Error (`Forbidden err)
          | Ok () -> (
              match Models.Publishing.publish_post_tx tx ~now_iso ~post_id with
              | None -> Error `Not_found
              | Some published ->
                  let author_email =
                    Camavel_http.Session.Verified_principal.email verified
                  in
                  ignore
                    (Camavel.Mail.queue tx Mail.Post_published_mail.mailable
                       {
                         Mail.Post_published_mail.post_id = published.id;
                         team_slug =
                           Domain.Team_slug.to_shared_id published.team_slug;
                         post_title =
                           Domain.Posts.Post_title.to_string published.title;
                         post_subtitle =
                           Option.map Domain.Posts.Post_subtitle.to_string
                             published.subtitle;
                         author_email;
                         recipient_email = author_email;
                         version = published.version;
                       });
                  Ok published)))

let delete_post_impl ~storage_opt ~db
    ~(principal : Camavel_http.Session.Principal.t) ~post_id =
  match
    Camavel_db.Tx.transaction db (fun tx ->
        match Models.Publishing.find_post_tx tx post_id with
        | None -> Error `Not_found
        | Some existing -> (
            match
              Camavel.Gate.authorize
                (Policies.Post_policy.delete ~principal existing)
            with
            | Error err -> Error (`Forbidden err)
            | Ok () ->
                let keys =
                  Models.Attachments.list_keys_for_post_tx tx post_id
                in
                Models.Publishing.delete_post_tx tx ~post_id;
                Ok keys))
  with
  | Error _ as err -> err
  | Ok keys ->
      Option.iter
        (fun (st : Camavel.Storage.t) ->
          List.iter
            (fun key ->
              ignore (st.delete ~key:(Camavel.Storage.Key.to_string key)))
            keys)
        storage_opt;
      Ok ()

let delete_post ~db ~principal ~post_id =
  delete_post_impl ~storage_opt:None ~db ~principal ~post_id

let delete_post_with_storage ~storage ~db ~principal ~post_id =
  delete_post_impl ~storage_opt:(Some storage) ~db ~principal ~post_id
