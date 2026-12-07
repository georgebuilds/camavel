module Html = Camavel_html
module Contract = Camavel_shared.Contract
module Releases_contract = Changelog_shared.Releases_contract

type payload = {
  release_id : Releases_contract.Release_id.t;
  channel_slug : string;
  semver_tag : string;
  title : string;
  recipient_email : string;
  release_url : string;
}

let contract : payload Contract.t =
  Contract.object_ ~name:"ReleasePublishedMailPayload"
    (Contract.Obj.make
       (fun
         release_id channel_slug semver_tag title recipient_email release_url ->
         {
           release_id;
           channel_slug;
           semver_tag;
           title;
           recipient_email;
           release_url;
         })
    |> Contract.Obj.field "release_id"
         (Contract.id (module Releases_contract.Release_id))
         (fun p -> p.release_id)
    |> Contract.Obj.field "channel_slug" Contract.string (fun p ->
        p.channel_slug)
    |> Contract.Obj.field "semver_tag" Contract.string (fun p -> p.semver_tag)
    |> Contract.Obj.field "title" Contract.string (fun p -> p.title)
    |> Contract.Obj.field "recipient_email" Contract.string (fun p ->
        p.recipient_email)
    |> Contract.Obj.field "release_url" Contract.string (fun p -> p.release_url)
    )

let full_url (ctx : Camavel.Mail.Render_context.t) (p : payload) =
  if
    String.starts_with ~prefix:"http://" p.release_url
    || String.starts_with ~prefix:"https://" p.release_url
  then p.release_url
  else
    Mail_layout.join_base_url ~base_url:ctx.app_url
      ~path_and_query:p.release_url

let mailable : payload Camavel.Mail.Mailable.t =
  Camavel.Mail.Mailable.make ~name:"changelog.release_published" ~contract
    ~idempotency_key:(fun p ->
      Printf.sprintf "release_published:%s:%s"
        (Releases_contract.Release_id.to_string p.release_id)
        p.semver_tag)
    ~envelope:(fun p ->
      match Camavel.Mail.Address.make p.recipient_email with
      | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
      | Ok recipient ->
          Camavel.Mail.Envelope.make ~to_:[ recipient ]
            ~subject:
              (Printf.sprintf "[%s] Released %s: %s" p.channel_slug p.semver_tag
                 p.title)
            ())
    ~render_html:(fun ctx p ->
      let link = full_url ctx p in
      Mail_layout.render_card ~app_name:ctx.app_name
        ~eyebrow:("Release Channel " ^ p.channel_slug)
        ~heading:(p.semver_tag ^ " - " ^ p.title)
        ~paragraphs:
          [
            Html.p []
              [
                Html.text
                  (Printf.sprintf
                     "Release %s (%s) is now published in channel %s."
                     p.semver_tag p.title p.channel_slug);
              ];
          ]
        ~cta_label:"Open release notes" ~cta_href:link
        ~footer_note:
          "You received this notification because a product release was \
           published.")
    ~render_text:(fun ctx p ->
      let link = full_url ctx p in
      Printf.sprintf
        "Channel %s: Release %s published\n\n\
         Title: %s\n\n\
         View release notes:\n\
         %s\n"
        p.channel_slug p.semver_tag p.title link)
    ()
