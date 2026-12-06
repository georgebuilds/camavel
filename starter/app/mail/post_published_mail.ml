(* MIT License. Post publication notification mailable. *)

module Html = Camavel_html
module Contract = Camavel_shared.Contract
module Ids = Starter_shared.Ids

type payload = {
  post_id : Ids.Post_id.t;
  team_slug : Ids.Team_slug.t;
  post_title : string;
  post_subtitle : string option;
  author_email : string;
  recipient_email : string;
  version : Ids.Int32_count.t;
}

let contract : payload Contract.t =
  Contract.object_ ~name:"PostPublishedMailPayload"
    (Contract.Obj.make
       (fun
         post_id
         team_slug
         post_title
         post_subtitle
         author_email
         recipient_email
         version
       ->
         {
           post_id;
           team_slug;
           post_title;
           post_subtitle;
           author_email;
           recipient_email;
           version;
         })
    |> Contract.Obj.field "post_id"
         (Contract.id (module Ids.Post_id))
         (fun p -> p.post_id)
    |> Contract.Obj.field "team_slug"
         (Contract.id (module Ids.Team_slug))
         (fun p -> p.team_slug)
    |> Contract.Obj.field "post_title" Contract.string (fun p -> p.post_title)
    |> Contract.Obj.field "post_subtitle" (Contract.option Contract.string)
         (fun p -> p.post_subtitle)
    |> Contract.Obj.field "author_email" Contract.string (fun p ->
        p.author_email)
    |> Contract.Obj.field "recipient_email" Contract.string (fun p ->
        p.recipient_email)
    |> Contract.Obj.field "version" Contract.int32_count (fun p -> p.version))

let post_url (ctx : Camavel.Mail.Render_context.t) (p : payload) =
  let path =
    Camavel_shared.Route.url Starter_shared.Web_paths.posts_edit p.post_id
  in
  Mail_layout.join_base_url ~base_url:ctx.app_url ~path_and_query:path

let mailable : payload Camavel.Mail.Mailable.t =
  Camavel.Mail.Mailable.make ~name:"posts.published" ~contract
    ~idempotency_key:(fun p ->
      Printf.sprintf "post_published:%s:%ld"
        (Ids.Post_id.to_string p.post_id)
        (Ids.Int32_count.to_int32 p.version))
    ~envelope:(fun p ->
      match Camavel.Mail.Address.make p.recipient_email with
      | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
      | Ok recipient ->
          Camavel.Mail.Envelope.make ~to_:[ recipient ]
            ~subject:
              (Printf.sprintf "[%s] Published: %s"
                 (Ids.Team_slug.to_string p.team_slug)
                 p.post_title)
            ())
    ~render_html:(fun ctx p ->
      let link = post_url ctx p in
      let subtitle_para =
        match p.post_subtitle with
        | Some sub when String.trim sub <> "" ->
            [ Html.p [] [ Html.em [] [ Html.text sub ] ] ]
        | _ -> []
      in
      Mail_layout.render_card ~app_name:ctx.app_name
        ~eyebrow:("Workspace " ^ Ids.Team_slug.to_string p.team_slug)
        ~heading:p.post_title
        ~paragraphs:
          (subtitle_para
          @ [
              Html.p []
                [
                  Html.text
                    (Printf.sprintf
                       "Published by %s (revision %ld) in workspace %s."
                       p.author_email
                       (Ids.Int32_count.to_int32 p.version)
                       (Ids.Team_slug.to_string p.team_slug));
                ];
            ])
        ~cta_label:"Review published post" ~cta_href:link
        ~footer_note:
          "You received this notification because a post was published in your \
           workspace.")
    ~render_text:(fun ctx p ->
      let link = post_url ctx p in
      let sub_line =
        match p.post_subtitle with
        | Some sub when String.trim sub <> "" -> sub ^ "\n\n"
        | _ -> ""
      in
      Printf.sprintf
        "Published in %s: %s\n\n%sAuthor: %s (revision %ld)\n\nView post:\n%s\n"
        (Ids.Team_slug.to_string p.team_slug)
        p.post_title sub_line p.author_email
        (Ids.Int32_count.to_int32 p.version)
        link)
    ()
