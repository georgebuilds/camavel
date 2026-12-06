(* MIT License. Account registration welcome mailable. *)

module Html = Camavel_html
module Contract = Camavel_shared.Contract
module Ids = Starter_shared.Ids

type payload = {
  user_id : Ids.User_id.t;
  recipient_email : string;
  display_name : string option;
}

let contract : payload Contract.t =
  Contract.object_ ~name:"WelcomeMailPayload"
    (Contract.Obj.make (fun user_id recipient_email display_name ->
         { user_id; recipient_email; display_name })
    |> Contract.Obj.field "user_id"
         (Contract.id (module Ids.User_id))
         (fun p -> p.user_id)
    |> Contract.Obj.field "recipient_email" Contract.string (fun p ->
        p.recipient_email)
    |> Contract.Obj.field "display_name" (Contract.option Contract.string)
         (fun p -> p.display_name))

let greeting_for payload =
  match payload.display_name with
  | Some name when String.trim name <> "" ->
      Printf.sprintf "Welcome, %s." (String.trim name)
  | _ -> "Welcome aboard."

let dashboard_url (ctx : Camavel.Mail.Render_context.t) =
  let path = Camavel_shared.Route.url Starter_shared.Web_paths.posts_index () in
  Mail_layout.join_base_url ~base_url:ctx.app_url ~path_and_query:path

let mailable : payload Camavel.Mail.Mailable.t =
  Camavel.Mail.Mailable.make ~name:"auth.welcome" ~contract
    ~idempotency_key:(fun p -> "welcome:" ^ Ids.User_id.to_string p.user_id)
    ~envelope:(fun p ->
      match
        Camavel.Mail.Address.make ?name:p.display_name p.recipient_email
      with
      | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
      | Ok recipient ->
          Camavel.Mail.Envelope.make ~to_:[ recipient ]
            ~subject:"Welcome to Camavel" ())
    ~render_html:(fun ctx p ->
      let cta_href = dashboard_url ctx in
      Mail_layout.render_card ~app_name:ctx.app_name ~eyebrow:"Account created"
        ~heading:(greeting_for p)
        ~paragraphs:
          [
            Html.p []
              [
                Html.text
                  (Printf.sprintf
                     "Your %s account (%s) is ready. You can start drafting \
                      and publishing posts right away."
                     ctx.app_name p.recipient_email);
              ];
          ]
        ~cta_label:"Open your workspace" ~cta_href
        ~footer_note:
          "If you did not create this account, please ignore this email or \
           contact support.")
    ~render_text:(fun ctx p ->
      let cta_href = dashboard_url ctx in
      Printf.sprintf
        "%s\n\n\
         Your %s account (%s) is ready.\n\n\
         Open your workspace:\n\
         %s\n\n\
         If you did not create this account, please ignore this email.\n"
        (greeting_for p) ctx.app_name p.recipient_email cta_href)
    ()
