(* MIT License. Host-poisoning-safe password reset mailable. *)

module Html = Camavel_html
module Contract = Camavel_shared.Contract
module Ids = Starter_shared.Ids

type payload = {
  user_id : Ids.User_id.t;
  recipient_email : string;
  reset_token_plain : string;
  expires_in_minutes : Ids.Int32_count.t;
  request_id : string;
}

let contract : payload Contract.t =
  Contract.object_ ~name:"PasswordResetMailPayload"
    (Contract.Obj.make
       (fun
         user_id
         recipient_email
         reset_token_plain
         expires_in_minutes
         request_id
       ->
         {
           user_id;
           recipient_email;
           reset_token_plain;
           expires_in_minutes;
           request_id;
         })
    |> Contract.Obj.field "user_id"
         (Contract.id (module Ids.User_id))
         (fun p -> p.user_id)
    |> Contract.Obj.field "recipient_email" Contract.string (fun p ->
        p.recipient_email)
    |> Contract.Obj.field "reset_token_plain" Contract.string (fun p ->
        p.reset_token_plain)
    |> Contract.Obj.field "expires_in_minutes" Contract.int32_count (fun p ->
        p.expires_in_minutes)
    |> Contract.Obj.field "request_id" Contract.string (fun p -> p.request_id))

let is_token_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true
  | _ -> false

let is_valid_reset_token tok =
  let len = String.length tok in
  if len < 32 || len > 128 then false
  else
    let rec loop i =
      if i >= len then true
      else if is_token_char tok.[i] then loop (i + 1)
      else false
    in
    loop 0

let reset_url_impl ~email_opt ~app_url ~reset_token_plain =
  if not (is_valid_reset_token reset_token_plain) then
    Error "reset_token_plain must match ^[A-Za-z0-9_-]{32,128}$"
  else
    let path =
      Camavel_shared.Route.url Starter_shared.Web_paths.reset_password_show ()
    in
    let query =
      ("token", [ reset_token_plain ])
      ::
      (match email_opt with
      | Some e when String.trim e <> "" -> [ ("email", [ String.trim e ]) ]
      | _ -> [])
    in
    let qs = Uri.encoded_of_query query in
    Ok
      (Mail_layout.join_base_url ~base_url:app_url
         ~path_and_query:(path ^ "?" ^ qs))

let reset_url ~app_url ~reset_token_plain =
  reset_url_impl ~email_opt:None ~app_url ~reset_token_plain

let reset_url_with_email ~app_url ~email ~reset_token_plain =
  reset_url_impl ~email_opt:(Some email) ~app_url ~reset_token_plain

let reset_url_exn ~email ~app_url ~reset_token_plain =
  match reset_url_with_email ~app_url ~email ~reset_token_plain with
  | Ok u -> u
  | Error msg -> invalid_arg ("Password_reset_mail.reset_url: " ^ msg)

let mailable : payload Camavel.Mail.Mailable.t =
  Camavel.Mail.Mailable.make ~name:"auth.password_reset" ~sensitive:true
    ~contract
    ~idempotency_key:(fun p -> "password_reset:" ^ p.request_id)
    ~envelope:(fun p ->
      if not (is_valid_reset_token p.reset_token_plain) then
        Error
          (`Invalid_header
             ( "X-Camavel-Reset-Token",
               "reset_token_plain must match ^[A-Za-z0-9_-]{32,128}$" ))
      else
        match Camavel.Mail.Address.make p.recipient_email with
        | Error (`Invalid_recipient r) -> Error (`Invalid_recipient r)
        | Ok recipient ->
            Camavel.Mail.Envelope.make ~to_:[ recipient ]
              ~subject:"[Camavel] Reset your password" ())
    ~render_html:(fun ctx p ->
      let link =
        reset_url_exn ~email:p.recipient_email ~app_url:ctx.app_url
          ~reset_token_plain:p.reset_token_plain
      in
      let mins = Ids.Int32_count.to_int32 p.expires_in_minutes in
      Mail_layout.render_card ~app_name:ctx.app_name ~eyebrow:"Security notice"
        ~heading:"Reset your password"
        ~paragraphs:
          [
            Html.p []
              [
                Html.text
                  (Printf.sprintf
                     "We received a request to reset the password for %s. This \
                      one-time link expires in %ld minutes."
                     p.recipient_email mins);
              ];
          ]
        ~cta_label:"Choose a new password" ~cta_href:link
        ~footer_note:
          "If you did not request a password reset, you can safely ignore this \
           message. Your current password remains unchanged.")
    ~render_text:(fun ctx p ->
      let link =
        reset_url_exn ~email:p.recipient_email ~app_url:ctx.app_url
          ~reset_token_plain:p.reset_token_plain
      in
      let mins = Ids.Int32_count.to_int32 p.expires_in_minutes in
      Printf.sprintf
        "Reset your %s password\n\n\
         We received a request to reset the password for %s.\n\
         Use the one-time link below (expires in %ld minutes):\n\
         %s\n\n\
         If you did not request a password reset, you can safely ignore this \
         message.\n"
        ctx.app_name p.recipient_email mins link)
    ()
