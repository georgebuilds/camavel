(* MIT License. Host-poisoning-safe password reset mailable. *)

type payload = {
  user_id : Starter_shared.Ids.User_id.t;
  recipient_email : string;
  reset_token_plain : string;
  expires_in_minutes : Starter_shared.Ids.Int32_count.t;
  request_id : string;
}

val contract : payload Camavel_shared.Contract.t

val reset_url :
  app_url:string -> reset_token_plain:string -> (string, string) result

val reset_url_with_email :
  app_url:string ->
  email:string ->
  reset_token_plain:string ->
  (string, string) result

val mailable : payload Camavel.Mail.Mailable.t
