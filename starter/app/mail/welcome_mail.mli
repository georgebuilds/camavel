(* MIT License. Account registration welcome mailable. *)

type payload = {
  user_id : Starter_shared.Ids.User_id.t;
  recipient_email : string;
  display_name : string option;
}

val contract : payload Camavel_shared.Contract.t
val mailable : payload Camavel.Mail.Mailable.t
