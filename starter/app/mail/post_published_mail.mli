(* MIT License. Post publication notification mailable. *)

type payload = {
  post_id : Starter_shared.Ids.Post_id.t;
  team_slug : Starter_shared.Ids.Team_slug.t;
  post_title : string;
  post_subtitle : string option;
  author_email : string;
  recipient_email : string;
  version : Starter_shared.Ids.Int32_count.t;
}

val contract : payload Camavel_shared.Contract.t
val mailable : payload Camavel.Mail.Mailable.t
