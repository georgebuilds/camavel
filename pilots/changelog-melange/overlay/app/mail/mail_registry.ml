(* MIT License. Registers all changelog mailables with the Camavel_db job registry. *)

let register_all registry ~config ~mail =
  Camavel.Mail.Outbox.register registry ~config ~mail Welcome_mail.mailable;
  Camavel.Mail.Outbox.register registry ~config ~mail
    Password_reset_mail.mailable;
  Camavel.Mail.Outbox.register registry ~config ~mail
    Post_published_mail.mailable;
  Camavel.Mail.Outbox.register registry ~config ~mail
    Release_published_mail.mailable
