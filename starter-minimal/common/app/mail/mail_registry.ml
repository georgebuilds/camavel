let register_all registry ~config ~mail =
  Camavel.Mail.Outbox.register registry ~config ~mail Welcome_mail.mailable;
  Camavel.Mail.Outbox.register registry ~config ~mail
    Password_reset_mail.mailable
