val build : Camavel.Env.t -> Camavel_db.Jobs.Registry.t
(** Creates a [Camavel_db.Jobs.Registry.t], registers
    [Notify_post_published.spec] on queue ["default"], and registers starter
    mailables ([Welcome_mail], [Password_reset_mail], [Post_published_mail]) on
    queue ["mail"] via [Camavel.Mail.Outbox.register]. *)
