val make : Camavel.Env.mail_factory
(** The mail transport used by the web server, the queue worker, and the
    scheduler. [None] captures mail on local disk, which is meant for
    development and refused in production.

    To send mail, return an SMTP or HTTP driver when [config.app_env] is
    [Production]. The steps are at
    https://georgebuilds.github.io/camavel/guide/mail-and-capture#send-mail-in-production
*)
