(** Public umbrella interface for the isolated optional SMTP and HTTPS
    transactional mail driver overlay. *)

(** {1 Modules and types} *)

module Tls_transport = Tls_transport
module Mime_builder = Mime_builder
module Smtp_driver = Smtp_driver
module Http_mail_driver = Http_mail_driver
