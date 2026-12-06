(* MIT License. Registers all starter mailables with the Camavel_db job registry. *)

val register_all :
  Camavel_db.Jobs.Registry.t ->
  config:Camavel.Config.t ->
  mail:Camavel.Mail.t ->
  unit
