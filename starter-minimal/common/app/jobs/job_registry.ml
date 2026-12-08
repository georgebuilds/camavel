let build (env : Camavel.Env.t) =
  let registry = Camavel_db.Jobs.Registry.create () in
  Mail.Mail_registry.register_all registry ~config:env.config ~mail:env.mail;
  registry
