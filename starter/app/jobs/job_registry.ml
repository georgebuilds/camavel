let build (env : Camavel.Env.t) =
  let registry = Camavel_db.Jobs.Registry.create () in
  Camavel_db.Jobs.Registry.register registry Notify_post_published.spec;
  Mail.Mail_registry.register_all registry ~config:env.config ~mail:env.mail;
  Chaos_probes.register_jobs ~env registry;
  registry
